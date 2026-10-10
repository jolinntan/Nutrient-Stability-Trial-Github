percentage_data <- all_sites %>% 
  
  # Keep only the three nutrients for which the revised
  # analytical cut-offs have been established
  filter(
    component %in% c("NOX-N", "PO4-P", "NH4-N")
  ) %>%
  
  # Keep only the variables required for the
  # percentage/stability analysis and QA/QC
  select(
    site,
    holding_time,
    triplicate,
    component,
    final_concentration,
    pql,
    uncertainty
  )


# STEP 1 — ASSIGN ANALYTICAL CUTOFF AND MOU STATUS -----------------------

percentage_triplicate_qaqc <- percentage_data %>%
  
  mutate(
    
    # Assign the revised analytical cut-off for each nutrient
    analytical_cutoff = case_when(
      component %in% c("NOX-N", "PO4-P") ~ 0.012,
      component == "NH4-N" ~ 0.025,
      TRUE ~ NA_real_
    ),
    
    # Determine whether the individual concentration is
    # high enough for the laboratory's 8% MOU to be used
    cutoff_status = case_when(
      final_concentration >= analytical_cutoff ~ "ABOVE",
      final_concentration < analytical_cutoff ~ "BELOW",
      TRUE ~ NA_character_
    ),
    
    # Calculate the lower MOU bound ONLY for concentrations
    # at or above the revised analytical cut-off
    lower_uncertainty = case_when(
      cutoff_status == "ABOVE" ~
        final_concentration -
        final_concentration * uncertainty / 100,
      TRUE ~ NA_real_
    ),
    
    # Calculate the upper MOU bound ONLY for concentrations
    # at or above the revised analytical cut-off
    upper_uncertainty = case_when(
      cutoff_status == "ABOVE" ~
        final_concentration +
        final_concentration * uncertainty / 100,
      TRUE ~ NA_real_
    )
  )


# STEP 2 — IDENTIFY THE TRIPLICATE PATTERN -------------------------------

percentage_triplicate_qaqc <- percentage_triplicate_qaqc %>%
  
  group_by(site, component, holding_time) %>%
  
  mutate(
    
    # Count the number of replicates above the cut-off
    n_above = sum(cutoff_status == "ABOVE"),
    
    # Count the number of replicates below the cut-off
    n_below = sum(cutoff_status == "BELOW"),
    
    # Assign one of the four possible triplicate patterns
    triplicate_pattern = case_when(
      n_above == 3 ~ "3_ABOVE",
      n_below == 3 ~ "3_BELOW",
      n_above == 2 & n_below == 1 ~ "2_ABOVE_1_BELOW",
      n_above == 1 & n_below == 2 ~ "1_ABOVE_2_BELOW",
      TRUE ~ "CHECK"
    )
  ) %>%
  
  ungroup()


# STEP 3 — CALCULATE MOU OVERLAP FOR ABOVE-CUTOFF VALUES ---------------

percentage_triplicate_qaqc <- percentage_triplicate_qaqc %>%
  
  group_by(site, component, holding_time) %>%
  
  mutate(
    
    # Determine whether each ABOVE-cutoff replicate overlaps
    # with at least one other ABOVE-cutoff replicate
    #
    # BELOW-cutoff replicates receive NA because they do not
    # have a valid 8% MOU range
    mou_overlap = purrr::map_lgl(
      
      seq_along(final_concentration),
      
      function(i) {
        
        # BELOW-cutoff values cannot use MOU
        if (cutoff_status[i] != "ABOVE") {
          return(NA)
        }
        
        # Find the other ABOVE-cutoff replicates
        other_indices <- which(
          cutoff_status == "ABOVE"
        )
        
        # Exclude the current replicate
        other_indices <- setdiff(
          other_indices,
          i
        )
        
        # If there are no other ABOVE-cutoff values,
        # there is nothing to compare against
        if (length(other_indices) == 0) {
          return(FALSE)
        }
        
        # Check whether the current MOU range overlaps
        # with at least one other ABOVE-cutoff MOU range
        any(
          lower_uncertainty[i] <=
            upper_uncertainty[other_indices] &
            
            upper_uncertainty[i] >=
            lower_uncertainty[other_indices]
        )
      }
    )
  ) %>%
  
  ungroup()


# STEP 4 — CHECK WHETHER THE TWO ABOVE-CUTOFF VALUES OVERLAP -----------

percentage_triplicate_qaqc <- percentage_triplicate_qaqc %>%
  
  group_by(site, component, holding_time) %>%
  
  mutate(
    
    # Extract the indices of all ABOVE-cutoff replicates
    above_indices = list(
      which(cutoff_status == "ABOVE")
    )
  ) %>%
  
  rowwise() %>%
  mutate(
    
    # For the 2 ABOVE + 1 BELOW scenario, check whether
    # the two ABOVE-cutoff MOU ranges overlap.
    #
    # For all other scenarios this is left as NA because
    # this specific comparison is not required.
    above_pair_overlap = if (
      n_above == 2
    ) {
      
      # Get the two ABOVE-cutoff replicate positions
      i <- above_indices[[1]][1]
      j <- above_indices[[1]][2]
      
      # Compare their MOU ranges
      lower_uncertainty[i] <= upper_uncertainty[j] &
        upper_uncertainty[i] >= lower_uncertainty[j]
      
    } else {
      
      NA
    }
  ) %>%
  
  ungroup() %>%
  
  # Remove the temporary list column because it is no longer
  # needed after the pair-overlap calculation
  select(-above_indices)

# STEP 5 — APPLY THE NEW PRE-OUTLIER QA/QC RULE --------------------------

percentage_triplicate_qaqc <- percentage_triplicate_qaqc %>%
  
  mutate(
    
    triplicate_qaqc = case_when(
      
      # -------------------------------------------------------
      # 3 ABOVE
      # -------------------------------------------------------
      
      # Every ABOVE-cutoff replicate must overlap with at least
      # one other ABOVE-cutoff replicate.
      #
      # If it does, retain it.
      triplicate_pattern == "3_ABOVE" &
        mou_overlap == TRUE ~
        "PASS",
      
      # If an ABOVE-cutoff replicate overlaps with neither
      # of the other two, classify it as an outlier.
      triplicate_pattern == "3_ABOVE" &
        mou_overlap == FALSE ~
        "FAIL",
      
      
      # -------------------------------------------------------
      # 3 BELOW
      # -------------------------------------------------------
      
      # All three are below the analytical cut-off.
      #
      # The 8% MOU is not applied because uncertainty at this
      # concentration range has not been established.
      #
      # Therefore all three are treated as effectively equivalent.
      triplicate_pattern == "3_BELOW" ~
        "PASS",
      
      
      # -------------------------------------------------------
      # 2 ABOVE + 1 BELOW
      # -------------------------------------------------------
      
      # If the two ABOVE-cutoff MOU ranges overlap,
      # keep the two ABOVE values.
      triplicate_pattern == "2_ABOVE_1_BELOW" &
        cutoff_status == "ABOVE" &
        above_pair_overlap == TRUE ~
        "PASS",
      
      # If the two ABOVE values agree, the single BELOW value
      # is considered the outlier and is removed.
      triplicate_pattern == "2_ABOVE_1_BELOW" &
        cutoff_status == "BELOW" &
        above_pair_overlap == TRUE ~
        "FAIL",
      
      # If the two ABOVE values do NOT overlap, your agreed rule
      # is to remove all three observations rather than choosing
      # one of them as the outlier.
      triplicate_pattern == "2_ABOVE_1_BELOW" &
        above_pair_overlap == FALSE ~
        "FAIL",
      
      
      # -------------------------------------------------------
      # 1 ABOVE + 2 BELOW
      # -------------------------------------------------------
      
      # The two BELOW values are treated as equivalent because
      # MOU cannot reliably distinguish differences below the
      # analytical cut-off.
      triplicate_pattern == "1_ABOVE_2_BELOW" &
        cutoff_status == "BELOW" ~
        "PASS",
      
      # The single ABOVE value is inconsistent with the two
      # equivalent BELOW values and is therefore removed.
      triplicate_pattern == "1_ABOVE_2_BELOW" &
        cutoff_status == "ABOVE" ~
        "FAIL",
      
      
      # -------------------------------------------------------
      # SAFETY CHECK
      # -------------------------------------------------------
      
      # Anything that does not fit one of the expected patterns
      # is flagged for manual checking rather than being
      # automatically included or excluded.
      TRUE ~
        "CHECK"
    )
  )

#re order the data to easily check 
percentage_triplicate_qaqc <- percentage_triplicate_qaqc %>%
  arrange(
    site,
    holding_time,
    component,
    triplicate
  )

# check that everything is correct ----------------------------------------
percentage_triplicate_qaqc %>%
  select(
    site,
    component,
    holding_time,
    triplicate,
    final_concentration,
    analytical_cutoff,
    cutoff_status,
    lower_uncertainty,
    upper_uncertainty,
    triplicate_pattern,
    mou_overlap,
    above_pair_overlap,
    triplicate_qaqc
  ) %>%
  View()


# Keep only observations that passed the new pre-triplicate
# outlier QA/QC rule
percentage_data <- percentage_triplicate_qaqc %>%
  filter(triplicate_qaqc == "PASS")


# Keep all observations that failed the new pre-triplicate
# outlier QA/QC rule for QA/QC review and appendix reporting
percentage_data_fail <- percentage_triplicate_qaqc %>%
  filter(triplicate_qaqc == "FAIL")


# View the failed observations so they can be reviewed
# and potentially included in the thesis QA/QC appendix
View(percentage_data_fail)