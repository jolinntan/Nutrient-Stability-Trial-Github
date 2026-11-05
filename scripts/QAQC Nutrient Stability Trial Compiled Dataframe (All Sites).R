# ========================================================
# STEP 2: TO BE DONE IMMEDIATELY AFTER DATA WRANGLING BEFORE ANY VISUALISATION
# QA/QC NUTRIENT STABILITY COMPILED DATAFRAME
#
# Purpose:
# Prepare and consolidate nutrient data from all six sampling
# sites following data import. Extract columns required for data visualisation.
#
#
# QA/QC procedures include:
# - PQL assessment
# - Revised triplicate QA/QC using analytical cut-offs and
#   laboratory Measurement of Uncertainty (MOU).
# - Identification and removal of triplicate outliers.
# - Field and transport blank contamination checks (≤2×PQL).
# - QC spike recovery checks against known target values.
# - Total versus dissolved phosphorus consistency checks.
#
# Input:
# - finalbris.rds
# - finalcoochin.rds
# - finalcs.rds
# - finalenog.rds
# - finalyarra.rds
# - finalmilliq.rds
#
# Outputs:
# - all_sites: Consolidated and QA/QC-processed dataset.
# - all_sites_triplicate_qaqc_pass: Triplicate observations
#   that passed the revised QA/QC assessment.
# - all_sites_triplicate_qaqc_fail: Failed observations
#   retained for QA/QC review and exported to Excel.
# - total_dissolved_qc: Total versus dissolved phosphorus
#   QA/QC assessment.
# - TKP_DKP_failed: Failed total versus dissolved checks,
#   exported to Excel.
# - all_sites_export: Reformatted nutrient dataset exported
#   to Excel for inspection.
# ========================================================

library(tidyverse)
library(ggplot2)
library(readxl)
library(openxlsx)

finalbris <- readRDS("finalbris.rds")
finalcoochin <- readRDS("finalcoochin.rds")
finalcs <- readRDS("finalcs.rds")
finalenog <- readRDS("finalenog.rds")
finalyarra <- readRDS("finalyarra.rds")
finalmilliq <- readRDS("finalmilliq.rds")

all_sites <- bind_rows(
  finalbris,
  finalcoochin,
  finalcs,
  finalenog,
  finalyarra,
  finalmilliq
)

#separate out all the sample_desc from T=0,1 to 2 columns, 1. Holding Time 2. Triplicate Number
all_sites <- all_sites %>%
  mutate(
    
    # Extract holding time in hours
    holding_time = as.numeric(
      str_extract(sample_desc, "(?<=T=)\\d+")
    ),
    
    # Extract triplicate number
    triplicate = as.numeric(
      str_extract(sample_desc, "(?<=,)\\d+")
    )
    
  )

#relabel the sites so its in CAPS
all_sites <- all_sites %>%
  mutate(
    site = case_when(
      site == "coochin" ~ "Coochin Creek",
      site == "coochinspike" ~ "Coochin Creek Spiked",
      site == "brisbane river" ~ "Brisbane River",
      site == "enoggera" ~ "Enoggera Creek",
      site == "yarraphinni" ~ "Logan River",
      site == "milli q spiked" ~ "Milli Q Spiked",
      TRUE ~ site
    )
  )

#Filter out the 5 analytes I care about doing analysis on from all_sites (note we are taking out DKN and TKN)

all_sites <- all_sites %>%
  filter(
    component %in% c(
      "NOX-N",
      "PO4-P",
      "NH4-N",
      "TKP",
      "DKP",
      "TKN",
      "DKN"
    ),
    !is.na(holding_time),
    !is.na(triplicate)
  ) %>%
  mutate(
    concentration = as.numeric(concentration),
    pql = as.numeric(pql),
    uncertainty = as.numeric(uncertainty)
  )

view(all_sites)

#check and ensure all samples accounted for (should have n= 195 (3 triplicates, 13 time points, 5 analytes))
all_sites %>%
  filter(!is.na(concentration)) %>%
  count(site)


#start QAQC 

#STEP 1: Check PQL.. 
#if sample conc > PQL dont need to do anything (the lab was able to detect and quantify with confidence)
# A sample concentration is divided by 2 if:
# 1. concentration < PQL OR
# 2. result_operator is "<"

all_sites <- all_sites %>%
  mutate(
    
    qa_qc_pql_check = case_when(
      
      sample_desc %in% c( #ignore qa qc samples
        "Grab",
        "Field Blank",
        "Transport Blank",
        "QC Spike"
      ) ~ "QA/QC - excluded",
      
      result_operator == "<" ~ "< Operator - divided by 2",
      
      concentration < pql ~ "Below PQL - divided by 2",
      
      concentration >= pql ~ "Above PQL - lab can quantify with confidence",
      
      TRUE ~ "Check"
    ),
    
    final_concentration = case_when(
      
      sample_desc %in% c(
        "Grab",
        "Field Blank",
        "Transport Blank",
        "QC Spike"
      ) ~ concentration,
      
      result_operator == "<" ~ concentration / 2,
      
      concentration < pql ~ concentration / 2,
      
      TRUE ~ concentration
    )
  )

table(all_sites$qa_qc_pql_check)

view(all_sites)



#triplicate QAQC (check against uncertainty applicable or non applicable cutoffs then triplicate outliers)

# STEP 0 — PREPARE ALL SITES DATA FOR REVISED TRIPLICATE QA/QC -----------

all_sites_triplicate_qaqc <- all_sites %>% 
  
  # Keep only the three nutrients for which the revised
  # analytical cut-offs have been established
  filter(
    component %in% c("NOX-N", "PO4-P", "NH4-N")
  ) %>%
  
  # Keep only the variables required for the
  # revised triplicate QA/QC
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

all_sites_triplicate_qaqc <- all_sites_triplicate_qaqc %>%
  
  mutate(
    
    # Assign the revised analytical cut-off for each nutrient
    analytical_cutoff = case_when(
      component %in% c("NOX-N", "PO4-P") ~ 0.013,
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

all_sites_triplicate_qaqc <- all_sites_triplicate_qaqc %>%
  
  group_by(site, component, holding_time) %>%
  
  mutate(
    
    # Count the number of replicates in each group
    n_replicates = n(),
    
    # Count the number of replicates above the cut-off
    n_above = sum(cutoff_status == "ABOVE", na.rm = TRUE),
    
    # Count the number of replicates below the cut-off
    n_below = sum(cutoff_status == "BELOW", na.rm = TRUE),
    
    # Assign one of the four possible triplicate patterns
    #
    # The group must contain exactly three observations
    # to be treated as a valid triplicate.
    triplicate_pattern = case_when(
      
      n_replicates != 3 ~ "CHECK",
      
      n_above == 3 ~ "3_ABOVE",
      
      n_below == 3 ~ "3_BELOW",
      
      n_above == 2 &
        n_below == 1 ~ "2_ABOVE_1_BELOW",
      
      n_above == 1 &
        n_below == 2 ~ "1_ABOVE_2_BELOW",
      
      TRUE ~ "CHECK"
    )
  ) %>%
  
  ungroup()


# STEP 3 — CALCULATE MOU OVERLAP FOR 3-ABOVE GROUPS ---------------------

all_sites_triplicate_qaqc <- all_sites_triplicate_qaqc %>%
  
  group_by(site, component, holding_time) %>%
  
  mutate(
    
    # MOU overlap is specifically used for the 3 ABOVE scenario.
    #
    # For 2 ABOVE + 1 BELOW, the two ABOVE values are compared
    # separately in STEP 4.
    #
    # BELOW-cutoff values do not receive an MOU comparison.
    mou_overlap = purrr::map_lgl(
      
      seq_along(final_concentration),
      
      function(i) {
        
        # Only calculate MOU overlap for ABOVE values
        if (
          is.na(cutoff_status[i]) ||
          cutoff_status[i] != "ABOVE"
        ) {
          return(NA)
        }
        
        # Find all other ABOVE-cutoff replicates
        other_indices <- which(
          cutoff_status == "ABOVE"
        )
        
        # Remove the current replicate
        other_indices <- setdiff(
          other_indices,
          i
        )
        
        # If there are no other ABOVE values,
        # there is nothing to compare against
        if (length(other_indices) == 0) {
          return(FALSE)
        }
        
        # Check whether this replicate's MOU range
        # overlaps with at least one other ABOVE range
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

all_sites_triplicate_qaqc <- all_sites_triplicate_qaqc %>%
  
  group_by(site, component, holding_time) %>%
  
  mutate(
    
    # Identify the positions of the ABOVE-cutoff replicates
    above_indices = list(
      which(cutoff_status == "ABOVE")
    ),
    
    # For the 2 ABOVE + 1 BELOW scenario, compare the
    # MOU ranges of the two ABOVE values.
    #
    # This produces ONE TRUE/FALSE result for the whole
    # triplicate group, which is then repeated across
    # all three rows.
    above_pair_overlap = {
      
      # Get the positions of the ABOVE values
      above <- which(cutoff_status == "ABOVE")
      
      # Only perform this comparison when there are
      # exactly two ABOVE values
      if (length(above) == 2) {
        
        # Position of first ABOVE value
        i <- above[1]
        
        # Position of second ABOVE value
        j <- above[2]
        
        # Check whether the two MOU ranges overlap
        lower_uncertainty[i] <= upper_uncertainty[j] &
          upper_uncertainty[i] >= lower_uncertainty[j]
        
      } else {
        
        # No pair comparison is required for other patterns
        NA
      }
    }
  ) %>%
  
  ungroup() %>%
  
  # Remove the temporary index column
  select(
    -above_indices
  )


# STEP 5 — APPLY THE NEW PRE-OUTLIER QA/QC RULE --------------------------

all_sites_triplicate_qaqc <- all_sites_triplicate_qaqc %>%
  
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
      
      # If the two ABOVE values do NOT overlap, remove all three.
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


# RE-ORDER THE DATA TO EASILY CHECK --------------------------------------

all_sites_triplicate_qaqc <- all_sites_triplicate_qaqc %>%
  
  arrange(
    site,
    holding_time,
    component,
    triplicate
  )


# CHECK THAT EVERYTHING IS CORRECT ---------------------------------------

all_sites_triplicate_qaqc %>%
  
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


# KEEP ONLY OBSERVATIONS THAT PASSED -------------------------------------

all_sites_triplicate_qaqc_pass <- all_sites_triplicate_qaqc %>%
  
  filter(
    triplicate_qaqc == "PASS"
  )

View(
  all_sites_triplicate_qaqc_pass
)

# KEEP FAILED OBSERVATIONS FOR QA/QC REVIEW ------------------------------

all_sites_triplicate_qaqc_fail <- all_sites_triplicate_qaqc %>%
  
  filter(
    triplicate_qaqc == "FAIL"
  )

View(
  all_sites_triplicate_qaqc_fail
)

write.xlsx(
  all_sites_triplicate_qaqc_fail,
  file = "~/Desktop/all_sites_triplicate_qaqc_fail.xlsx",
  rowNames = FALSE
)






















# check QAQC blanks and spike ---------------------------------------------



#STEP 2: checking blanks for contamination (field and transport blanks)
#For every Field/Transport Blank row, it asks: Is concentration ≤ 2 × PQL? YES → PASS.. NO  → FAIL
#field blanks check for lab contmination
#transport blank check for any contamination throughout transport

all_sites <- all_sites %>%
  mutate(
    pql = as.numeric(pql)
  )

all_sites <- all_sites %>%
  mutate(
    blank_qc = case_when(
      
      # Field blank
      sample_desc == "Field Blank" & is.na(pql) ~ 
        "Field Blank - NO PQL",
      
      sample_desc == "Field Blank" & concentration <= (2 * pql) ~ 
        "Field Blank - PASS",
      
      sample_desc == "Field Blank" & concentration > (2 * pql) ~ 
        "Field Blank - FAIL",
      
      # Transport blank
      sample_desc == "Transport Blank" & is.na(pql) ~ 
        "Transport Blank - NO PQL",
      
      sample_desc == "Transport Blank" & concentration <= (2 * pql) ~ 
        "Transport Blank - PASS",
      
      sample_desc == "Transport Blank" & concentration > (2 * pql) ~ 
        "Transport Blank - FAIL",
      
      # Everything else
      TRUE ~ NA_character_
    )
  )

#list out all the failed blanks from my data frame

all_sites %>%
  filter(grepl("FAIL", blank_qc))

#STEP 3: check field spike solution
#QC spike was never opened, it has a known amount of chemistry and must meet the known stated amount (plus minus the uncertainty)
#each component has its own uncertainty meaning : each nutrient gets its own acceptance range.

# Target values for field spike solutions
spike_targets <- tibble(
  component = c("NOX-N", "PO4-P", "NH4-N"),
  target_value = c(0.102, 0.100, 0.0949)
)


# Field spike QA/QC
all_sites <- all_sites %>%
  mutate(
    concentration = as.numeric(concentration),
    uncertainty = as.numeric(uncertainty)
  ) %>%
  left_join(spike_targets, by = "component") %>%
  mutate(
    
    # Only show target for QC Spike samples
    target = if_else(
      sample_desc == "QC Spike",
      target_value,
      NA_real_
    ),
    
    # Calculate uncertainty as an absolute concentration
    # because uncertainty is given as a %
    uncertainty_absolute = if_else(
      sample_desc == "QC Spike",
      target * (uncertainty / 100),
      NA_real_
    ),
    
    # Calculate acceptable range for QC Spike
    spike_lower = if_else(
      sample_desc == "QC Spike",
      target - uncertainty_absolute,
      NA_real_
    ),
    
    spike_upper = if_else(
      sample_desc == "QC Spike",
      target + uncertainty_absolute,
      NA_real_
    ),
    
    # Only assess QC Spike samples
    qc_spike = case_when(
      sample_desc != "QC Spike" ~ NA_character_,
      is.na(target) ~ "NO TARGET",
      is.na(uncertainty) ~ "NO UNCERTAINTY",
      concentration >= spike_lower &
        concentration <= spike_upper ~ "PASS",
      concentration < spike_lower |
        concentration > spike_upper ~ "FAIL"
    )
  ) %>%
  select(-target_value)

# Check for failed QC spikes
all_sites %>%
  filter(grepl("FAIL", qc_spike))


#STEP 4 : comparing total and dissolved concentrations for both nitrogen and phosphorus
# Make sure concentration and uncertainty are numeric

total_dissolved_qc <- all_sites %>%
  filter(
    component %in% c("TKP", "DKP"),
    !sample_desc %in% c( #exclude all the qa qc bottle samples
      "Grab",
      "Transport Blank",
      "Field Blank",
      "QC Spike"
    )
  ) %>%
  
  mutate(
    concentration_times_uncertainty = concentration * (uncertainty / 100),
    
    lower_limit = concentration - concentration_times_uncertainty,
    
    upper_limit = concentration + concentration_times_uncertainty
  ) %>%
  
  select(
    site,
    customer_id,
    sample_desc,
    component,
    concentration,
    uncertainty,
    lower_limit,
    upper_limit
  ) %>%
  
  pivot_wider(
    names_from = component,
    values_from = c(
      concentration,
      uncertainty,
      lower_limit,
      upper_limit
    )
  ) %>%
  
  mutate(
    
    
    # TKP vs DKP
    TKP_DKP_qc = case_when(
      is.na(concentration_TKP) |
        is.na(concentration_DKP) ~ NA_character_,
      
      upper_limit_TKP >= lower_limit_DKP ~ "PASS",
      
      TRUE ~ "FAIL"
    )
  )

view(total_dissolved_qc)

#list out all the failed DKP and TKP
TKP_DKP_failed <- total_dissolved_qc %>%
  filter(TKP_DKP_qc == "FAIL") %>%
  select(
    site,
    customer_id,
    sample_desc,
    concentration_TKP,
    uncertainty_TKP,
    lower_limit_TKP,
    upper_limit_TKP,
    concentration_DKP,
    uncertainty_DKP,
    lower_limit_DKP,
    upper_limit_DKP,
    TKP_DKP_qc
  )

View(TKP_DKP_failed)

#save as excel file to put in appendix?
write.xlsx(
  TKP_DKP_failed,
  file = "~/Documents/TKP_DKP_Failed_QAQC.xlsx",
  overwrite = TRUE
)

view(all_sites)




# export to excel sheet all_sites for easy viewing ------------------------


all_sites_export <- all_sites %>%
  
  select(
    site,
    holding_time,
    customer_id,
    sample_desc,
    component,
    concentration
  ) %>%
  
  pivot_wider(
    names_from = component,
    values_from = concentration
  ) %>%
  
  select(
    site,
    holding_time,
    customer_id,
    sample_desc,
    any_of(c(
      "NOX-N",
      "PO4-P",
      "NH4-N",
      "TKN",
      "TKP",
      "DKN",
      "DKP"
    ))
  ) %>%
  
  arrange(
    site,
    holding_time,
    customer_id
  )

View(all_sites_export)


write.xlsx(
  all_sites_export,
  "~/Documents/All_Sites_Nutrient_Data_Neat.xlsx",
  overwrite = TRUE
)




