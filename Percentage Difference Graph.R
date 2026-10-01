rm(list = ls())
library(tidyverse)
library(ggplot2)

#create new dataframe for percentage difference

percentage_data <- all_sites %>% 
  select(
    site,
    holding_time,
    triplicate,
    component,
    final_concentration,
    pql,
    uncertainty
  )

# remove triplicate outliers  ---------------------------------------------

# Calculate the uncertainty range for every individual concentration
percentage_triplicate_qaqc <- percentage_data %>%
  mutate(
    lower_uncertainty = final_concentration -
      final_concentration * uncertainty / 100,
    
    upper_uncertainty = final_concentration +
      final_concentration * uncertainty / 100
  ) %>%
  
  # Each group = one site's one analyte at one holding time
  group_by(site, component, holding_time) %>%
  
  mutate(
    
    # Check whether each concentration overlaps with
    # at least ONE of the other two triplicates
    triplicate_overlap = purrr::map_lgl(
      seq_along(final_concentration),
      function(i) {
        
        # The other triplicates
        other_indices <- setdiff(
          seq_along(final_concentration),
          i
        )
        
        # Does this concentration's uncertainty range
        # overlap with either of the other ranges?
        any(
          lower_uncertainty[i] <=
            upper_uncertainty[other_indices] &
            upper_uncertainty[i] >=
            lower_uncertainty[other_indices]
        )
      }
    ),
    
    # PASS = overlaps with at least one other triplicate
    # FAIL = overlaps with neither other triplicate
    triplicate_qaqc = if_else(
      triplicate_overlap,
      "PASS",
      "FAIL"
    )
  ) %>%
  
  ungroup()


# Remove failed triplicates from the main dataset
percentage_data <- percentage_triplicate_qaqc %>%
  filter(triplicate_qaqc == "PASS")

percentage_data_fail <- percentage_triplicate_qaqc %>%
  filter(triplicate_qaqc == "FAIL")

view(percentage_data_fail) #appendix?


# separate out the PASS (conc >= 5pql) and FAIL (conc < 5pql) for plotting 

percentage_pql_qaqc <- percentage_data %>%
  mutate(
    threshold_5xPQL = 5 * pql,
    
    pql_qaqc = if_else(
      final_concentration >= threshold_5xPQL,
      "PASS",
      "FAIL"
    )
  )

# Keep ALL values so they can be plotted as solid (PASS) or dotted lines (FAIL)


# NH4-N -------------------------------------------------------------------


NH4_difference <- percentage_pql_qaqc %>%
  filter(component == "NH4-N") %>%
  
  # Calculate mean concentration at each holding time
  group_by(site, holding_time) %>%
  summarise(
    mean_concentration = mean(
      final_concentration,
      na.rm = TRUE
    ),
    
    # If ANY of the triplicate is <5×PQL = FAIL
    pql_qaqc = if_else(
      all(pql_qaqc == "PASS"),
      "PASS",
      "FAIL"
    ),
    
    .groups = "drop"
  ) %>%
  
  # Get T=0 concentration for each site
  group_by(site) %>%
  mutate(
    initial_concentration = mean_concentration[holding_time == 0]
  ) %>%
  ungroup() %>%
  
  # Calculate percentage difference from T=0
  mutate(
    percent_difference =
      (
        (mean_concentration - initial_concentration) /
          initial_concentration
      ) * 100
  )


# Create line segments for PASS/FAIL 5×PQL status -----------------------

# Line rules:
# PASS → PASS = solid line
# PASS → FAIL = dotted line
# FAIL → PASS = dotted line
# FAIL → FAIL = dotted line
#FAIL = at least one value of the triplicates that <5PQL

#Need a new data framework for drawing lines that connect within the graph
NH4_segments <- NH4_difference %>%
  arrange(site, holding_time) %>% #ensure lines are grouped in chronological order
  group_by(site) %>% #ensure only the sites are grouping together
  mutate(
    next_holding_time = lead(holding_time),#set start and end point of segment (0hr -> 1hr)
    next_percent_difference = lead(percent_difference), #current and next % to draw a line
    next_status = lead(pql_qaqc) #does the next point pass 5PQL rule? (determine solid or dotted)
  ) %>%
  ungroup() %>%
  filter(!is.na(next_holding_time)) %>%
  mutate( # Determine whether the connecting line is solid or dotted
    # If EITHER the current point OR the next point has a FAIL,the line is dotted.
    # Only when BOTH points PASS is the line solid.
    segment_status = if_else(
      next_status == "FAIL",
      "FAIL",
      "PASS"
    )
  )



# plot the percentage graph -----------------------------------------------

ggplot(
  NH4_difference,
  aes(
    x = holding_time,
    y = percent_difference,
    colour = site
  )
) +
  
  # Red zone below -20%
  geom_rect(
    xmin = -Inf,
    xmax = Inf,
    ymin = -Inf,
    ymax = -20,
    fill = "#F4CCCC",
    alpha = 0.08,
    inherit.aes = FALSE
  ) +
  
  # Green zone ±20%
  geom_rect(
    xmin = -Inf,
    xmax = Inf,
    ymin = -20,
    ymax = 20,
    fill = "#D9EAD3",
    alpha = 0.08,
    inherit.aes = FALSE
  ) +
  
  # Red zone above +20%
  geom_rect(
    xmin = -Inf,
    xmax = Inf,
    ymin = 20,
    ymax = Inf,
    fill = "#F4CCCC",
    alpha = 0.08,
    inherit.aes = FALSE
  ) +
  
  # -20% boundary
  geom_hline(
    yintercept = -20,
    linetype = "dashed",
    colour = "#D9EAD3"
  ) +
  
  # +20% boundary
  geom_hline(
    yintercept = 20,
    linetype = "dashed",
    colour = "#D9EAD3"
  ) +
  
  # 0% = no change
  geom_hline(
    yintercept = 0,
    colour = "grey50"
  ) +
  
  # PASS/FAIL line segments
  geom_segment(
    data = NH4_segments,
    aes(
      x = holding_time,
      xend = next_holding_time,
      y = percent_difference,
      yend = next_percent_difference,
      colour = site,
      linetype = segment_status
    ),
    linewidth = 0.8
  ) +
  
  # Points
  geom_point(
    data = NH4_difference,
    aes(
      x = holding_time,
      y = percent_difference,
      colour = site
    ),
    size = 2.5
  ) +
  
  # Solid = PASS
  # Dotted = FAIL
  scale_linetype_manual(
    values = c(
      "PASS" = "solid",
      "FAIL" = "dotted"
    ),
    labels = c(
      "PASS" = "≥5×PQL",
      "FAIL" = "<5×PQL"
    )
  ) +
  
  scale_x_continuous(
    trans = "pseudo_log",
    breaks = c(
      0, 1, 2, 3, 6, 9, 12,
      24, 48, 96, 168, 336, 672
    )
  ) +
  scale_y_continuous(
    breaks = seq(-100, 100, by = 20)
  ) +
  labs(
    x = "Holding time (h)",
    y = "Percentage Difference from T=0 (%)",
    colour = "Site",
    linetype = "5×PQL Rule",
    title = expression("Percentage Difference in NH"[4]*"-N from T=0 During Refrigerated Storage")
  ) +
  
  theme_classic()



# NH4 Modelling The Intercept (Critical Holding Time) ---------------------

#What is the estimated holding time at which the NH₄-N mean concentration leave the ±20% zone (reaches 80%) of its T=0 concentration?

#model contains non-outlier + ≥5×PQL (PASS) concentrations (ignores the dotted lines)
NH4_model_data <- percentage_pql_qaqc %>%
  filter(
    component == "NH4-N",
    pql_qaqc == "PASS" 
  ) %>%
  group_by(site, holding_time) %>%
  summarise(
    mean_concentration = mean( #calculates the mean concentration for each site and holding time (which is each circle point seen on the graph)
      final_concentration,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

#create first-order decay model
NH4_models <- NH4_model_data %>%
  group_by(site) %>% #one model per site
  nest() %>% #let each site have its own little dataset allowing to run separate models for each site
  mutate(
    C0 = purrr::map_dbl( #initial concentration at T=0, go through each site's data and do the same calculation
      data,
      ~ .x$mean_concentration[.x$holding_time == 0] #.x is the respective site dataset its working on, will work down the column , and take the mean concentration from that site's data
    ),
    
    criterion_80 = 0.8 * C0, #calculate 80% of the initial T=0 concentration. A 20% decrease from the original concentration (past this point we are considering it to be degraded and no longer representative of T=0 concentration)
    
    #the model : log(C) = a + bt
    
    model = purrr::map( #create a model for each site, go through each site's data set
      data,
      ~ lm( #fit the actual linear model using the data 
        log(mean_concentration) ~ holding_time,
        data = .x
      )
    )
  )

NH4_critical_times <- NH4_models %>% #create a table with the calculated critical times 
  mutate(
    intercept = purrr::map_dbl( #intercept is when holding time = 0
      model,
      ~ coef(.x)[1] #model : log(C) = a + bt --> coef(.x)[1] extracts the first coefficient, which is the intercept.
    ),
    
    slope = purrr::map_dbl(
      model,
      ~ coef(.x)[2] #second coefficient is the slope (b)
    ),
    
    critical_holding_time = ( #important to note that this is NOT the actual model's intercept but the specific holding time when the concentration drops to 80% of the T=0 conc.
      log(criterion_80) - intercept #solve for t (model : ln(criterion80)=intercept+slope*t)
    ) / slope
  )%>%
  mutate(
    critical_holding_time = if_else(
      critical_holding_time < 0 | critical_holding_time > 672, #Milli Q spiked gave a negative holding time, when it really just means its stable and my model will not be able to predict precisely when it degrades. Same with any calculated holding time that ends up predicting to be degraded only after 672 h
      ">672 h",
      paste0(round(critical_holding_time, 1), " h")
    )
  ) %>%
 #stitch together the final table of interest to display holding times
  select(
  Site = site,
  Initial_Concentration = C0,
  Critical_Holding_Time = critical_holding_time
)

#Add a new column to calculate how many days the critical holding time equates to
NH4_final_table <- NH4_critical_times %>%
  mutate(
    Critical_Holding_Time_Days = case_when(
      Critical_Holding_Time == ">672 h" ~ ">28 days",
      TRUE ~ paste0(
        round(
          as.numeric(sub(" h", "", Critical_Holding_Time)) / 24,
          1
        ),
        " days"
      )
    )
  )

# View final table
NH4_final_table























# NOX ---------------------------------------------------------------------
  
# calculate mean percentage difference from T = 0 -----------------------

# ONLY for NOX-N, remove Enoggera as T=0 are all triplicate outliers,
# hence no initial starting concentration to compare against

# FOR NOW remove COOCHIN!!

NOX_difference <- percentage_pql_qaqc %>%
  filter(
    component == "NOX-N",
    !site %in% c("Enoggera", "Coochin")
  ) %>%
  
  # Calculate mean concentration at each holding time
  group_by(site, holding_time) %>%
  summarise(
    mean_concentration = mean(
      final_concentration,
      na.rm = TRUE
    ),
    
    # If ANY of the triplicate is <5×PQL = FAIL
    pql_qaqc = if_else(
      all(pql_qaqc == "PASS"),
      "PASS",
      "FAIL"
    ),
    
    .groups = "drop"
  ) %>%
  
  # Get T=0 concentration for each site
  group_by(site) %>%
  mutate(
    initial_concentration = mean_concentration[holding_time == 0]
  ) %>%
  ungroup() %>%
  
  # Calculate percentage difference from T=0
  mutate(
    percent_difference =
      (
        (mean_concentration - initial_concentration) /
          initial_concentration
      ) * 100
  )


# Create line segments for PASS/FAIL 5×PQL status -----------------------

NOX_segments <- NOX_difference %>%
  arrange(site, holding_time) %>%
  group_by(site) %>%
  mutate(
    next_holding_time = lead(holding_time),
    next_percent_difference = lead(percent_difference),
    next_status = lead(pql_qaqc)
  ) %>%
  ungroup() %>%
  filter(!is.na(next_holding_time)) %>%
  mutate(
    segment_status = if_else(
      next_status == "FAIL",
      "FAIL",
      "PASS"
    )
  )

# plot the percentage graph -----------------------------------------------

ggplot(
  NOX_difference,
  aes(
    x = holding_time,
    y = percent_difference,
    colour = site
  )
) +
  
  # Red zone below -20%
  geom_rect(
    xmin = -Inf,
    xmax = Inf,
    ymin = -Inf,
    ymax = -20,
    fill = "#F4CCCC",
    alpha = 0.08,
    inherit.aes = FALSE
  ) +
  
  # Green zone ±20%
  geom_rect(
    xmin = -Inf,
    xmax = Inf,
    ymin = -20,
    ymax = 20,
    fill = "#D9EAD3",
    alpha = 0.08,
    inherit.aes = FALSE
  ) +
  
  # Red zone above +20%
  geom_rect(
    xmin = -Inf,
    xmax = Inf,
    ymin = 20,
    ymax = Inf,
    fill = "#F4CCCC",
    alpha = 0.08,
    inherit.aes = FALSE
  ) +
  
  # -20% boundary
  geom_hline(
    yintercept = -20,
    linetype = "dashed",
    colour = "#D9EAD3"
  ) +
  
  # +20% boundary
  geom_hline(
    yintercept = 20,
    linetype = "dashed",
    colour = "#D9EAD3"
  ) +
  
  # 0% = no change
  geom_hline(
    yintercept = 0,
    colour = "grey50"
  ) +
  # PASS/FAIL line segments
  geom_segment(
    data = NOX_segments,
    aes(
      x = holding_time,
      xend = next_holding_time,
      y = percent_difference,
      yend = next_percent_difference,
      colour = site,
      linetype = segment_status
    ),
    linewidth = 0.8
  ) +
  # Points
  geom_point(
    data = NOX_difference,
    aes(
      x = holding_time,
      y = percent_difference,
      colour = site
    ),
    size = 2.5
  ) +
  
  # Solid = PASS
  # Dotted = FAIL
  scale_linetype_manual(
    values = c(
      "PASS" = "solid",
      "FAIL" = "dotted"
    ),
    labels = c(
      "PASS" = "≥5×PQL",
      "FAIL" = "<5×PQL"
    )
  ) +
  
  scale_x_continuous(
    trans = "pseudo_log",
    breaks = c(
      0, 1, 2, 3, 6, 9, 12,
      24, 48, 96, 168, 336, 672
    )
  ) +
  scale_y_continuous(
    breaks = seq(-100, 100, by = 20)
  ) +
  labs(
    x = "Holding time (h)",
    y = "Percentage Difference from T=0 (%)",
    colour = "Site",
    linetype = "5×PQL Rule",
    title = expression("Percentage Difference in NOX-N from T=0 During Refrigerated Storage")
  ) +
  
  theme_classic()




# NOX Modelling The Intercept (Critical Holding Time) ---------------------

#remove enoggera and coochin (for now)

NOX_model_data <- percentage_pql_qaqc %>%
  filter(
    component == "NOX-N",
    pql_qaqc == "PASS",
    !site %in% c("Enoggera", "Coochin")
  ) %>%
  group_by(site, holding_time) %>%
  summarise(
    mean_concentration = mean(
      final_concentration,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

#create first-order decay model
NOX_models <- NOX_model_data %>%
  group_by(site) %>% 
  nest() %>% 
  mutate(
    C0 = purrr::map_dbl( 
      data,
      ~ .x$mean_concentration[.x$holding_time == 0] 
    ),
    
    criterion_80 = 0.8 * C0, 
    
    model = purrr::map( 
      data,
      ~ lm(  
        log(mean_concentration) ~ holding_time,
        data = .x
      )
    )
  )

NOX_critical_times <- NOX_models %>% 
  mutate(
    intercept = purrr::map_dbl( 
      model,
      ~ coef(.x)[1] 
    ),
    
    slope = purrr::map_dbl(
      model,
      ~ coef(.x)[2] 
    ),
    
    critical_holding_time = ( 
      log(criterion_80) - intercept 
    ) / slope
  )%>%
  mutate(
    critical_holding_time = if_else(
      critical_holding_time < 0 | critical_holding_time > 672, 
      ">672 h",
      paste0(round(critical_holding_time, 1), " h")
    )
  ) %>%
 
  select(
    Site = site,
    Initial_Concentration = C0,
    Critical_Holding_Time = critical_holding_time
  )

NOX_final_table <- NOX_critical_times %>%
  mutate(
    Critical_Holding_Time_Days = case_when(
      Critical_Holding_Time == ">672 h" ~ ">28 days",
      TRUE ~ paste0(
        round(
          as.numeric(sub(" h", "", Critical_Holding_Time)) / 24,
          1
        ),
        " days"
      )
    )
  )

# View final table
NOX_final_table




# PO4-P-------------------------------------------------------------------


# calculate mean percentage difference from T = 0 -----------------------
#remove enoggera as no T=0 for PO4 as well
PO4_difference <- percentage_pql_qaqc %>%
  filter(
    component == "PO4-P",
    site != "Enoggera"
  ) %>%
  
  # Calculate mean concentration at each holding time
  group_by(site, holding_time) %>%
  summarise(
    mean_concentration = mean(
      final_concentration,
      na.rm = TRUE
    ),
    
    # If ANY of the triplicate is <5×PQL = FAIL
    pql_qaqc = if_else(
      all(pql_qaqc == "PASS"),
      "PASS",
      "FAIL"
    ),
    
    .groups = "drop"
  ) %>%
  
  # Get T=0 concentration for each site
  group_by(site) %>%
  mutate(
    initial_concentration = mean_concentration[holding_time == 0]
  ) %>%
  ungroup() %>%
  
  # Calculate percentage difference from T=0
  mutate(
    percent_difference =
      (
        (mean_concentration - initial_concentration) /
          initial_concentration
      ) * 100
  )


# Create line segments for PASS/FAIL 5×PQL status -----------------------

PO4_segments <- PO4_difference %>%
  arrange(site, holding_time) %>%
  group_by(site) %>%
  mutate(
    next_holding_time = lead(holding_time),
    next_percent_difference = lead(percent_difference),
    next_status = lead(pql_qaqc)
  ) %>%
  ungroup() %>%
  filter(!is.na(next_holding_time)) %>%
  mutate(
    segment_status = if_else(
      next_status == "FAIL",
      "FAIL",
      "PASS"
    )
  )

# plot the percentage graph -----------------------------------------------

ggplot(
  PO4_difference,
  aes(
    x = holding_time,
    y = percent_difference,
    colour = site
  )
) +
  
  # Red zone below -20%
  geom_rect(
    xmin = -Inf,
    xmax = Inf,
    ymin = -Inf,
    ymax = -20,
    fill = "#F4CCCC",
    alpha = 0.08,
    inherit.aes = FALSE
  ) +
  
  # Green zone ±20%
  geom_rect(
    xmin = -Inf,
    xmax = Inf,
    ymin = -20,
    ymax = 20,
    fill = "#D9EAD3",
    alpha = 0.08,
    inherit.aes = FALSE
  ) +
  
  # Red zone above +20%
  geom_rect(
    xmin = -Inf,
    xmax = Inf,
    ymin = 20,
    ymax = Inf,
    fill = "#F4CCCC",
    alpha = 0.08,
    inherit.aes = FALSE
  ) +
  
  # -20% boundary
  geom_hline(
    yintercept = -20,
    linetype = "dashed",
    colour = "#D9EAD3"
  ) +
  
  # +20% boundary
  geom_hline(
    yintercept = 20,
    linetype = "dashed",
    colour = "#D9EAD3"
  ) +
  
  # 0% = no change
  geom_hline(
    yintercept = 0,
    colour = "grey50"
  ) +
  # PASS/FAIL line segments
  geom_segment(
    data = PO4_segments,
    aes(
      x = holding_time,
      xend = next_holding_time,
      y = percent_difference,
      yend = next_percent_difference,
      colour = site,
      linetype = segment_status
    ),
    linewidth = 0.8
  ) +
  # Points
  geom_point(
    data = PO4_difference,
    aes(
      x = holding_time,
      y = percent_difference,
      colour = site
    ),
    size = 2.5
  ) +
  
  # Solid = PASS
  # Dotted = FAIL
  scale_linetype_manual(
    values = c(
      "PASS" = "solid",
      "FAIL" = "dotted"
    ),
    labels = c(
      "PASS" = "≥5×PQL",
      "FAIL" = "<5×PQL"
    )
  ) +
  
  scale_x_continuous(
    trans = "pseudo_log",
    breaks = c(
      0, 1, 2, 3, 6, 9, 12,
      24, 48, 96, 168, 336, 672
    )
  ) +
  scale_y_continuous(
    breaks = seq(-100, 100, by = 20)
  ) +
  labs(
    x = "Holding time (h)",
    y = "Percentage Difference from T=0 (%)",
    colour = "Site",
    linetype = "5×PQL Rule",
    title = expression("Percentage Difference in PO4-P from T=0 During Refrigerated Storage")
  ) +
  
  theme_classic()




# PO4 Modelling The Intercept (Critical Holding Time) ---------------------

#remove enoggera 

# PO4-P MODELLING ---------------------------------------------------------

# Only use PO4-P results that:
# 1. Passed the triplicate QA/QC
# 2. Passed the ≥5×PQL criterion
# 3. Are not from Enoggera, which has no valid T=0 baseline

PO4_model_data <- percentage_pql_qaqc %>%
  filter(
    component == "PO4-P",
    pql_qaqc == "PASS",
    site != "Enoggera"
  ) %>%
  
  # Calculate mean concentration at each holding time
  group_by(site, holding_time) %>%
  summarise(
    mean_concentration = mean(
      final_concentration,
      na.rm = TRUE
    ),
    .groups = "drop"
  )


# Create first-order decay model ------------------------------------------

PO4_models <- PO4_model_data %>%
  group_by(site) %>%
  nest() %>%
  mutate(
    
    # Initial concentration at T=0
    C0 = purrr::map_dbl(
      data,
      ~ .x$mean_concentration[.x$holding_time == 0]
    ),
    
    # 80% of the initial concentration = -20% stability boundary
    criterion_80 = 0.8 * C0,
    
    # First-order decay model:
    # log(C) = intercept + slope × holding time
    model = purrr::map(
      data,
      ~ lm(
        log(mean_concentration) ~ holding_time,
        data = .x
      )
    )
  )


# Calculate modelled critical holding time -------------------------------

PO4_critical_times <- PO4_models %>%
  mutate(
    
    # Model intercept
    intercept = purrr::map_dbl(
      model,
      ~ coef(.x)[1]
    ),
    
    # Model slope
    slope = purrr::map_dbl(
      model,
      ~ coef(.x)[2]
    ),
    
    # Solve the model for the point where concentration
    # reaches 80% of the initial concentration
    critical_holding_time = (
      log(criterion_80) - intercept
    ) / slope
  ) %>%
  
  # If the model does not cross the 80% criterion
  # within the 0–672 h experiment, report >672 h
  mutate(
    critical_holding_time = if_else(
      critical_holding_time < 0 |
        critical_holding_time > 672,
      ">672 h",
      paste0(
        round(critical_holding_time, 1),
        " h"
      )
    )
  ) %>%
  
  select(
    Site = site,
    Initial_Concentration = C0,
    Critical_Holding_Time = critical_holding_time
  )


# Convert critical holding time from hours to days -----------------------

PO4_final_table <- PO4_critical_times %>%
  mutate(
    Critical_Holding_Time_Days = case_when(
      
      Critical_Holding_Time == ">672 h" ~ ">28 days",
      
      TRUE ~ paste0(
        round(
          as.numeric(
            sub(" h", "", Critical_Holding_Time)
          ) / 24,
          1
        ),
        " days"
      )
    )
  )


# View final table
PO4_final_table
