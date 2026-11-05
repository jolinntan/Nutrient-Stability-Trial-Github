# ============================================================
# PERCENTAGE DIFFERENCE GRAPH AND MODEL CRITICAL HOLDING TIME
#
# Purpose:
# Calculate and visualise percentage changes in NH4-N, NOX-N
# and PO4-P concentrations relative to T=0 during refrigerated
# storage. 
# Distinguishes results that pass or fail the 5×PQL
# criterion and uses first-order decay models to estimate the
# critical holding time at a 20% change from initial concentration.
#
# Input:
# - all_sites_triplicate_qaqc_pass
# - percentage_pql_qaqc
#
# Outputs:
# - Percentage difference plots with 5×PQL PASS/FAIL indicators.
# - Modelled critical holding times (hours and days) by site.
# ============================================================

rm(list = ls())
library(tidyverse)
library(ggplot2)

#create new dataframe for percentage difference

percentage_data <- all_sites_triplicate_qaqc_pass %>% 
  select(
    site,
    holding_time,
    triplicate,
    component,
    final_concentration,
    pql,
    uncertainty
  )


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

percentage_pql_qaqc_fail <- percentage_pql_qaqc %>%
  filter(pql_qaqc == "FAIL")

percentage_pql_qaqc_pass <- percentage_pql_qaqc %>%
  filter(pql_qaqc == "PASS")

view(percentage_pql_qaqc_fail) #appendix?

# Keep ALL values so they can be plotted as solid (PASS) or dotted lines (FAIL)


# NH4-N -----------------------------------------------------------------

NH4_difference <- percentage_pql_qaqc %>%
  filter(component == "NH4-N") %>%
  
  # Calculate mean concentration and 5×PQL status
  # at each site × holding time
  group_by(site, holding_time) %>%
  summarise(
    
    # Mean is calculated using ALL retained triplicates
    mean_concentration = mean(
      final_concentration,
      na.rm = TRUE
    ),
    
    # Count how many triplicates pass/fail 5×PQL
    # PASS mean = all 3 triplicates ≥5×PQL
    # FAIL mean = at least 1 triplicate <5×PQL
    
    n_pass = sum(
      pql_qaqc == "PASS",
      na.rm = TRUE
    ),
    
    n_fail = sum(
      pql_qaqc == "FAIL",
      na.rm = TRUE
    ),
    
    # Mean PASS only when ALL 3 triplicates pass
    # Mean FAIL when ANY triplicate fails
    pql_qaqc = if_else(
      n_pass == 3,
      "PASS",
      "FAIL"
    ),
    
    .groups = "drop"
  ) %>%
  
  # Get T=0 concentration for each site
  group_by(site) %>%
  mutate(
    initial_concentration =
      mean_concentration[holding_time == 0]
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



NH4_segments <- NH4_difference %>%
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
      pql_qaqc == "FAIL" | next_status == "FAIL",
      "FAIL",
      "PASS"
    )
  )

view(NH4_difference)
view(PO4_difference)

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
  
  # failed means (any mean that contains a conc that failed 5pql rule) = hollow.. pass means (3 valid >5PQL triplicates used)
  geom_point(
    data = NH4_difference,
    aes(
      x = holding_time,
      y = percent_difference,
      colour = site,
      shape = pql_qaqc
    ),
    size = 2.8,
    stroke = 1.2
  ) +
  
  scale_shape_manual(
    name = "Calculated Mean",
    values = c(
      "PASS" = 16,  # solid circle ●
      "FAIL" = 1    # hollow circle ○
    ),
    labels = c(
      "PASS" = "All triplicates ≥5×PQL",
      "FAIL" = "≥1 triplicate <5×PQL"
    )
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
    linetype = "Line Segments",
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
      
      # If degradation is predicted after the experiment,
      # report as >28 days
      Critical_Holding_Time == ">672 h" ~ ">28 days",
      
      # If no critical holding time could be calculated,
      # keep it as NA
      is.na(Critical_Holding_Time) ~ NA_character_,
      
      # Otherwise convert hours to days
      TRUE ~ paste0(
        round(
          readr::parse_number(Critical_Holding_Time) / 24,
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

NOX_difference <- percentage_pql_qaqc %>%
  filter(component == "NOX-N") %>%
  
  
  # Calculate mean concentration and 5×PQL status
  # at each site × holding time
  group_by(site, holding_time) %>%
  summarise(
    
    # Mean is calculated using ALL retained triplicates
    mean_concentration = mean(
      final_concentration,
      na.rm = TRUE
    ),
    
    # Count how many triplicates pass/fail 5×PQL
    # PASS mean = all 3 triplicates ≥5×PQL
    # FAIL mean = at least 1 triplicate <5×PQL
    
    n_pass = sum(
      pql_qaqc == "PASS",
      na.rm = TRUE
    ),
    
    n_fail = sum(
      pql_qaqc == "FAIL",
      na.rm = TRUE
    ),
    
    # Mean PASS only when ALL 3 triplicates pass
    # Mean FAIL when ANY triplicate fails
    pql_qaqc = if_else(
      n_pass == 3,
      "PASS",
      "FAIL"
    ),
    
    .groups = "drop"
  ) %>%
  
  # Get T=0 concentration for each site
  group_by(site) %>%
  mutate(
    initial_concentration =
      mean_concentration[holding_time == 0]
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
      pql_qaqc == "FAIL" | next_status == "FAIL",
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
  
  # failed means (any mean that contains a conc that failed 5pql rule) = hollow.. pass means (3 valid >5PQL triplicates used)
  geom_point(
    data = NOX_difference,
    aes(
      x = holding_time,
      y = percent_difference,
      colour = site,
      shape = pql_qaqc
    ),
    size = 2.8,
    stroke = 1.2
  ) +
  
  scale_shape_manual(
    name = "Calculated Mean",
    values = c(
      "PASS" = 16,  # solid circle ●
      "FAIL" = 1    # hollow circle ○
    ),
    labels = c(
      "PASS" = "All triplicates ≥5×PQL",
      "FAIL" = "≥1 triplicate <5×PQL"
    )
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
    linetype = "Line Segments",
    title = expression("Percentage Difference in NOx-N from T=0 During Refrigerated Storage")
  ) +
  
  theme_classic()






# NOX modeeling try again -------------------------------------------------

# NOX Modelling The Intercept (Critical Holding Time) ---------------------

NOX_model_data <- percentage_pql_qaqc_pass %>%
  filter(
    component == "NOX-N"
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
      ~ .x$mean_concentration[.x$holding_time == 0][1]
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
  ) %>%
  mutate(
    critical_holding_time = case_when(
      site == "Enoggera" ~ NA_character_,
      
      critical_holding_time < 0 |
        critical_holding_time > 672 ~ ">672 h",
      
      TRUE ~ paste0(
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

NOX_final_table <- NOX_critical_times %>%
  mutate(
    Critical_Holding_Time_Days = case_when(
      is.na(Critical_Holding_Time) ~ NA_character_,
      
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


# should ignore this one (OLD way when enoggera was still calculating critical holding time when it shouldnt be) NOX Modelling The Intercept (Critical Holding Time) ---------------------

NOX_model_data <- percentage_pql_qaqc %>%
  filter(
    component == "NOX-N",
    pql_qaqc == "PASS"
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
PO4_difference <- percentage_pql_qaqc %>%
  filter(component == "PO4-P") %>%
  
  # Calculate mean concentration and 5×PQL status
  # at each site × holding time
  group_by(site, holding_time) %>%
  summarise(
    
    # Mean is calculated using ALL retained triplicates
    mean_concentration = mean(
      final_concentration,
      na.rm = TRUE
    ),
    
    # Count how many triplicates pass/fail 5×PQL
    # PASS mean = all 3 triplicates ≥5×PQL
    # FAIL mean = at least 1 triplicate <5×PQL
    
    n_pass = sum(
      pql_qaqc == "PASS",
      na.rm = TRUE
    ),
    
    n_fail = sum(
      pql_qaqc == "FAIL",
      na.rm = TRUE
    ),
    
    # Mean PASS only when ALL 3 triplicates pass
    # Mean FAIL when ANY triplicate fails
    pql_qaqc = if_else(
      n_pass == 3,
      "PASS",
      "FAIL"
    ),
    
    .groups = "drop"
  ) %>%
  
  # Get T=0 concentration for each site
  group_by(site) %>%
  mutate(
    initial_concentration =
      mean_concentration[holding_time == 0]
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
      pql_qaqc == "FAIL" | next_status == "FAIL",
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
  
  # failed means (any mean that contains a conc that failed 5pql rule) = hollow.. pass means (3 valid >5PQL triplicates used)
  geom_point(
    data = PO4_difference,
    aes(
      x = holding_time,
      y = percent_difference,
      colour = site,
      shape = pql_qaqc
    ),
    size = 2.8,
    stroke = 1.2
  ) +
  
  scale_shape_manual(
    name = "Calculated Mean",
    values = c(
      "PASS" = 16,  # solid circle ●
      "FAIL" = 1    # hollow circle ○
    ),
    labels = c(
      "PASS" = "All triplicates ≥5×PQL",
      "FAIL" = "≥1 triplicate <5×PQL"
    )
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
    linetype = "Line Segments",
    title = expression("Percentage Difference in PO"[4]*"-P from T=0 During Refrigerated Storage")
  ) +
  
  theme_classic()




# PO4 Modelling The Intercept (Critical Holding Time) ---------------------

# PO4-P MODELLING ---------------------------------------------------------

# Only use PO4-P results that:
# 1. Passed the triplicate QA/QC
# 2. Passed the ≥5×PQL criterion
# 3. Are not from Enoggera, which has no valid T=0 baseline

PO4_model_data <- percentage_pql_qaqc %>%
  filter(
    component == "PO4-P",
    pql_qaqc == "PASS"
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


# remove the sites that have <5pql values at the point they cross the > 20% line
#remove coochin, yarra, enoggera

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

PO4_final_table <- PO4_final_table %>%
  filter(
    !Site %in% c("Coochin", "Yarrapinni", "Enoggera")
  )

# View final table
PO4_final_table