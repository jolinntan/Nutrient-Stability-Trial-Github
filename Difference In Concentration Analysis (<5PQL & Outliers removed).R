rm(list = ls())
library(tidyverse)
library(ggplot2)

# absolute differences in concentrations between time points analysis (DIC - difference in concentration)


# Apply the 5×PQL QA/QC rule  ----------------------------------------------------------------------

# Only concentrations that PASS this criterion will be used for DIC calculations

dic_data <- all_sites %>% 
  select(
    site,
    holding_time,
    triplicate,
    component,
    final_concentration,
    pql,
    uncertainty
  )

dic_data_qaqc <- dic_data %>%
  mutate(
    threshold_5xPQL = 5 * pql,
    
    dic_qaqc = if_else(
      final_concentration >= threshold_5xPQL,
      "PASS",
      "FAIL"
    )
  )


# Keep only concentrations that passed the 5×PQL rule
dic_data <- dic_data_qaqc %>%
  filter(dic_qaqc == "PASS")


# remove triplicate outliers  ---------------------------------------------

# Calculate the uncertainty range for every individual concentration
dic_data_triplicate_qaqc <- dic_data %>%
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


# Remove failed triplicates from the main DIC dataset
dic_data <- dic_data_triplicate_qaqc %>%
  filter(triplicate_qaqc == "PASS")


# Calculate mean concentration at each holding time ----------------------------

dic_means <- dic_data %>%
  group_by(
    site,
    component,
    holding_time
  ) %>%
  summarise(
    mean_concentration = mean(
      final_concentration,
      na.rm = TRUE
    ),
    n = sum(!is.na(final_concentration)),
    .groups = "drop"
  )

# dic calculations ---------------------------------------------------

dic_data <- dic_means %>%
  arrange(
    site,
    component,
    holding_time
  ) %>%
  group_by(
    site,
    component
  ) %>%
  mutate(
    
    # Experimental time point number
    time_point = row_number(),
    
    # Change in concentration
    concentration_change =
      lag(mean_concentration) - mean_concentration, #lag means from the previous row's concentration subtract the one below (eg T6 conc (lag(mean_conc))- T9 conc (mean_conc))
    
    # Change in time point
    time_point_change =
      abs(time_point - lag(time_point)), #absolute so it will always be positive ( eg 48 hours - 24 hours)
    
    # Absolute difference in concentration
    dic =
      concentration_change / time_point_change
    
  ) %>%
  ungroup()


# NH4-N Absolute difference in concentration graph -----------------------------------------

NH4_dic_all_sites <- dic_data %>%
  filter(
    component == "NH4-N"
  ) %>%
  arrange(site, holding_time)

ggplot(
  NH4_dic_all_sites,
  aes(
    x = holding_time,
    y = dic,
    colour = site,
    group = site
  )
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  
  geom_line(
    linewidth = 1
  ) +
  
  geom_point(
    size = 2
  ) +
  
  labs(
    title = "Absolute differences in concentrations between time points (NH4-N)",
    x = "Holding time (hrs)",
    y = "Absolute difference in concentration (mg/L per time point)",
    colour = "Site"
  ) +
  
  scale_x_continuous(
    trans = scales::pseudo_log_trans(base = 10),
    breaks = c(
      0, 1, 2, 3, 6, 9, 12, 24,
      48, 96, 168, 336, 600
    )
  ) +
  
  theme_minimal() +
  
  theme(
    panel.grid = element_blank()
  )





# NOX-N Absolute difference in concentration graph -----------------------------------------

Nox_dic_all_sites <- dic_data %>%
  filter(
    component == "NOX-N"
  ) %>%
  arrange(site, holding_time)

ggplot(
  Nox_dic_all_sites,
  aes(
    x = holding_time,
    y = dic,
    colour = site,
    group = site
  )
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  
  geom_line(
    linewidth = 1
  ) +
  
  geom_point(
    size = 2
  ) +
  
  labs(
    title = "Absolute differences in concentrations between time points (NOX-N)",
    x = "Holding time (hrs)",
    y = "Absolute difference in concentration (mg/L per time point)",
    colour = "Site"
  ) +
  
  scale_x_continuous(
    trans = scales::pseudo_log_trans(base = 10),
    breaks = c(
      0, 1, 2, 3, 6, 9, 12, 24,
      48, 96, 168, 336, 600
    )
  ) +
  
  theme_minimal() +
  
  theme(
    panel.grid = element_blank()
  )






# PO4-P Absolute difference in concentration graph -----------------------------------------

PO4_dic_all_sites <- dic_data %>%
  filter(
    component == "PO4-P"
  ) %>%
  arrange(site, holding_time)

ggplot(
  PO4_dic_all_sites,
  aes(
    x = holding_time,
    y = dic,
    colour = site,
    group = site
  )
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  
  geom_line(
    linewidth = 1
  ) +
  
  geom_point(
    size = 2
  ) +
  
  labs(
    title = "Absolute differences in concentrations between time points (PO4-P)",
    x = "Holding time (hrs)",
    y = "Absolute difference in concentration (mg/L per time point)",
    colour = "Site"
  ) +
  
  scale_x_continuous(
    trans = scales::pseudo_log_trans(base = 10),
    breaks = c(
      0, 1, 2, 3, 6, 9, 12, 24,
      48, 96, 168, 336, 600
    )
  ) +
  
  theme_minimal() +
  
  theme(
    panel.grid = element_blank()
  )




# TKP Absolute difference in concentration graph -----------------------------------------

TKP_dic_all_sites <- dic_data %>%
  filter(
    component == "TKP"
  ) %>%
  arrange(site, holding_time)

ggplot(
  TKP_dic_all_sites,
  aes(
    x = holding_time,
    y = dic,
    colour = site,
    group = site
  )
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  
  geom_line(
    linewidth = 1
  ) +
  
  geom_point(
    size = 2
  ) +
  
  labs(
    title = "Absolute differences in concentrations between time points (TKP)",
    x = "Holding time (hrs)",
    y = "Absolute difference in concentration (mg/L per time point)",
    colour = "Site"
  ) +
  
  scale_x_continuous(
    trans = scales::pseudo_log_trans(base = 10),
    breaks = c(
      0, 1, 2, 3, 6, 9, 12, 24,
      48, 96, 168, 336, 600
    )
  ) +
  
  theme_minimal() +
  
  theme(
    panel.grid = element_blank()
  )




# DKP Absolute difference in concentration graph -----------------------------------------

DKP_dic_all_sites <- dic_data %>%
  filter(
    component == "DKP"
  ) %>%
  arrange(site, holding_time)

ggplot(
  DKP_dic_all_sites,
  aes(
    x = holding_time,
    y = dic,
    colour = site,
    group = site
  )
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  
  geom_line(
    linewidth = 1
  ) +
  
  geom_point(
    size = 2
  ) +
  
  labs(
    title = "Absolute differences in concentrations between time points (DKP)",
    x = "Holding time (hrs)",
    y = "Absolute difference in concentration (mg/L per time point)",
    colour = "Site"
  ) +
  
  scale_x_continuous(
    trans = scales::pseudo_log_trans(base = 10),
    breaks = c(
      0, 1, 2, 3, 6, 9, 12, 24,
      48, 96, 168, 336, 600
    )
  ) +
  
  theme_minimal() +
  
  theme(
    panel.grid = element_blank()
  )


view(dic_data)
