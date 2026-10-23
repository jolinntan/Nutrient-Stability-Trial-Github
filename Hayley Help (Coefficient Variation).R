

# Load all the data -------------------------------------------------------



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
      site == "coochin" ~ "Coochin",
      site == "coochinspike" ~ "Coochin Spiked",
      site == "brisbane river" ~ "Brisbane River",
      site == "enoggera" ~ "Enoggera",
      site == "yarraphinni" ~ "Yarrapinni",
      site == "milli q spiked" ~ "Milli Q Spiked",
      TRUE ~ site
    )
  )

#Filter out the 3 analytes I care about doing analysis on from all_sites 

all_sites <- all_sites %>%
  filter(
    component %in% c(
      "NOX-N",
      "PO4-P",
      "NH4-N",
    ),
    !is.na(holding_time),
    !is.na(triplicate)
  ) %>%
  mutate(
    concentration = as.numeric(concentration),
    pql = as.numeric(pql),
    uncertainty = as.numeric(uncertainty)
  )

#create new dataframe for CV (Coefficient of Variance) calcuations, pick out what columns i need from all_sites

cv_data <- all_sites_triplicate_qaqc_pass %>% 
  select(
    site,
    holding_time,
    triplicate,
    component,
    final_concentration,
    uncertainty,
    pql
  )


# QA/QC FILTER FOR CV ANALYSIS

# PASS = final concentration >= 5 × PQL
# FAIL = final concentration < 5 × PQL

# Only PASS samples will be used for CV calculations and included in heat maps.

cv_data_qaqc <- cv_data %>%
  mutate(
    threshold_5xPQL = 5 * pql,
    
    cv_qaqc = if_else(
      final_concentration >= threshold_5xPQL,
      "PASS",
      "FAIL"
    )
  )


#filter out only the "passed" concentrations which will be included in the CV analysis 
cv_data <- cv_data_qaqc %>%
  filter(cv_qaqc == "PASS")



# CV Calculations ---------------------------------------------------------

# Calculate CV for each site, nutrient and holding time
# Use the three triplicate measurements at each time point

cv_by_site_time <- cv_data %>%
  group_by(site, component, holding_time) %>%
  summarise(
    n_valid = sum(!is.na(final_concentration)),
    
    mean_concentration = mean(
      final_concentration,
      na.rm = TRUE
    ),
    
    sd_concentration = sd(
      final_concentration,
      na.rm = TRUE
    ),
    
    # Calculate CV only when all 3 triplicates passed QA/QC
    CV = if_else(
      n_valid == 3 & mean_concentration > 0,
      (sd_concentration / mean_concentration) * 100,
      NA_real_
    ),
    
    .groups = "drop"
  )

View(cv_by_site_time)


# STEP 3: Average the site-specific CVs for each nutrient at each holding time

cv_average_by_time <- cv_by_site_time %>%
  group_by(component, holding_time) %>%
  summarise(
    n_sites = sum(!is.na(CV)),
    
    # Average CV across the six sites only if all six
    # have a valid CV at this holding time
    mean_CV = if_else(
      n_sites == 6,
      mean(CV, na.rm = TRUE),
      NA_real_
    ),
    
    .groups = "drop"
  ) %>%
  arrange(component, holding_time)

View(cv_average_by_time)


# STEP 4: Calculate one overall average CV per nutrient
# by averaging the time-point averages

cv_final_summary <- cv_average_by_time %>%
  group_by(component) %>%
  summarise(
    n_holding_times = sum(!is.na(mean_CV)),
    
    overall_mean_CV = if_else(
      n_holding_times > 0,
      mean(mean_CV, na.rm = TRUE),
      NA_real_
    ),
    
    .groups = "drop"
  ) %>%
  arrange(overall_mean_CV)


View(cv_final_summary)


#PLOT it!

# STEP 5: Heat map of average triplicate CV across six sites

library(ggplot2)
library(dplyr)

ggplot(
  cv_average_by_time,
  aes(
    x = factor(holding_time, levels = sort(unique(holding_time))),
    y = component,
    fill = mean_CV
  )
) +
  geom_tile(
    colour = "white",
    linewidth = 0.5
  ) +
  geom_text(
    aes(
      label = if_else(
        is.na(mean_CV),
        "",
        paste0(round(mean_CV, 1), "%")
      )
    ),
    size = 3.5
  ) +
  scale_fill_distiller(
    palette = "Blues",
    direction = 1,
    na.value = "grey90",
    name = "Average CV (%)"
  ) +
  labs(
    title = "Average Triplicate Variability Across Holding Times",
    subtitle = "Mean site-specific CV across six sites; cells are shown only when all six sites have valid CVs",
    x = "Holding Time (hours)",
    y = "Nutrient"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(size = 9),
    panel.grid = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title = element_text(face = "bold")
  )




