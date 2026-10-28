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

#how many concentrations passed or failed the 5XPQL rule
table(cv_data_qaqc$cv_qaqc, useNA = "ifany")

#create a table to show exactly which failed (concentrations that are <5XPQL which will be excluded from CV analysis) (may want to keep this table in my appendix)
failed_samples <- cv_data_qaqc %>%
  filter(cv_qaqc == "FAIL") %>%
  select(
    site,
    component,
    holding_time,
    triplicate,
    final_concentration,
    pql,
    threshold_5xPQL,
    cv_qaqc
  )

View(failed_samples)

#save as excel table
write.xlsx(
  failed_samples,
  "~/Desktop/Failed_Samples_5PQL_CV_Calculations.xlsx",
  overwrite = TRUE
)

#filter out only the "passed" concentrations which will be included in the CV analysis 
cv_data <- cv_data_qaqc %>%
  filter(cv_qaqc == "PASS")

view(cv_data)

#STEP 2 : Which sites show greater variability for each nutrient?

view(cv_data)

cv_site_nutrient <- cv_data %>%
  group_by(site, component) %>%
  summarise(
    n = sum(!is.na(final_concentration)),
    
    mean = mean(final_concentration, na.rm = TRUE),
    
    sd = sd(final_concentration, na.rm = TRUE),
    
    CV = (sd / mean) * 100,
    
    .groups = "drop"
  )

view(cv_site_nutrient)

#do a heat map for site and nutrients

ggplot(
  cv_site_nutrient,
  aes(
    x = component,
    y = site,
    fill = CV
  )
) +
  geom_tile() + #geom_tile tells it its a heat map were making
  geom_text(
    aes(
      label = if_else(
        is.na(CV),
        "",
        paste0(round(CV, 1), "%")
      )
    )
  ) +
  scale_fill_distiller(
    palette = "Blues",
    direction = 1,
    na.value = "transparent"
  ) +
  labs(
    x = "Nutrient",
    y = "Site",
    fill = "CV (%)",
    title = "Coefficient of Variation by Site and Nutrient"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank()
  )

#STEP 3: Does variability increase as holding time increases? (wrong need to do the newly discussed avaerage thing, need hayley to help)

cv_holding_nutrient <- cv_data %>%
  group_by(holding_time, component) %>%
  summarise(
    n = sum(!is.na(final_concentration)),
    
    mean = mean(final_concentration, na.rm = TRUE),
    
    sd = sd(final_concentration, na.rm = TRUE),
    
    CV = (sd / mean) * 100,
    
    .groups = "drop"
  ) %>%
  arrange(component, holding_time)

view(cv_holding_nutrient)

#Plot heat map for holding time and nutrients

ggplot(
  cv_holding_nutrient,
  aes(
    x = component,
    y = factor(holding_time),
    fill = CV
  )
) +
  geom_tile() + #geom_tile tells it its a heat map were making
  geom_text(
    aes(
      label = if_else(
        is.na(CV),
        "",
        paste0(round(CV, 1), "%")
      )
    )
  ) +
  scale_fill_distiller(
    palette = "Blues",
    direction = 1,
    na.value = "transparent"
  ) +
  labs(
    x = "Nutrient",
    y = "Holding Time (h)",
    fill = "CV (%)",
    title = "Coefficient of Variation by Holding Time and Nutrient"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank()
  )

 

#STEP 4: Does triplicate variability change with holding time at each site for each nutrient?

cv_site_holding_nutrient <- cv_data %>%
  group_by(
    site,
    holding_time,
    component
  ) %>%
  summarise(
    
    n = sum(!is.na(final_concentration)),
    
    mean = mean(
      final_concentration,
      na.rm = TRUE
    ),
    
    sd = sd(
      final_concentration,
      na.rm = TRUE
    ),
    
    CV = (sd / mean) * 100,
    
    .groups = "drop"
  ) %>%
  arrange(
    site,
    component,
    holding_time
  )


view(cv_site_holding_nutrient)

#Heat Map for EACH site and fit into one figure

ggplot(
  cv_site_holding_nutrient,
  aes(
    x = component,
    y = factor(holding_time),
    fill = CV
  )
) +
  geom_tile() +
  geom_text(
    aes(
      label = if_else(
        is.na(CV),
        "",
        paste0(round(CV, 1), "%")
      )
    )
  ) +
  facet_wrap(~ site) + # put all 5 sites into one figure
  scale_fill_distiller(
    palette = "Blues",
    direction = 1,
    na.value = "transparent"
  ) +
  labs(
    x = "Nutrient",
    y = "Holding Time (h)",
    fill = "CV (%)",
    title = "Triplicate CV Across Holding Time, Nutrient and Site"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank()
  )















# Step 5  -----------------------------------------------------------------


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




