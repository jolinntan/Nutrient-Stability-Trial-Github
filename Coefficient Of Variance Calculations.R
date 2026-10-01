#create new dataframe for CV (Coefficient of Variance) calcuations, pick out what columns i need from all_sites

cv_data <- all_sites %>% 
  select(
    site,
    customer_id,
    sample_desc,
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
  "~/Documents/Failed_Samples_5PQL_CV_Calculations.xlsx",
  overwrite = TRUE
)

#filter out only the "passed" concentrations which will be included in the CV analysis 
cv_data <- cv_data_qaqc %>%
  filter(cv_qaqc == "PASS")

view(cv_data)

#STEP 1 : is one nutrient more variable than the other nutrients across the entire dataset?

cv_nutrient <- cv_data %>%
  group_by(component) %>% #look at the component column
  summarise(
    n = sum(!is.na(final_concentration)),
    
    mean = mean(final_concentration, na.rm = TRUE), #calculate the mean for EACH type of nutrient 
    
    sd = sd(final_concentration, na.rm = TRUE), #calculate the SD for EACH type of nutrient
    
    CV = (sd / mean) * 100,
    
    .groups = "drop" #remove the grouping after it finishes calculating my summary statistics
  )

view(cv_nutrient)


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

#STEP 3: Does variability increase as holding time increases?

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
    y = "Holding Time (hours)",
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
    y = "Holding Time (hours)",
    fill = "CV (%)",
    title = "Triplicate CV Across Holding Time, Nutrient and Site"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank()
  )



