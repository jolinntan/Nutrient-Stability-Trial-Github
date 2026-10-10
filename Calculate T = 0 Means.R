#calculate mean and sd

t0_mean <- all_sites_triplicate_qaqc_pass %>% 
  select(
    site,
    holding_time,
    triplicate,
    component,
    final_concentration,
    pql,
    uncertainty
  )

# Calculate T = 0 mean and SD for each site and analyte

t0_mean <- all_sites_triplicate_qaqc_pass %>%
  filter(holding_time == 0) %>%
  group_by(site, component) %>%
  summarise(
    n = sum(!is.na(final_concentration)),
    mean_concentration = round(
      mean(final_concentration, na.rm = TRUE), 3
    ),
    sd_concentration = round(
      sd(final_concentration, na.rm = TRUE), 3
    ),
    .groups = "drop"
  )

# View results
View(t0_mean)
