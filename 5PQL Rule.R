
# Apply the 5×PQL QA/QC rule  ----------------------------------------------------------------------

# Only concentrations that PASS this criterion will be used for DIC calculations

# Only concentrations that PASS this criterion will be used for DIC calculations

pql_data <- all_sites %>% 
  select(
    site,
    holding_time,
    triplicate,
    component,
    final_concentration,
    pql,
    uncertainty
  )

pql_data_qaqc <- pql_data %>%
  mutate(
    threshold_5xPQL = 5 * pql,
    
    pql_qaqc = if_else(
      final_concentration >= threshold_5xPQL,
      "PASS",
      "FAIL"
    )
  )

# Keep only concentrations that passed the 5×PQL rule
pql_data <- pql_data_qaqc %>%
  filter(pql_qaqc == "PASS")



#for appendix make a table of the values that failed (ie conc < 5*pql)

# Create table of concentrations that failed the 5×PQL rule

failed_5pql <- pql_data_qaqc %>%
  filter(pql_qaqc == "FAIL") %>%
  select(
    site,
    component,
    holding_time,
    triplicate,
    final_concentration,
    pql,
    threshold_5xPQL,
    uncertainty,
    pql_qaqc
  )

# View the failed values
View(failed_5pql)

# Export to Excel
write.xlsx(
  failed_5pql,
  "~/Documents/Failed_Samples_5xPQL.xlsx",
  overwrite = TRUE
)