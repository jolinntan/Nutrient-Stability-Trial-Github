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

all_sites <- all_sites %>%
  mutate(
    holding_time = as.numeric(str_extract(sample_desc, "(?<=T=)\\d+")),
    triplicate = as.numeric(str_extract(sample_desc, "(?<=,)\\d+"))
  )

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




# STEP 1: Prepare data

all_sites <- all_sites %>%
  mutate(
    concentration = as.numeric(concentration),
    pql = as.numeric(pql),
    uncertainty = as.numeric(uncertainty),
    sample_desc = str_to_lower(sample_desc)
  )


# STEP 2: Define blank QA/QC

all_sites <- all_sites %>%
  mutate(
    blank_qc = case_when(
      sample_desc == "field blank" & is.na(pql) ~ "NO PQL",
      sample_desc == "field blank" & concentration <= 2 * pql ~ "PASS",
      sample_desc == "field blank" & concentration > 2 * pql ~ "FAIL",
      
      sample_desc == "transport blank" & is.na(pql) ~ "NO PQL",
      sample_desc == "transport blank" & concentration <= 2 * pql ~ "PASS",
      sample_desc == "transport blank" & concentration > 2 * pql ~ "FAIL",
      
      TRUE ~ NA_character_
    )
  )


# STEP 3: Define spike targets

spike_targets <- tibble(
  component = c("NOX-N", "PO4-P", "NH4-N"),
  target_value = c(0.102, 0.100, 0.0949)
)


# STEP 4: Calculate spike acceptance ranges

all_sites <- all_sites %>%
  left_join(spike_targets, by = "component") %>%
  mutate(
    target = if_else(sample_desc == "qc spike", target_value, NA_real_),
    
    uncertainty_absolute = if_else(
      sample_desc == "qc spike",
      target * (uncertainty / 100),
      NA_real_
    ),
    
    spike_lower = target - uncertainty_absolute,
    spike_upper = target + uncertainty_absolute,
    
    qc_spike = case_when(
      sample_desc != "qc spike" ~ NA_character_,
      is.na(target) ~ "NO TARGET",
      is.na(uncertainty) ~ "NO UNCERTAINTY",
      concentration >= spike_lower & concentration <= spike_upper ~ "PASS",
      concentration < spike_lower | concentration > spike_upper ~ "FAIL"
    )
  ) %>%
  select(-target_value)


# STEP 5: Create Field Blank table

field_blank_table <- all_sites %>%
  filter(
    sample_desc == "field blank",
    component %in% c("NOX-N", "PO4-P", "NH4-N")
  ) %>%
  select(site, customer_id, component, concentration, pql, blank_qc)


# STEP 6: Create Transport Blank table

transport_blank_table <- all_sites %>%
  filter(
    sample_desc == "transport blank",
    component %in% c("NOX-N", "PO4-P", "NH4-N")
  ) %>%
  select(site, customer_id, component, concentration, pql, blank_qc)


# STEP 7: Create QC Spike table

spike_table <- all_sites %>%
  filter(
    sample_desc == "qc spike",
    component %in% c("NOX-N", "PO4-P", "NH4-N")
  ) %>%
  select(
    site, customer_id, component,
    concentration, target,
    uncertainty, spike_lower, spike_upper, qc_spike
  )


# STEP 8: Create summary by site

qaqc_summary <- bind_rows(
  field_blank_table %>%
    mutate(qaqc_type = "Field Blank", result = blank_qc),
  
  transport_blank_table %>%
    mutate(qaqc_type = "Transport Blank", result = blank_qc),
  
  spike_table %>%
    mutate(qaqc_type = "QC Spike", result = qc_spike)
) %>%
  group_by(site, qaqc_type) %>%
  summarise(
    total = n(),
    passed = sum(result == "PASS", na.rm = TRUE),
    failed = sum(result == "FAIL", na.rm = TRUE),
    check = sum(!result %in% c("PASS", "FAIL"), na.rm = TRUE),
    
    overall_result = case_when(
      total == 0 ~ "NO DATA",
      failed > 0 ~ "FAIL",
      check > 0 ~ "CHECK",
      TRUE ~ "PASS"
    ),
    .groups = "drop"
  )


# STEP 9: View tables

View(field_blank_table)
View(transport_blank_table)
View(spike_table)
View(qaqc_summary)


# STEP 10: Export to Excel

write.xlsx(
  qaqc_summary,
  "~/Documents/Appendix_QAQC_Summary.xlsx",
  overwrite = TRUE
)
