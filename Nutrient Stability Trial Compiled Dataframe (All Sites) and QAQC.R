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



#export to excel sheet all_sites for easy viewing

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
