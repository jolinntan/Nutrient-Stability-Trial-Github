
# Data Wrangling ----------------------------------------------------------


library(tidyverse)
library(ggplot2)
library(readxl)
install.packages("openxlsx")
library(openxlsx)

# Read in your data, change out the sites!
file <- "Initial Range Finding Test Results (Redone 19 June 2026) - Lab batch 9020 - Lab job 26-0165.xlsx"

#colNames = FALSE is to ensure that R doesnt automatically see row 1 as the header.
#read in sheet 2
sample_details <- read.xlsx(
  file,
  sheet = 2,
  colNames = FALSE
)

#read in sheet 3
results <- read.xlsx(
  file,
  sheet = 3,
  colNames = FALSE
)

#read in sheet 5
method_details <- read.xlsx(
  file,
  sheet = 5,
  colNames = FALSE
)

#now pull out from sheet 2 which is sample details, the columns customer id and comment to add to my final dataframe
sample_info <- sample_details %>%
  select(
    customer_id = 3,
    comment = 12
  ) %>%
  slice(-(1:10)) %>% #Remove rows 1 through 10 (Keep rows 11 onwards. Row 10 = header) Remove the junk/header rows at the top
  filter(!is.na(customer_id)) #Keep only rows where customer_id is NOT missing. Remove blank rows.

#check sheet 2 if this is the correct dataframe you want (in terms of info from sheet 2)
view(sample_info)

#start working on sheet 3 which is Results CA
#check initial dataframe
view(results)

#what ROWS do i want?
#pull out the nutrient headers
analytes <- results[9, ]

#pull out the units
units <- results[10, ]

#get the data 
results_data <- results %>%
  slice(11:n())

view(results_data)

#select columns i want
results_clean <- results_data %>%
  select(
    customer_id = 7, #Customer ID = column 7
    12:25 #Nutrient results start on column 12 till column 25
  )

#R currently sees those columns as something like: X1 X2 X3, now give the nutrient columns their proper names.
view(results_clean)

#changing from X16 | X17 | X18 | X19, to customer_id | NOX-N | PO4-P | NH4-N | TKN | TKP | DKN | ...

names(results_clean) <- c(
  "customer_id",
  as.character(unlist(analytes[12:25]))
)

#double check
view(results_clean)

#Remove completely empty results, Some of your rows contain "-" rather than actual results (blanks)

#convert - to NA

results_clean <- results_clean %>%
  mutate(
    across(
      -customer_id,
      ~ na_if(as.character(.), "-")
    )
  )

#before :wide format because each nutrient has its own column. After : "long format" with components (nutrients) listed down

results_long <- results_clean %>%
  pivot_longer(
    cols = -customer_id,
    names_to = "component", #Take the names of my existing nutrient columns and put them into a new column called component
    values_to = "concentration" #Take the actual values inside those nutrient columns and put them into a new column called concentration
  ) %>%
  filter(!is.na(concentration)) #concentration was NA gets removed.

#separating the operator from the numerical value for eg <0.001 values 

results_long <- results_long %>% #Pipe %>% -> Take my existing results_long dataframe and apply the following changes to it
  #mutate is used to create new columns or change existing columns.
  mutate(  #after mutate you'll have: concentration	and result_operator as 2 separate columns
    
    result_operator = ifelse( #Create a new column called result_operator
      
      grepl("^<", concentration), #Change the existing concentration column, which now has a mix of values (0.01) and <0.001 type values. Does the value in concentration start with <? "^" tells it at the beginning of the concentration value
      "<", #If the concentration starts with <, put < in result_operator; otherwise put =.
      "="
    ),
    concentration = as.numeric( #Convert something into a number.
      sub("^<", "", concentration) #Find < at the beginning of each concentration and replace it with nothing. "<0.001" becomes "0.001" which is now a number. normal values like 0.1 stays the same because it doesn't contain < at the beginning.
    )
  )

#clean sheet 5 : pull out PQLs and uncertainty 

view(method_details)

#keep row 10 onwards to row 16 which is the analytes i care about checking PQLs and uncertainty (takes away above header and all the other useless info above)

method_clean <- method_details %>%
  slice(10:16) %>%
  select(   #choose which columns you want to keep.
    analyte = 5,
    uncertainty = 9,
    pql = 10,
    unit = 11)

view(method_clean) 

#Join Sheet 5 (methods, PQL, uncertainty) to Sheet 3 (main concentration values)

view(results_long)
view(method_clean)

results_long <- results_long %>%
  left_join(
    method_clean,
    by = c("component" = "analyte") #in sheet 5 and 3, both have the same column but different headers for nutrient name so this command tells it that theyre equal to each other
  )


#join together sheet 2 into the main dataframe called final

finalinitial <- results_long %>%
  left_join(
    sample_info,
    by = "customer_id"
  )

#reorder all the columns to the order you want
finalinitial <- finalinitial %>%
  select(
    customer_id,
    component,
    concentration,
    unit,
    uncertainty,
    pql,
    result_operator
  )

view(finalinitial)

# Create a clean sample description based on customer_id
finalinitial <- finalinitial %>%
  mutate(
    customer_id = as.character(customer_id),
    sample_desc = case_when(
      customer_id == "391054" ~ "QC Spike",
      customer_id == "391055" ~ "Transport Blank",
      customer_id == "391050" ~ "Jo Grab",
      customer_id == "391051" ~ "Cath Grab",
      customer_id == "391052" ~ "Ryan Grab",
      customer_id == "391053" ~ "0",
      customer_id == "391056" ~ "1",
      customer_id == "391057" ~ "3",
      customer_id == "391058" ~ "6",
      customer_id == "391059" ~ "12",
      customer_id == "391060" ~ "24",
      customer_id == "391061" ~ "48",
      customer_id == "391062" ~ "96",
      customer_id == "391063" ~ "168",
      TRUE ~ NA_character_
    )
  )
      

#reorder the columns to how i want it to look
finalinitial <- finalinitial %>%
  select(
    customer_id,
    sample_desc,
    component,
    concentration,
    unit,
    uncertainty,
    pql,
    result_operator
  )

view(finalinitial)


# QAQC --------------------------------------------------------------------
library(tidyverse)
library(ggplot2)

#start QAQC 

#take out analytes I want
finalinitial <- finalinitial %>%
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
  ) %>%
  mutate(
    concentration = as.numeric(concentration),
    pql = as.numeric(pql),
    uncertainty = as.numeric(uncertainty)
  )

#STEP 1: Check PQL.. 
#if sample conc > PQL dont need to do anything (the lab was able to detect and quantify with confidence)
# A sample concentration is divided by 2 if:
# 1. concentration < PQL OR
# 2. result_operator is "<"

finalinitial <- finalinitial %>%
  mutate(
    
    qa_qc_pql_check = case_when(
      
      sample_desc %in% c( #check all concentration except for QAQC samples
        "Jo Grab",
        "Cath Grab",
        "Ryan Grab",
        "QC Spike",
        "Transport Blank"
      ) ~ "QA/QC - excluded",
      
      result_operator == "<" ~ "< Operator - divided by 2",
      
      concentration < pql ~ "Below PQL - divided by 2",
      
      concentration >= pql ~ "Above PQL - lab can quantify with confidence",
      
      TRUE ~ "Check"
    ),
    
    final_concentration = case_when(
      
      sample_desc %in% c(
        "Jo Grab",
        "Cath Grab",
        "Ryan Grab",
        "QC Spike",
        "Transport Blank"
      ) ~ concentration,
      
      result_operator == "<" ~ concentration / 2,
      
      concentration < pql ~ concentration / 2,
      
      TRUE ~ concentration
    )
  )

view(finalinitial)


#STEP 2: checking blanks for contamination (field and transport blanks)
#For every Field/Transport Blank row, it asks: Is concentration ≤ 2 × PQL? YES → PASS.. NO  → FAIL
#field blanks check for lab contmination
#transport blank check for any contamination throughout transport

finalinitial <- finalinitial %>%
  mutate(
    pql = as.numeric(pql)
  )

finalinitial <- finalinitial %>%
  mutate(
    blank_qc = case_when(
      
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

finalinitial %>%
  filter(grepl("FAIL", blank_qc))

#initial range finding trial - passed transport blank!

#STEP 3: check field spike solution
#QC spike was never opened, it has a known amount of chemistry and must meet the known stated amount (plus minus the uncertainty)
#each component has its own uncertainty meaning : each nutrient gets its own acceptance range.

# Target values for field spike solutions
spike_targets <- tibble(
  component = c("NOX-N", "PO4-P", "NH4-N"),
  target_value = c(0.102, 0.100, 0.0949)
)


# Field spike QA/QC
finalinitial <- finalinitial %>%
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
finalinitial %>%
  filter(grepl("FAIL", qc_spike))


#STEP 4 : comparing total and dissolved concentrations for both nitrogen and phosphorus
# Make sure concentration and uncertainty are numeric


# TKP vs DKP --------------------------------------------------------------


total_dissolved_qc <- finalinitial %>%
  filter(
    component %in% c("TKP", "DKP"),
    !sample_desc %in% c( #exclude all the qa qc bottle samples
      "Jo Grab",
      "Cath Grab",
      "Ryan Grab",
      "QC Spike",
      "Transport Blank"
    )
  ) %>%
  
  mutate(
    concentration_times_uncertainty = concentration * (uncertainty / 100),
    
    lower_limit = concentration - concentration_times_uncertainty,
    
    upper_limit = concentration + concentration_times_uncertainty
  ) %>%
  
  select(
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


#list out all the failed DKP and TKP
TKP_DKP_failed <- total_dissolved_qc %>%
  filter(TKP_DKP_qc == "FAIL") %>%
  select(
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


# TKN vs DKN --------------------------------------------------------------

#STEP 4 : comparing total and dissolved concentrations for both nitrogen and phosphorus
# Make sure concentration and uncertainty are numeric

total_dissolved_qc <- finalinitial %>%
  filter(
    component %in% c("TKN", "DKN"),
    !sample_desc %in% c( #exclude all the qa qc bottle samples
      "Jo Grab",
      "Cath Grab",
      "Ryan Grab",
      "QC Spike",
      "Transport Blank"
    )
  ) %>%
  
  mutate(
    concentration_times_uncertainty = concentration * (uncertainty / 100),
    
    lower_limit = concentration - concentration_times_uncertainty,
    
    upper_limit = concentration + concentration_times_uncertainty
  ) %>%
  
  select(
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
    
    
    # TKN vs DKN
    TKN_DKN_qc = case_when(
      is.na(concentration_TKN) |
        is.na(concentration_DKN) ~ NA_character_,
      
      upper_limit_TKN >= lower_limit_DKN ~ "PASS",
      
      TRUE ~ "FAIL"
    )
  )


#list out all the failed DKP and TKP
TKN_DKN_failed <- total_dissolved_qc %>%
  filter(TKN_DKN_qc == "FAIL") %>%
  select(
    customer_id,
    sample_desc,
    concentration_TKN,
    uncertainty_TKN,
    lower_limit_TKN,
    upper_limit_TKN,
    concentration_DKN,
    uncertainty_DKN,
    lower_limit_DKN,
    upper_limit_DKN,
    TKN_DKN_qc
  )

View(TKN_DKN_failed)


#initial range finding trial - all passed!

view(finalinitial)



# plot nutrient curves ----------------------------------------------------

range_plot <- finalinitial %>%
  filter(
    component %in% c(
      "NOX-N",
      "PO4-P",
      "NH4-N",
      "TKN",
      "TKP",
      "DKN",
      "DKP"
    )
  ) %>%
  mutate(
    holding_time = as.numeric(sample_desc)
  )

range_plot <- finalinitial %>%
  filter(
    component %in% c(
      "NOX-N",
      "PO4-P",
      "NH4-N",
      "TKN",
      "TKP",
      "DKN",
      "DKP"
    ),
    !sample_desc %in% c(
      "Jo Grab",
      "Cath Grab",
      "Ryan Grab",
      "QC Spike",
      "Trip Blank"
    )
  ) %>%
  mutate(
    holding_time = case_when(
      sample_desc == "0" ~ 0,
      sample_desc == "1" ~ 1,
      sample_desc == "3" ~ 3,
      sample_desc == "6" ~ 6,
      sample_desc == "12" ~ 12,
      sample_desc == "24" ~ 24,
      sample_desc == "48" ~ 48,
      sample_desc == "96" ~ 96,
      sample_desc == "168" ~ 168,
      TRUE ~ NA_real_
    )
  )

baseline_20 <- range_plot %>%
  filter(holding_time == 0) %>%
  select(
    component,
    initial_concentration = final_concentration
  ) %>%
  mutate(
    lower_20 = initial_concentration * 0.80,
    upper_20 = initial_concentration * 1.20
  )

range_plot <- range_plot %>%
  left_join(
    baseline_20,
    by = "component"
  )

range_plot <- range_plot %>%
  mutate(
    holding_time_log = log1p(holding_time), component = factor(
      component,
      levels = c(
        "NOX-N",
        "NH4-N",
        "PO4-P",
        "TKN",
        "DKN",
        "TKP",
        "DKP")
    )
  )

#plot the graph!

ggplot(
  range_plot,
  aes(
    x = holding_time_log,
    y = final_concentration
  )
) +
  
  # RED: below ±20%
  geom_ribbon(
    aes(
      ymin = -Inf,
      ymax = lower_20
    ),
    fill = "red",
    alpha = 0.15
  ) +
  
  # GREEN: within ±20%
  geom_ribbon(
    aes(
      ymin = lower_20,
      ymax = upper_20
    ),
    fill = "green",
    alpha = 0.15
  ) +
  
  # RED: above ±20%
  geom_ribbon(
    aes(
      ymin = upper_20,
      ymax = Inf
    ),
    fill = "red",
    alpha = 0.15
  ) +
  
  # Lower ±20% boundary
  geom_line(
    aes(y = lower_20),
    linetype = "dashed"
  ) +
  
  # Upper ±20% boundary
  geom_line(
    aes(y = upper_20),
    linetype = "dashed"
  ) +
  
  # Laboratory uncertainty
  geom_errorbar(
    aes(
      ymin = final_concentration -
        final_concentration * uncertainty / 100,
      ymax = final_concentration +
        final_concentration * uncertainty / 100
    ),
    width = 0.08
  ) +
  
  # Individual measurements
  geom_point(
    size = 2
  ) +
  
  # Connect measurements over holding time
  geom_line() +
  
  # One panel per analyte
  facet_wrap2(
    ~ component,
    scales = "free_y",
    ncol = 3,
    axes = "all"
  ) +
  
  scale_x_continuous(
    breaks = log1p(c(
      0, 1, 3, 6, 12, 24, 48, 96, 168
    )),
    labels = c(
      0, 1, 3, 6, 12, 24, 48, 96, 168
    )
  ) +
  
  labs(
    x = "Holding Time (hours)",
    y = "Concentration (mg/L)",
    title = "Nutrient Concentrations Across Holding Time",
    subtitle = "Initial range-finding trial with laboratory measurement uncertainty and ±20% change from T=0 concentration"
  ) +
  
  theme_minimal() + theme(
    panel.grid = element_blank()
  )




