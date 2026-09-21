library(tidyverse)
library(ggplot2)
library(readxl)
library(openxlsx)

# change file name to read other sites
file <- "26-0410-F-V1 (Coochin).xlsx"

# select the columns and rows containing infomration needed when load the spreadsheet
# you won't need to add another step to subset the loaded dataframe

# load Sample Details tab
sample_details <- read.xlsx(
  file, 
  sheet = 2, 
  colNames = TRUE, 
  cols = c(1:18), # R will skip merged cells and only keep columns contain values unless you add fillMergedCells = TRUE.  
  rows = c(13:57)
)

# load Results CA tab
results_ca <- read.xlsx(
  file,
  sheet = 3,
  colNames = TRUE,
  cols = c(1:29),
  rows = c(15, 18:60) # have anayltes as column names, but will lose the column names for the first three columns as they are store in row 14
)

# add this code to rename the first three columns
results_ca <- results_ca %>% 
  rename(sample.no = X1, customer.id = X2, project.id = X3)

# load Method Details tab
method_details <- read.xlsx(
  file,
  sheet = 5,
  colNames = TRUE,
  cols = c(1:23),
  rows = c(13:27)
)

# convert "-" to NA
results_ca2 <- results_ca %>%
  mutate(
    across(
      4:ncol(results_test),
      ~ na_if(as.character(.), "-")
    )
  )

results_ca3 <- results_ca2 %>% 
  pivot_longer(
    cols = 4:ncol(results_test),
    names_to = "analyte",
    values_to = "concentration"
  ) %>% 
  filter(!is.na(concentration)) %>%I
  mutate(
    operator = ifelse(str_detect(concentration, "<"), "<", NA),
    concentration = round(as.numeric(str_remove(concentration, "<")), 3)
  )

results_ca4 <- results_ca3 %>% 
  left_join(sample_details, by = c("customer.id" = "Customer.ID")) %>% 
  mutate(unit = "mg/L") %>% # add unit to all analyte
  # for some reason, TN, TND, TNS, OND, TPS, OPD don't have unit in the final dataframe for all sites
  relocate(unit, .after = concentration) %>% # rearrange columns
  relocate(operator, .before = concentration) 

# I assume you would have your own spreadsheet recording whether a sample is grab
# field blank, transport blank or QC spike as well as information on holding time
# if you do, then you can join the dataframe with processed dataframe above 
# so you don't need to use code to add sample_desc

# instead of save the final dataframe as .rds, I would save as .csv
# .csv is more portable if people want to work with other application or programming
write.csv(final_df, "final_sitename.csv")
