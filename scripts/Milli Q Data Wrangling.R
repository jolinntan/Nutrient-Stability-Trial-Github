# ==========================================
# 01_DATA CLEANING (Milli Q)
# Nutrient Stability Trial
# 
# Purpose:
# Import and clean raw nutrient datasets and create into desired dataframe.
#
# ==========================================


rm(list = ls())
library(tidyverse)
library(ggplot2)
library(readxl)
library(openxlsx)

# Read in your data, change out the sites!
file <- "raw data/26-0420-F-V1.xlsx"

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


#excel file for milli q is different so different code

# Pull customer ID and comments from Sheet 2
sample_info <- tibble(
  customer_id = sample_details[[3]],
  comment = sample_details[[11]]
) %>%
  slice(11:n()) %>% #data starts on row 11
  filter(!is.na(customer_id))

# Check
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

#select columns i want
results_clean <- results_data %>%
  select(
    customer_id = 7, #Customer ID = column 7
    12:24 #Nutrient results start on column 12 till column 24
  )

#R currently sees those columns as something like: X1 X2 X3, now give the nutrient columns their proper names.
view(results_clean)

#changing from X16 | X17 | X18 | X19, to customer_id | NOX-N | PO4-P | NH4-N | TKN | TKP | DKN | ...

names(results_clean) <- c(
  "customer_id",
  as.character(unlist(analytes[12:24]))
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

finalmilliq <- results_long %>%
  left_join(
    sample_info,
    by = "customer_id"
  )

#add "site", and ensure all of these data points are associated with that site

finalmilliq <- finalmilliq %>%
  mutate(
    site = "milli q spiked"
  )

finalmilliq %>%
  select(customer_id, comment) %>%
  distinct() %>%
  view()

#now its time to work on the comments and add a column so holding times and triplicates are reported as.... T=Xhrs, Triplicate No.

#this one will be site specific because the comments are inconsistent across the sheets!

# Create a clean sample description based on the original comment 
finalmilliq <- finalmilliq %>%
  mutate(
    sample_desc = case_when(
      
      grepl("0HR", comment, ignore.case = TRUE) ~ 
        paste0("T=0,", as.numeric(str_extract(comment, "(?<=#)\\d+"))),
      
      grepl("^1HR", comment, ignore.case = TRUE) ~ 
        paste0("T=1,", as.numeric(str_extract(comment, "(?<=#)\\d+"))),
      
      grepl("^2 ?HR", comment, ignore.case = TRUE) ~ 
        paste0( "T=2,", as.numeric(str_extract(comment, "(?<=#)\\d+"))),
      
      grepl("^3 ?HR", comment, ignore.case = TRUE) ~ 
        paste0("T=3,", as.numeric(str_extract(comment, "(?<=#)\\d+"))),
      
      grepl("^6 ?HR", comment, ignore.case = TRUE) ~ 
        paste0("T=6,", as.numeric(str_extract(comment, "(?<=#)\\d+"))),
      
      grepl("^9 ?HR", comment, ignore.case = TRUE) ~ 
        paste0("T=9,", as.numeric(str_extract(comment, "(?<=#)\\d+"))),
      
      grepl("^12 ?HR", comment, ignore.case = TRUE) ~ 
        paste0("T=12,", as.numeric(str_extract(comment, "(?<=#)\\d+"))),
    
      grepl("^24 ?HR", comment, ignore.case = TRUE) ~ 
        paste0("T=24,", as.numeric(str_extract(comment, "(?<=#)\\d+"))),
      
      grepl("^48 ?HR", comment, ignore.case = TRUE) ~ 
        paste0("T=48,", as.numeric(str_extract(comment, "(?<=#)\\d+"))),
      
      grepl("^96 ?HR", comment, ignore.case = TRUE) ~
        paste0("T=96,", as.numeric(str_extract(comment, "(?<=#)\\d+"))),
      
      grepl("^168 ?HR", comment, ignore.case = TRUE) ~ 
        paste0("T=168,", as.numeric(str_extract(comment, "(?<=#)\\d+"))),
      
      grepl("^2 WEEKS", comment, ignore.case = TRUE) ~
        paste0("T=336,", as.numeric(str_extract(comment, "(?<=#)\\d+"))),
      
      grepl("^1 MONTH", comment, ignore.case = TRUE) ~ 
        paste0("T=672,", as.numeric(str_extract(comment, "(?<=#)\\d+"))),
      
      # Anything not recognised
      TRUE ~ NA_character_
    )
  )

#re-order everything into chronological order 
finalmilliq <- finalmilliq %>%
  arrange( #keeps all the nutrient rows belonging to the sample sample desc tgt
    is.na(sample_desc), #identifies your samples where sample_desc is missing (NA)
    as.numeric(str_extract(sample_desc, "(?<=T=)\\d+")),
    as.numeric(str_extract(sample_desc, "(?<=,)\\d+")) #both of these extract out the numbers as currently T=X,X is seen as a text string, so this command pulls out the numbers so we can sort them out numerically
  )

#reorder the columns to how i want it to look
finalmilliq <- finalmilliq %>%
  select(
    site,
    customer_id,
    comment,
    sample_desc,
    component,
    concentration,
    unit,
    uncertainty,
    pql,
    result_operator
  )

view(finalmilliq)

saveRDS(finalmilliq, "finalmilliq.rds")


