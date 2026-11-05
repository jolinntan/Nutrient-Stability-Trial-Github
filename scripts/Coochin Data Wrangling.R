# ==========================================
# 01_DATA CLEANING (Coochin Creek)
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
file <- "raw data/26-0410-F-V1 (Coochin).xlsx"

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

finalcoochin <- results_long %>%
  left_join(
    sample_info,
    by = "customer_id"
  )

#add "site", and ensure all of these data points are associated with that site

finalcoochin <- finalcoochin %>%
  mutate(
    site = "coochin"
  )


#now its time to work on the comments and add a column so holding times and triplicates are reported as.... T=Xhrs, Triplicate No.

#this one will be site specific because the comments are inconsistent across the sheets!

# Create a clean sample description based on the original comment 

#coochin will be completely based on customer ID to ID each sample as comments dont have any information
finalcoochin <- finalcoochin %>%
  mutate(
    sample_desc = case_when(
      
      # QA/QC samples
      customer_id == 391067 ~ "Grab",
      customer_id == 392503 ~ "Field Blank",
      customer_id == 392504 ~ "Transport Blank",
      customer_id == 392505 ~ "QC Spike",
      
      # 0 hours
      customer_id == 391093 ~ "T=0,1",
      customer_id == 391097 ~ "T=0,2",
      customer_id == 391098 ~ "T=0,3",
      
      # 1 hour
      customer_id == 392509 ~ "T=1,3",
      customer_id == 392517 ~ "T=1,1",
      customer_id == 392518 ~ "T=1,2",
      
      # 2 hours
      customer_id == 391096 ~ "T=2,3",
      customer_id == 392514 ~ "T=2,1",
      customer_id == 392521 ~ "T=2,2",
      
      # 3 hours
      customer_id == 392545 ~ "T=3,1",
      customer_id == 392546 ~ "T=3,2",
      customer_id == 392547 ~ "T=3,3",
      
      # 6 hours
      customer_id == 392657 ~ "T=6,3",
      customer_id == 392658 ~ "T=6,1",
      customer_id == 392659 ~ "T=6,2",
      
      # 9 hours
      customer_id == 392675 ~ "T=9,3",
      customer_id == 392676 ~ "T=9,2",
      customer_id == 392677 ~ "T=9,1",
      
      # 12 hours
      customer_id == 392693 ~ "T=12,2",
      customer_id == 392694 ~ "T=12,3",
      customer_id == 392695 ~ "T=12,1",
      
      # 24 hours
      customer_id == 392561 ~ "T=24,1",
      customer_id == 392562 ~ "T=24,2",
      customer_id == 392563 ~ "T=24,3",
      
      # 48 hours
      customer_id == 392591 ~ "T=48,1",
      customer_id == 392592 ~ "T=48,2",
      customer_id == 392593 ~ "T=48,3",
      
      # 96 hours
      customer_id == 392712 ~ "T=96,1",
      customer_id == 392713 ~ "T=96,2",
      customer_id == 392714 ~ "T=96,3",
      
      # 168 hours (listed as 186 in source)
      customer_id == 392721 ~ "T=168,3",
      customer_id == 392722 ~ "T=168,1",
      customer_id == 392723 ~ "T=168,2",
      
      # 336 hours = 2 weeks
      customer_id == 392739 ~ "T=336,2",
      customer_id == 392740 ~ "T=336,1",
      customer_id == 392741 ~ "T=336,3",
      
      # 672 hours = 1 month
      customer_id == 392608 ~ "T=672,3",
      customer_id == 392609 ~ "T=672,2",
      customer_id == 392610 ~ "T=672,1",
      
      TRUE ~ NA_character_
    )
  )


#re-order everything into chronological order 
finalcoochin <- finalcoochin %>%
  arrange( #keeps all the nutrient rows belonging to the sample sample desc tgt
    is.na(sample_desc), #identifies your samples where sample_desc is missing (NA)
    as.numeric(str_extract(sample_desc, "(?<=T=)\\d+")),
    as.numeric(str_extract(sample_desc, "(?<=,)\\d+")) #both of these extract out the numbers as currently T=X,X is seen as a text string, so this command pulls out the numbers so we can sort them out numerically
  )

#reorder the columns to how i want it to look
finalcoochin <- finalcoochin %>%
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

view(finalcoochin)

saveRDS(finalcoochin, "finalcoochin.rds")


