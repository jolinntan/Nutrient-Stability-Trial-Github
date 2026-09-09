rm(list = ls()) # run this if you need to clear your environment

# libraries ---------------------
library(tidyverse)
library(ggplot2)
library(readxl)
install.packages("openxlsx")
library(openxlsx)

# set working directory-----------
# Ensure your R session is pointing to wherever your lab reports are saved
# Go to Session > Set Working Directory > Choose Directory
# It should look somehting like this:
setwd("C:/Users/uqcneela/OneDrive - The University of Queensland/General - Sci SEES Res Reef Catchment Science Partnership/Project 3/Catherine Neelamraju/SSD development/Picloram")

# Read in your data
df <- read.xlsx("26-0419-F-V1.xlsx", sheet = 3) # sheet number refers to the tabs --> alter the number as needed
 
 # > data cleaning -----------
view(df) # have a look at the data --> there is likely to be a lot of blank space that will need to be removed
str(df) # check formats

# Some code to adapt as needed (check your df and alter each line to suit)
   names(df) <- df[4,] # copy row to header (check which row is most appropriate first)
   df <- df[-c(1:4),] # remove unnecessary rows
   rownames(df) <- NULL #renumber row names
   df <- df[-c(30:40)] # remove unnecessary columns
   cleaned_col_names <- make.names(names(df)) # Define cleaned column names
   names(df) <- cleaned_col_names # Assign back to df
   colnames(df) # check new headers
   names(df)[which(colnames(df) == "Incorrect name")] <- "Correct.name" # fix remaining column headers if needed

 # the next step here would be to check and treat LORs (they will be text strings), and look for other text values (e.g. NR, TR, etc)
 # this is best done with some instruction as there will be rules around each scenario   
# when you get to this point lets catch up to talk it through
   
   
   
 