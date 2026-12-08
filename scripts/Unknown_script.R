

# Importing datasets to be used in this session
# Using Base R
#[1] .csv file, and name it census data

census_data <- read.csv(file  = "Data/01_census_data.csv",
                        header = T,
                        sep = ",")



library(readr)
census_data <- read_csv("Data/01_census_data.csv")

#load the required packages for this session
library(readr)    #reads in csv files (.csv)
library(readxl)   #reads in excel files (.xlsx)
library(haven)    #reads in Stata files (.dta)


#Import each of the respective datasets (in csv, xlsx, and dta)

#load data using read_csv from readr package
census_data <- read_csv("Data/01_census_data.csv")

#load data using read_csv from readxl package
census_data <- read_excel("Data/01_census_data.xlsx")

#load data using read_csv from haven package
census_data <- read_dta("Data/01_census_data.dta")


# =============================================================================
# INSTALL AND LOAD PACKAGES FOR THE R TRAINING
# =============================================================================
# We will use p_load() from the pacman package.
# p_load() installs a package if it is not already installed,
# and loads it if it is already available.

# Ensure the pacman package is installed
if (!require("pacman")) install.packages("pacman")

# Install and load packages used during the training
pacman::p_load(
  here,       # helps manage file paths relative to the R project
  tidyverse,  # data manipulation, tidying, visualisation and reading .csv files
  janitor,    # cleaning variable names and simple tabulations
  readxl,     # importing Excel .xls and .xlsx files
  haven,      # importing Stata .dta files
  lubridate,  # working with dates and times
  sf,         # modern spatial data objects
  sp,         # older S4 spatial data objects
  S7,         # newer R object-oriented system
  shiny,       # building interactive dashboards
  here,
  tidyverse,
  janitor,
  readxl,
  haven,
  lubridate,
  writexl,    # export data to Excel
  flextable,  # create formatted tables
  officer     # export formatted tables to Word
)

|> #Short cut is shift + control + m