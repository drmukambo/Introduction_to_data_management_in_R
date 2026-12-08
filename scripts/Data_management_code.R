# Clear any R objects
rm(list = ls())


#-----------------------------------------------------------------------------#
# 1] LOAD THE REQUIRED PACKAGES FOR THIS SESSION
#-----------------------------------------------------------------------------#

# Ensure the pacman package is installed
if (!require("pacman"))
  install.packages("pacman")

# Install and load packages used during the training
pacman::p_load(
  here,
  # helps manage file paths relative to the R project
  tidyverse,
  # data manipulation, tidying, visualisation and reading .csv files
  janitor,
  # cleaning variable names and simple tabulations
  readxl,
  # importing Excel .xls and .xlsx files
  haven,
  # importing Stata .dta files
  lubridate,
  # working with dates and times
  sf,
  # modern spatial data objects
  sp,
  # older S4 spatial data objects
  S7,
  # newer R object-oriented system
  shiny,
  # building interactive dashboards
  here,
  tidyverse,
  janitor,
  readxl,
  haven,
  purrr,
  lubridate,
  writexl,
  # export data to Excel
  flextable,
  # create formatted tables
  officer     # export formatted tables to Word
)


if (!require("pacman"))
  ! install.packages("pacman")

#-----------------------------------------------------------------------------#
# 2] CREATE THE WORKING FOLDERS
#-----------------------------------------------------------------------------#

if (!dir.exists("Data"))
  ! dir.create("Data")
if (!dir.exists("scripts"))
  ! dir.create("scripts")
if (!dir.exists("outputs"))
  ! dir.create("outputs")

#-----------------------------------------------------------------------------#
# 3] IMPORT DATASTS
#-----------------------------------------------------------------------------#

census_raw <- read_csv("Data/01_census_data.csv") |> clean_names()
mfs_raw <- read_csv("Data/02_mfs_data.csv") |> clean_names()
sput_elig_raw <- read_csv("Data/03_sputum_eligible_data.csv") |> clean_names()
sput_results_raw <- read_csv("Data/04_sputum_results_long.csv") |> clean_names()

#-----------------------------------------------------------------------------#
# 4] CREATE ONE COMBINED DATASET
#-----------------------------------------------------------------------------#


cmbnd_data

census_mfs <- census_data |>
  left_join(mfs_data, by = "pin")

census_combined <- census_raw |>
  left_join(mfs_raw, by = "pin") |>
  left_join(sput_elig_raw, by = "pin") |>
  left_join(sput_results_raw, by = "pin")
#-----------------------------------------------------------------------------#
# 5] STANDARDISE VARIABLES
#-----------------------------------------------------------------------------#

dmy(census_combined$census_date, 
    census_combined$reception_in_date,
    census_combined$cxr_field_date,
    census_combined$reception_out_date_day1)


#-----------------------------------------------------------------------------#
# 6] DEFINE DERIVE MONITORING INDICATORS
#-----------------------------------------------------------------------------#

if (!require("pacman"))



#-----------------------------------------------------------------------------#
# 7] CALCULATE PROCESS AND EPI INDICATORS
#-----------------------------------------------------------------------------#





#-----------------------------------------------------------------------------#
# 8] IDENTIFY RECORDS BREAKING THE EXPECTED PROCESS
#-----------------------------------------------------------------------------#




#-----------------------------------------------------------------------------#
# 9] EXPORT RECORDS TO RESOLVE
#-----------------------------------------------------------------------------#





#-----------------------------------------------------------------------------#
# 10] PRODUCE SUMMARY INDICATORS
#-----------------------------------------------------------------------------#
