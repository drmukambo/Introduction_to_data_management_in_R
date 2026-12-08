rm(list = ls()) #Clear R's environment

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


#Create the main folders
if (!dir.exists("data")) dir.create("data")
if (!dir.exists("scripts")) dir.create("scripts")
if (!dir.exists("outputs")) dir.create("outputs")

#load the census data set
census_data <- read_csv("Data/01_census_data.csv")
getwd()

#explore the structure of the data in Base R
census_data
dim(census_data)
head(census_data)
str(census_data)
class(census_data)
names(census_data)

#explore the structure of the data in tidyverse
glimpse(census_data)
slice_head(census_data, n =10)
slice_tail(census_data, n =10)


slice_min(census_data, census_data$Census_Age)

#Using the pipe operator in dplyr to rename variables in the census data
# census_data <- census_data |> rename(age = Census_Age, 
#                                     sex = Census_Sex, 
#                                     community = PIN_Community_code, 
#                                     block = Census_block_number,
#                                     zone =
#                                       Census_zone_number,
#                                     date= Census_date, 
#                                     consent = Census_Consent,
#                                     assent = Census_Assent
#                                     )


#Use janitor package instead

census_data <- census_data |> clean_names()

census_data

#using the mutate + case_when function

census_data <- census_data |> mutate(
  census_age_group = case_when(census_age <15 ~ "<15",
                               census_age >= 15 & census_age <= 17 ~ "15-17", 
                               census_age >= 18 & census_age <= 24 ~ "18-24",
                               census_age >= 25 & census_age <= 29 ~ "25-29",
                               census_age >= 30 & census_age <= 39 ~ "30-39",
                               census_age >= 40 & census_age <= 49 ~ "40-49",
                               census_age >= 50 & census_age <= 59 ~ "50-59",
                               census_age >= 60 ~ "60+"
                               )) |>
                                relocate(census_age_group, .before = census_age)

census_data
                                     
    
#Select
census_data_pin_age_sex <- census_data |> select(pin,
                      census_age,
                      census_age_group,
                      census_sex
                      )
census_data_pin_age_sex

#there are different ways to write this code
census_data |> select(-pin_community_code, -pin)

census_data |> select(-c(pin_community_code, pin))

census_data |> select(c(-pin_community_code, -pin))


#Summarise
census_data |> summarise(mean_age = mean(census_age),
                         min_age = min(census_age),
                         max_age = max(census_age))

census_data |> select(census_age) |> summary()

#group_by + summarise

census_data  |> 
  group_by(census_sex, pin_community_code) |> 
  summarise(mean_age = mean(census_age),
            min_age = min(census_age),
            max_age = max(census_age)
            )
#count
census_data |> 
  count(census_consent)


census_data |> 
  count(census_sex)

census_data |> 
  count(census_assent)

#filter
#count the number of males and females among those who are 15+ years

census_data |> 
  filter(census_age >=15) |> 
  count(census_sex, census_zone_number)



census_data |> 
  clean_names() |> 
  filter(census_consent == 1) |> 
  select(pin, census_age, census_sex, census_invited) |> 
  mutate(adult = census_age >= 18) |> 
  group_by(census_sex) |> 
  summarise(
    n = n(),
    mean_age = mean(census_age, na.rm = TRUE)
  )












