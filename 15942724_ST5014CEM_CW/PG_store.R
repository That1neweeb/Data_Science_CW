library(tidyverse)
library(DBI)
library(RPostgres)

#connect to postgresql
con <- dbConnect(
  RPostgres::Postgres(),
  dbname = "Datascience",
  host = "localhost",
  port = 5432,
  user = "postgres",
  password = "admin123"
)

#load the cleaned datasets
broadband_clean <- read_csv("~/DataScience/15942724_ST5014CEM_CW/cleaned_datasets/broadband_cleaned.csv")
crime_clean <- read_csv("~/DataScience/15942724_ST5014CEM_CW/cleaned_datasets/crime_cleaned.csv")
house_clean <- read_csv("~/DataScience/15942724_ST5014CEM_CW/cleaned_datasets/house_clean.csv")
population_clean <- read_csv("~/DataScience/15942724_ST5014CEM_CW/cleaned_datasets/population_clean.csv")
school_clean <- read_csv("~/DataScience/15942724_ST5014CEM_CW/cleaned_datasets/school_clean.csv")
postcode_lookup <- read_csv("~/DataScience/15942724_ST5014CEM_CW/cleaned_datasets/postcode_lookup.csv")

#load into a list 
datasets <- list(
  broadband_clean = broadband_clean,
  crime_clean = crime_clean,
  house_clean = house_clean,
  population_clean = population_clean,
  school_clean = school_clean,
  postcode_lookup = postcode_lookup
)

# store all the datasets into the postgres db 
purrr::iwalk(
  datasets,
  ~ dbWriteTable(
    con,
    name = .y,
    value = .x,
    overwrite = TRUE
  )
)
