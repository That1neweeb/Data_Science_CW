library(tidyverse)
library(dplyr)
files <- list.files(
  "~/Documents/CrimeRate",
  pattern = "\\.csv$",
  recursive = TRUE,
  full.names = TRUE
)

crime_records <- files %>% 
  map_dfr(read_csv)

crime_clean <- crime_records %>%
  # Rename columns to remove spaces
  rename(
    crime_id = `Crime ID`,
    month = Month,
    reported_by = `Reported by`,
    falls_within = `Falls within`,
    longitude = Longitude,
    latitude = Latitude,
    location = Location,
    lsoa_code = `LSOA code`,
    crime_type = `Crime type`,
    last_outcome = `Last outcome category`
  ) %>%
  
  select(-Context) %>%
  # Remove rows with missing LSOA code
  filter(!is.na(lsoa_code)) %>%
  
  mutate(
    year = as.integer(substr(month, 1, 4)),
    month_num = as.integer(substr(month, 6, 7))
  )


#in 3nf form
write_csv(crime_clean,"~/Projects/Data science/cleaned_datasets/crime_cleaned.csv")

#--- to map town
postcode_lookup <- read_csv("~/Projects/Data science/cleaned_datasets/postcode_lookup.csv")
#join on lsoa to map town names
cleaned_crimeRec <- crime_clean %>% 
  inner_join(
    postcode_lookup %>% distinct(lsoa_code, town_name),
    by = "lsoa_code"
  ) 


#-------scoring
library(scales)

crime_score <- cleaned_crimeRec %>% 
  group_by(town_name) %>% 
  summarise(crime_count = n(),
            .groups = "drop"
            ) %>% 
  mutate(
    crime_score = 10 - rescale(crime_count, to = c(0,9))
    )
view(crime_score)  
  

