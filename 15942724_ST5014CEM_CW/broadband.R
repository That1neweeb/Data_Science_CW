library(tidyverse)

broadband <- read_csv("~/Documents/Broadbandspeed/201805_fixed_pc_performance_r03.csv")

glimpse(broadband)

#use the postcode lookup dataset to add town column later
broadband_clean <- broadband %>%
  select(
    postcode,
    avg_download = `Average download speed (Mbit/s)`,
    max_download = `Maximum download speed (Mbit/s)`,
    avg_upload = `Average upload speed (Mbit/s)`,
    max_upload = `Maximum upload speed (Mbit/s)`
  ) %>% 
  #make postcode standard format
  mutate(postcode = gsub(" ", "", postcode)) %>%
  # Remove missing values
  filter(!is.na(avg_download), !is.na(max_download))

#data set in 3nd form
write_csv(broadband_clean,"~/Projects/Data science/cleaned_datasets/broadband_cleaned.csv")
