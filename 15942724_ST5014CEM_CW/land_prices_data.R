library(tidyverse)
library(janitor)
library(dplyr)

col_names = c(
  "transaction_id",
  "price",
  "date",
  "postcode",
  "property_type",
  "old_new",
  "duration",
  "paon",
  "saon",
  "street",
  "locality",
  "town",
  "district",
  "county",
  "ppd_type",
  "record_status"
)

# Combine all yearly csv 2021 to 2025
files = list.files(
  path = "~/Documents/HousePrices/",
  pattern = "pp-20(21|22|23|24|25)\\.csv",
  full.names = TRUE
)

transactions <- files %>%
  map_dfr(~ read_csv(.x, col_names = col_names, show_col_types = FALSE))

# Filter to Norfolk and Suffolk only
transactions_filtered <- transactions %>%
  filter(county %in% c("NORFOLK", "SUFFOLK"))

#CLEANING THE DATA
house_clean <-  transactions_filtered %>%
  # Remove rows with missing postcode or price and duplicate
  filter(!is.na(postcode), !is.na(price)) %>%
  distinct(transaction_id, .keep_all = TRUE) %>%
  # Extract year from date
  mutate(
    year = year(date),
    month = month(date)
  ) %>%
  # Remove outliers (prices below 1000 or above 10 million)
  filter(price >= 1000, price <= 10000000) %>%
  mutate(postcode = gsub(" ", "", postcode)) 
  
house_clean <- house_clean %>% 
  select(
    transaction_id,
    postcode,
    price,
    year,
    month
  )

#in 3nf form
write_csv(house_clean,"~/Projects/Data science/cleaned_datasets/house_clean.csv")
