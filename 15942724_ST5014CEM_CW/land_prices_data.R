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

#--- scoring
filtered_transactions <- transactions %>%
  filter(town_city %in% toupper(main_towns))

land_summary <- filtered_transactions %>%
  group_by(town_city) %>%
  summarise(
    avg_price = mean(price, na.rm = TRUE),
    transaction_count = n(),
    median_price = median(price, na.rm = TRUE),
    .groups = "drop"
  )

view(land_summary)

land_summary <- land_summary %>%
  mutate(
    affordability_score = round(
      10 * (max(avg_price) - avg_price) /
        (max(avg_price) - min(avg_price)),
      2
    )
  )

write_csv(land_summary,"~/Documents/land_clean.csv")
