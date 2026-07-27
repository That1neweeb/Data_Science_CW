#-----reccomendation system using crime, school ,broadband speed, house prices
library(tidyverse)
library(dplyr)

#postcode to town lookup 
postcode_lookup <- read_csv("~/Projects/Data science/cleaned_datasets/postcode_lookup.csv")


#---normalizing and giving school score for each town 
school_clean <- read_csv("~/Projects/Data science/cleaned_datasets/school_clean.csv")

#---apply town column through postcode lookup
school_town <- school_clean %>% 
  inner_join(postcode_lookup %>% select(postcode,town_name) , by = "postcode")

names(school_town)

# aggregate to town level — pupil-weighted avg Att8 across ALL years/schools
town_school_score <- school_town %>%
  filter(!is.na(att8_score), !is.na(total_pupils)) %>%
  group_by(town_name) %>%
  summarise(
    avg_att8     = weighted.mean(att8_score, w = total_pupils),
    n_schools    = n_distinct(urn),          # filter duplicated if any schools 
    n_records    = n(),                       # school-year rows going into the average
    total_pupils = sum(total_pupils),
    .groups = "drop"
  ) %>% 
  # normalize to 0-1 (higher att8 = better, no flipping needed)
  mutate(school_score = 10 * (avg_att8 - min(avg_att8)) / (max(avg_att8) - min(avg_att8)))


#---repeat process for house prices

house_clean <- read_csv("~/Projects/Data science/cleaned_datasets/house_clean.csv")

#ssame as above add town name through lookup
house_price_town <- house_clean %>% 
  inner_join(postcode_lookup %>% select(postcode, town_name), by = "postcode")

names(house_price_town)

# aggregate to town level and median price across all transactions to avoid outliers
town_price_score <- house_price_town %>%
  group_by(town_name) %>%
  summarise(
    median_price = median(price),
    n_transactions = n(),
    .groups = "drop"
  ) %>% 
  # normalize to 0-10, then flip since lower price = affordable = better
  mutate(
    price_norm  = 10 * (median_price - min(median_price)) / (max(median_price) - min(median_price)),
    price_score = 10 - price_norm
  )

#-----crime rate
crime_cleaned <- read_csv("~/Projects/Data science/cleaned_datasets/crime_cleaned.csv")
population_lsoa <- read_csv("~/Projects/Data science/cleaned_datasets/population_clean.csv")

# --- build clean lsoa_code -> town_name bridge FIRST (dedup, handle the 2 ambiguous LSOAs) ---
lsoa_town_map <- postcode_lookup %>%
  count(lsoa_code, town_name, sort = TRUE) %>%
  group_by(lsoa_code) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(lsoa_code, town_name)

# --- attach town_name to each crime using the SAME bridge, then aggregate to town level ---
town_crime <- crime_cleaned %>%
  inner_join(lsoa_town_map, by = "lsoa_code") %>%
  group_by(town_name) %>%
  summarise(crime_count = n(), .groups = "drop")

# --- bring population up from lsoa to town level, using the SAME bridge ---
population_town <- population_lsoa %>%
  inner_join(lsoa_town_map, by = "lsoa_code") %>%
  group_by(town_name) %>%
  summarise(population = sum(population), .groups = "drop")

# --- join crime counts + population, compute rate per 1,000 ---
town_crime <- town_crime %>%
  inner_join(population_town, by = "town_name") %>%
  mutate(crime_rate = 1000 * crime_count / population)

# normalize to 0-10, flip since lower crime rate = better
town_crime_score <- town_crime %>%
  mutate(
    crime_norm  = 10 * (crime_rate - min(crime_rate)) / (max(crime_rate) - min(crime_rate)),
    crime_score = 10 - crime_norm
  )


#-------------broadband speed
broadband_cleaned <- read_csv("~/Projects/Data science/cleaned_datasets/broadband_cleaned.csv")

broadband_town <- broadband_cleaned %>% 
  inner_join(postcode_lookup %>% select(postcode, town_name), by = "postcode")

# aggregate to town level — mean download & upload across postcodes
town_broadband_score <- broadband_town %>%
  filter(!is.na(avg_download), !is.na(avg_upload)) %>%
  group_by(town_name) %>%
  summarise(
    avg_dl      = mean(avg_download),
    avg_ul      = mean(avg_upload),
    n_postcodes = n(),
    .groups = "drop"
  ) %>% 
  # normalize download and upload seperately to 0-10 first
  mutate(
    dl_score = 10 * (avg_dl - min(avg_dl)) / (max(avg_dl) - min(avg_dl)),
    ul_score = 10 * (avg_ul - min(avg_ul)) / (max(avg_ul) - min(avg_ul))
  ) %>% 
  # combine into one broadband_score — weighted equally 
  mutate(broadband_score = 0.5 * dl_score + 0.5 * ul_score)


# final town score 
town_scores <- town_school_score %>%
  inner_join(town_broadband_score, by = "town_name") %>%
  inner_join(town_crime_score, by = "town_name") %>%
  inner_join(town_price_score, by = "town_name") %>%
  mutate(
    final_score = (school_score + broadband_score + crime_score + price_score) / 4
  ) %>%
  arrange(desc(final_score))

top3 <- town_scores %>% slice_head(n = 3)
top3

write_csv(town_scores,"~/Projects/Data science/EDA/summary/town_scores.csv")
