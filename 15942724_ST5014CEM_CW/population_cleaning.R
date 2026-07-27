library(tidyverse)
library(stringr)

# --- 1. load and clean population (sector grain) ---
population_clean <- read_csv("~/Documents/Population2011_1656567141570.csv") %>%
  rename(postcode = Postcode, population = Population) %>%
  mutate(
     postcode   = str_trim(postcode),
     population = as.numeric(str_remove_all(population, ","))
   ) %>%
   filter(!is.na(population))
  

# --- 2. load postcode lookup and derive sector_key ---
postcode_lookup <- read_csv("~/Projects/Data science/cleaned_datasets/postcode_lookup.csv")

postcode_lookup <- postcode_lookup%>%
  mutate(
    outward      = str_sub(postcode, 1, nchar(postcode) - 3),
    sector_digit = str_sub(postcode, nchar(postcode) - 2, nchar(postcode) - 2),
    sector_key   = paste0(str_pad(outward, width = 4, side = "right"), " ", sector_digit)
  )

# --- 3. bridge: sector_key -> most common lsoa_code ---
sector_lsoa_map <- postcode_lookup %>%
  count(sector_key, lsoa_code, sort = TRUE) %>%
  group_by(sector_key) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(sector_key, lsoa_code)

# --- 4. join population to lsoa via the bridge ---
population_clean <- population_clean %>%
  rename(sector_key = postcode) %>%
  inner_join(sector_lsoa_map, by = "sector_key") %>%
  group_by(lsoa_code) %>%
  summarise(population = sum(population), .groups = "drop")

write_csv(population_clean,"~/Projects/Data science/cleaned_datasets/population_clean.csv")
