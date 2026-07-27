# EDA 
library(tidyverse)
library(dplyr)
library(ggplot2)
library(scales)

selected_counties <- c("Norfolk", "Suffolk")
plot_dir <- "/home/workStation/Projects/Data science/EDA/Plots/"

#--import lookup dataset to apply town name, county 
postcode_lookup <- read_csv("~/Projects/Data science/cleaned_datasets/postcode_lookup.csv")


#----- for house prices
house_clean <- read_csv("~/Projects/Data science/cleaned_datasets/house_clean.csv")

house_price_table <- house_clean %>% 
  inner_join(postcode_lookup %>% select(postcode,town_name,county),by = "postcode")




# create dir if it doesn't exist
dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)

# ---- 1. Summary stats (mean, median, SD) for 2022 ----
summary_stats <- house_price_table %>%
  filter(year == 2022, county %in% selected_counties) %>%
  group_by(county) %>%
  summarise(
    mean_price   = mean(price, na.rm = TRUE),
    median_price = median(price, na.rm = TRUE),
    sd_price     = sd(price, na.rm = TRUE),
    n            = n(),
    .groups = "drop"
  )

print(summary_stats)

# ---- 2. Box Plot (2022) ----
box_data <- house_price_table %>%
  filter(year == 2022, county %in% selected_counties)

p_box <- ggplot(box_data, aes(x = county, y = price, fill = county)) +
  geom_boxplot(outlier.alpha = 0.3) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "House Price Distribution: Norfolk vs Suffolk (2022)",
    x = "County", y = "Price"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

p_box

ggsave(paste0(plot_dir, "boxplot_price_2022.png"), plot = p_box,
       width = 8, height = 6, dpi = 300)

# ---- 3. Bar Chart (avg price, 2022) ----
p_bar <- ggplot(summary_stats, aes(x = county, y = mean_price, fill = county)) +
  geom_col(width = 0.5) +
  geom_text(aes(label = comma(round(mean_price))), vjust = -0.5) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Average House Price: Norfolk vs Suffolk (2022)",
    x = "County", y = "Average Price"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

p_bar

ggsave(paste0(plot_dir, "barchart_avgprice_2022.png"), plot = p_bar,
       width = 8, height = 6, dpi = 300)

# ---- 4. Line Chart (avg price trend, 2021–2025) ----
line_data <- house_price_table %>%
  filter(year %in% 2021:2025, county %in% selected_counties) %>%
  group_by(county, year) %>%
  summarise(avg_price = mean(price, na.rm = TRUE), .groups = "drop")

p_line <- ggplot(line_data, aes(x = year, y = avg_price, color = county, group = county)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = 2021:2025) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Average House Price Trend: Norfolk vs Suffolk (2021–2025)",
    x = "Year", y = "Average Price", color = "County"
  ) +
  theme_minimal()

p_line

ggsave(paste0(plot_dir, "linechart_trend_2021_2025.png"), plot = p_line,
       width = 8, height = 6, dpi = 300)

#---------broadband speed 
broadband_cleaned <- read_csv("~/Projects/Data science/cleaned_datasets/broadband_cleaned.csv")

broadband_table <- broadband_cleaned %>% 
  inner_join(postcode_lookup %>% select(postcode,town_name,county),by="postcode")

norfolk_towns <- c("Attleborough", "Aylsham", "Caister-on-Sea", "Cromer", "Dereham",
                   "Diss", "Downham Market", "Fakenham", "Great Yarmouth", "Harleston",
                   "Hingham", "Holt", "Hunstanton", "King's Lynn", "North Walsham",
                   "Norwich", "Sheringham", "Swaffham", "Thetford", "Watton",
                   "Wells-next-the-Sea", "Wymondham")

suffolk_towns <- c("Aldeburgh", "Beccles", "Brandon", "Bungay", "Bury St Edmunds",
                   "Clare", "Eye", "Felixstowe", "Framlingham", "Hadleigh",
                   "Halesworth", "Haverhill", "Ipswich", "Leiston", "Lowestoft",
                   "Mildenhall", "Needham Market", "Newmarket", "Orford", "Saxmundham",
                   "Southwold", "Stowmarket", "Sudbury", "Woodbridge")

# ---- 1. Box Plot: avg download speed by town, Norfolk ----
norfolk_data <- broadband_table %>%
  filter(county == "Norfolk")

p_box_norfolk <- ggplot(norfolk_data, aes(x = reorder(town_name, avg_download, FUN = median),
                                          y = avg_download)) +
  geom_boxplot(fill = "#2c7fb8", outlier.alpha = 0.3) +
  coord_flip() +
  labs(
    title = "Average Download Speed by Town — Norfolk",
    x = "Town", y = "Average Download Speed (Mbps)"
  ) +
  theme_minimal()

p_box_norfolk

ggsave(paste0(plot_dir, "boxplot_avgdownload_norfolk_towns.png"), plot = p_box_norfolk,
       width = 9, height = 8, dpi = 300)

# ---- 2. Box Plot: avg download speed by town, Suffolk ----
suffolk_data <- broadband_table %>%
  filter(county == "Suffolk") %>% 
  filter(avg_download < 250)

p_box_suffolk <- ggplot(suffolk_data, aes(x = reorder(town_name, avg_download, FUN = median),
                                          y = avg_download)) +
  geom_boxplot(fill = "#de2d26", outlier.alpha = 0.3) +
  coord_flip() +
  labs(
    title = "Average Download Speed by Town — Suffolk",
    x = "Town", y = "Average Download Speed (Mbps)"
  ) +
  theme_minimal()

p_box_suffolk

ggsave(paste0(plot_dir, "boxplot_avgdownload_suffolk_towns.png"), plot = p_box_suffolk,
       width = 9, height = 8, dpi = 300)

# ---- 3. Stat Bar Chart: avg speed & max speed for both counties ----
speed_summary <- broadband_table %>%
  group_by(county) %>%
  summarise(
    avg_download_mean = mean(avg_download, na.rm = TRUE),
    max_download_mean = mean(max_download, na.rm = TRUE),
    avg_upload_mean   = mean(avg_upload, na.rm = TRUE),
    max_upload_mean   = mean(max_upload, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_longer(cols = -county, names_to = "metric", values_to = "value")

p_bar_speed <- ggplot(speed_summary, aes(x = metric, y = value, fill = county)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6) +
  geom_text(aes(label = round(value, 1)),
            position = position_dodge(width = 0.7), vjust = -0.5, size = 3.2) +
  scale_x_discrete(labels = c(
    avg_download_mean = "Avg Download",
    max_download_mean = "Max Download",
    avg_upload_mean   = "Avg Upload",
    max_upload_mean   = "Max Upload"
  )) +
  labs(
    title = "Average & Max Broadband Speeds: Norfolk vs Suffolk",
    x = "Metric", y = "Speed (Mbps)", fill = "County"
  ) +
  theme_minimal()

p_bar_speed

ggsave(paste0(plot_dir, "barchart_speeds_norfolk_suffolk.png"), plot = p_bar_speed,
       width = 9, height = 6, dpi = 300)


#---------------------------School -------------------------------------------------------------------
school_clean <- read_csv("~/Projects/Data science/cleaned_datasets/school_clean.csv") 

school_table <- school_clean %>% 
  inner_join(postcode_lookup %>% select(postcode,town_name,county),by = "postcode")

ggplot(school_table, aes(x = reorder(town_name, att8_score, FUN = median),
                      y = att8_score,
                      fill = county)) +
  geom_boxplot(outlier.shape = 21, outlier.alpha = 0.6) +
  coord_flip() +
  labs(
    title = "Attainment 8 Score by Town",
    subtitle = "Suffolk vs Norfolk",
    x = "Town",
    y = "Attainment 8 Score",
    fill = "County"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "top"
  ) +
  scale_fill_manual(values = c("Suffolk" = "#4C72B0", "Norfolk" = "#DD8452"))

ggsave("att8_boxplot_suffolk_norfolk.png", width = 10, height = 8, dpi = 300, bg = "white")


# avg Attainment 8 per town per year
library(tidyverse)

town_att8_year <- school_table %>%
  mutate(year_start = as.integer(str_sub(academic_year, 1, 4))) %>%
  group_by(town_name, county, year_start) %>%
  summarise(avg_att8 = weighted.mean(att8_score, w = total_pupils), .groups = "drop")

# --- Norfolk, faceted by town ---
norfolk_plot <- town_att8_year %>%
  filter(county == "Norfolk") %>%
  ggplot(aes(x = year_start, y = avg_att8)) +
  geom_line(color = "steelblue", linewidth = 0.9) +
  geom_point(color = "steelblue", size = 1.8) +
  facet_wrap(~ town_name) +
  scale_x_continuous(breaks = scales::pretty_breaks()) +
  labs(
    title = "Average Attainment 8 Score by Town — Norfolk",
    x = "Academic Year (start)", y = "Average Attainment 8 Score"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

norfolk_plot
ggsave(paste0(plot_dir, "line_att8_norfolk_by_town.png"),
       plot = norfolk_plot, width = 12, height = 9, dpi = 300)

# --- Suffolk, same treatment ---
suffolk_plot <- town_att8_year %>%
  filter(county == "Suffolk") %>%
  ggplot(aes(x = year_start, y = avg_att8)) +
  geom_line(color = "firebrick", linewidth = 0.9) +
  geom_point(color = "firebrick", size = 1.8) +
  facet_wrap(~ town_name) +
  scale_x_continuous(breaks = scales::pretty_breaks()) +
  labs(
    title = "Average Attainment 8 Score by Town — Suffolk",
    x = "Academic Year (start)", y = "Average Attainment 8 Score"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

suffolk_plot
ggsave(paste0(plot_dir, "line_att8_suffolk_by_town.png"),
       plot = suffolk_plot, width = 12, height = 9, dpi = 300)

#------Crime rate --------------------------------------------------------------------------------------------

library(fmsb)

#--load dataset 
crime_cleaned <- read_csv("~/Projects/Data science/cleaned_datasets/crime_cleaned.csv")
population_lsoa <- read_csv("~/Projects/Data science/cleaned_datasets/population_clean.csv")

# lsoa -> county bridge (same majority-vote logic as lsoa_town_map)
lsoa_county_map <- postcode_lookup %>%
  count(lsoa_code, county, sort = TRUE) %>%
  group_by(lsoa_code) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(lsoa_code, county)

# population by county
population_county <- population_lsoa %>%
  inner_join(lsoa_county_map, by = "lsoa_code") %>%
  group_by(county) %>%
  summarise(population = sum(population), .groups = "drop")

# population by town, with county attached (for the pie chart)
population_town_county <- population_lsoa %>%
  inner_join(lsoa_town_map, by = "lsoa_code") %>%
  inner_join(lsoa_county_map, by = "lsoa_code") %>%
  group_by(town_name, county) %>%
  summarise(population = sum(population), .groups = "drop")

# crime data with county + town attached, once, reused everywhere below
crime_full <- crime_cleaned %>%
  inner_join(lsoa_town_map, by = "lsoa_code") %>%
  inner_join(lsoa_county_map, by = "lsoa_code") %>%
  filter(county %in% c("Norfolk", "Suffolk"))

#---1.crime in both counties in year 2024
CRIME_TYPE <- "Burglary"  
YEAR       <- 2024

box_data <- crime_full %>%
  filter(crime_type == CRIME_TYPE, year == YEAR) %>%
  group_by(county, town_name) %>%
  summarise(crime_count = n(), .groups = "drop")

box_plot <- ggplot(box_data, aes(x = county, y = crime_count, fill = county)) +
  geom_boxplot() +
  labs(
    title = paste(CRIME_TYPE, "counts by town —", YEAR),
    x = "County", y = "Crime count per town"
  ) +
  theme_minimal()

box_plot  # display it

ggsave(
  filename = paste0(plot_dir, "boxplot_", CRIME_TYPE, "_", YEAR, ".png"),
  plot = box_plot, width = 8, height = 6, dpi = 300
)

#--2 crime rate for vechile crime 
START_YEAR <- 2024  

vehicle_monthly <- crime_full %>%
  filter(crime_type == "Vehicle crime") %>%
  mutate(
    period_month = case_when(
      month_num >= 5  & year == START_YEAR     ~ month_num,
      month_num <= 4  & year == START_YEAR + 1 ~ month_num + 12,
      TRUE ~ NA_real_
    )
  ) %>%
  filter(!is.na(period_month)) %>%
  group_by(county, period_month) %>%
  summarise(crime_count = n(), .groups = "drop") %>%
  left_join(population_county, by = "county") %>%
  mutate(rate_per_100k = 100000 * crime_count / population)

radar_data <- vehicle_monthly %>%
  select(county, period_month, rate_per_100k) %>%
  pivot_wider(names_from = period_month, values_from = rate_per_100k, values_fill = 0)

month_labels <- c("May","Jun","Jul","Aug","Sep","Oct","Nov","Dec","Jan","Feb","Mar","Apr")
radar_matrix <- radar_data %>% select(-county) %>% as.data.frame()
names(radar_matrix) <- month_labels
rownames(radar_matrix) <- radar_data$county

radar_plot_data <- rbind(
  max = apply(radar_matrix, 2, max) * 1.1,
  min = 0,
  radar_matrix
)

png(
  filename = paste0(plot_dir, "radar_vehicle_crime_", START_YEAR, "_", START_YEAR + 1, ".png"),
  width = 8, height = 8, units = "in", res = 300
)

radarchart(radar_plot_data,
           pcol = c("firebrick", "steelblue"),
           plwd = 2, plty = 1,
           title = "Vehicle crime rate per 100,000 — May to April"
)
legend("topright", legend = rownames(radar_matrix),
       col = c("firebrick", "steelblue"), lty = 1, lwd = 2)

dev.off()   
#---png saves it to the dir need to run it twice to load in R
radarchart(radar_plot_data,
           pcol = c("firebrick", "steelblue"),
           plwd = 2, plty = 1,
           title = "Vehicle crime rate per 100,000 — May to April"
)
legend("topright", legend = rownames(radar_matrix),
       col = c("firebrick", "steelblue"), lty = 1, lwd = 2)

#----3 labelled pie chart
CHOSEN_COUNTY <- "Norfolk"   # <- or "Suffolk", your pick

robbery_town <- crime_full %>%
  filter(crime_type == "Robbery", county == CHOSEN_COUNTY) %>%
  group_by(town_name) %>%
  summarise(crime_count = n(), .groups = "drop") %>%
  inner_join(
    population_town_county %>% filter(county == CHOSEN_COUNTY),
    by = "town_name"
  ) %>%
  mutate(rate_per_100k = 100000 * crime_count / population)

pie_plot <- ggplot(robbery_town, aes(x = "", y = rate_per_100k, fill = town_name)) +
  geom_col(width = 1, color = "white") +
  coord_polar(theta = "y") +
  geom_text(aes(label = paste0(town_name, "\n", round(rate_per_100k, 1))),
            position = position_stack(vjust = 0.5), size = 3) +
  labs(title = paste("Robbery rate per 100,000 by town —", CHOSEN_COUNTY)) +
  theme_void() +
  theme(legend.position = "none")

pie_plot

ggsave(
  filename = paste0(plot_dir, "pie_robbery_rate_", CHOSEN_COUNTY, ".png"),
  plot = pie_plot, width = 9, height = 9, dpi = 300
)

#------4 line chart drug offence rate
drug_yearly <- crime_full %>%
  filter(crime_type == "Drugs", year %in% 2023:2026) %>%
  group_by(county, year) %>%
  summarise(crime_count = n(), .groups = "drop") %>%
  left_join(population_county, by = "county") %>%
  mutate(rate_per_100k = 100000 * crime_count / population)

line_plot <- ggplot(drug_yearly, aes(x = year, y = rate_per_100k, color = county)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  labs(
    title = "Drug offence rate per 100,000 — 2023 to 2026",
    x = "Year", y = "Rate per 100,000 people"
  ) +
  theme_minimal()

line_plot

ggsave(
  filename = paste0(plot_dir, "line_drug_offence_rate_2023_2026.png"),
  plot = line_plot, width = 8, height = 6, dpi = 300
)

#----------------------linear models


## Linear Models: house price, download speed, Attainment 8, drug rate



data_dir <- "~/Projects/Data science/cleaned_datasets/"
plot_dir <- "/home/workStation/Projects/Data science/EDA/Plots/"
dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)

# 1. LOAD
postcode_lookup  <- read_csv(paste0(data_dir, "postcode_lookup.csv"))
population_clean <- read_csv(paste0(data_dir, "population_clean.csv"))   # already lsoa-level
school_clean     <- read_csv(paste0(data_dir, "school_clean.csv"))
house_clean      <- read_csv(paste0(data_dir, "house_clean.csv"))
crime_cleaned    <- read_csv(paste0(data_dir, "crime_cleaned.csv"))
broadband_clean  <- read_csv(paste0(data_dir, "broadband_cleaned.csv"))

#2. BRIDGE TABLES

lsoa_town_map <- postcode_lookup %>%
  count(lsoa_code, town_name, sort = TRUE) %>%
  group_by(lsoa_code) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(lsoa_code, town_name)

postcode_town_map <- postcode_lookup %>%
  distinct(postcode, town_name)

# 3. TOWN-LEVEL POPULATION (needed for drug rate per 100k)

population_town <- population_clean %>%
  inner_join(lsoa_town_map, by = "lsoa_code") %>%
  group_by(town_name) %>%
  summarise(population = sum(population), .groups = "drop")

# 4. TOWN-LEVEL METRICS


# house price — median, all years pooled
town_price <- house_clean %>%
  filter(!is.na(price)) %>%
  inner_join(postcode_town_map, by = "postcode") %>%
  group_by(town_name) %>%
  summarise(median_price = median(price), .groups = "drop")

# download speed — mean avg_download
town_broadband <- broadband_clean %>%
  filter(!is.na(avg_download)) %>%
  inner_join(postcode_town_map, by = "postcode") %>%
  group_by(town_name) %>%
  summarise(avg_dl = mean(avg_download), .groups = "drop")

# attainment 8 — pupil-weighted average, all years pooled
town_school <- school_clean %>%
  filter(!is.na(att8_score), !is.na(total_pupils)) %>%
  inner_join(postcode_town_map, by = "postcode") %>%
  group_by(town_name) %>%
  summarise(avg_att8 = weighted.mean(att8_score, w = total_pupils), .groups = "drop")

# drug offence rate per 100k residents
town_drug <- crime_cleaned %>%
  filter(crime_type == "Drugs") %>%
  inner_join(lsoa_town_map, by = "lsoa_code") %>%
  group_by(town_name) %>%
  summarise(crime_count = n(), .groups = "drop") %>%
  inner_join(population_town, by = "town_name") %>%
  mutate(drug_rate = 100000 * crime_count / population) %>%
  select(town_name, drug_rate)

# 5. CONSOLIDATE TO ONE TOWN-LEVEL TABLE

town_all <- town_price %>%
  inner_join(town_broadband, by = "town_name") %>%
  inner_join(town_school,    by = "town_name") %>%
  inner_join(town_drug,      by = "town_name")

cat("Towns available for linear models:", nrow(town_all), "\n")

# 6. LINEAR MODEL + PLOT HELPER

run_lm_plot <- function(data, xvar, yvar, xlab, ylab, filename) {
  model <- lm(reformulate(xvar, response = yvar), data = data)
  print(summary(model))
  
  p <- ggplot(data, aes(x = .data[[xvar]], y = .data[[yvar]])) +
    geom_point(color = "steelblue", alpha = 0.7) +
    geom_smooth(method = "lm", se = TRUE, color = "firebrick") +
    labs(title = paste(ylab, "vs", xlab), x = xlab, y = ylab) +
    theme_minimal()
  
  print(p)
  ggsave(paste0(plot_dir, filename), plot = p, width = 8, height = 6, dpi = 300)
  
  model
}

## 7. LINEAR MODELS

# 1. house price vs download speed
m1 <- run_lm_plot(town_all, "avg_dl", "median_price",
                  "Average Download Speed", "Median House Price",
                  "lm_price_vs_downloadspeed.png")

# 2. house price vs drug offence rate
m2 <- run_lm_plot(town_all, "drug_rate", "median_price",
                  "Drug Offence Rate per 100k", "Median House Price",
                  "lm_price_vs_drugrate.png")

# 3. house price vs average attainment 8 scores
m3 <- run_lm_plot(town_all, "avg_att8", "median_price",
                  "Average Attainment 8 Score", "Median House Price",
                  "lm_price_vs_att8.png")

# 4. average attainment 8 scores vs drug offence rate
m4 <- run_lm_plot(town_all, "drug_rate", "avg_att8",
                  "Drug Offence Rate per 100k", "Average Attainment 8 Score",
                  "lm_att8_vs_drugrate.png")

# 5. average download speed vs drug offence rate
m5 <- run_lm_plot(town_all, "drug_rate", "avg_dl",
                  "Drug Offence Rate per 100k", "Average Download Speed",
                  "lm_downloadspeed_vs_drugrate.png")

# 6. average download speed vs average attainment 8 scores
m6 <- run_lm_plot(town_all, "avg_att8", "avg_dl",
                  "Average Attainment 8 Score", "Average Download Speed",
                  "lm_downloadspeed_vs_att8.png")


# write summaries of model
library(broom)

summarise_models <- function(model_list, model_names) {
  map2_dfr(model_list, model_names, function(model, name) {
    tidy_stats  <- tidy(model)     # coefficients, std error, t-stat, p-value
    glance_stats <- glance(model)  # r.squared, adj.r.squared, overall p-value
    
    tibble(
      model        = name,
      term         = tidy_stats$term[2],          # the predictor (skip intercept row)
      estimate     = tidy_stats$estimate[2],
      std_error    = tidy_stats$std.error[2],
      p_value      = tidy_stats$p.value[2],
      r_squared    = glance_stats$r.squared,
      adj_r_squared = glance_stats$adj.r.squared
    )
  })
}

model_summary_table <- summarise_models(
  model_list  = list(m1, m2, m3, m4, m5, m6),
  model_names = c(
    "price_vs_downloadspeed",
    "price_vs_drugrate",
    "price_vs_att8",
    "att8_vs_drugrate",
    "downloadspeed_vs_drugrate",
    "downloadspeed_vs_att8"
  )
)

print(model_summary_table)

write_csv(model_summary_table, paste0(data_dir, "linear_model_summaries.csv"))
