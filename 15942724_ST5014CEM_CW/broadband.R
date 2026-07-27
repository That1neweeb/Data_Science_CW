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

#--------------------------------------for scoring
broadband_summary <- broadband %>%
  group_by(town_name) %>%
  summarise(
    avg_download_speed = mean(`Median download speed (Mbit/s)`, na.rm = TRUE),
    avg_upload_speed = mean(`Median upload speed (Mbit/s)`, na.rm = TRUE),
    .groups = "drop"
  )

library(scales)


broadband_score <- broadband_summary %>%
  mutate(
    download_score = rescale(avg_download_speed, to = c(0, 100)),
    upload_score   = rescale(avg_upload_speed, to = c(0, 100)),
    fttp_score     = rescale(avg_fttp, to = c(0, 100)),
    sfbb_score     = rescale(avg_sfbb, to = c(0, 100)),
    ufbb_score     = rescale(avg_ufbb, to = c(0, 100))
  ) %>%
  mutate(
    broadband_score = rowMeans(
      pick(
        download_score,
        upload_score,
        fttp_score,
        sfbb_score,
        ufbb_score
      ),
      na.rm = TRUE
    )
  ) %>% 
  select(
    download_score,
    upload_score,
    fttp_score,
    sfbb_score,
    ufbb_score,
    broadband_score
  )

view(broadband_summary)
view(broadband_score)

view(broadband)

write_csv(broadband_summary,"~/Documents/Cleaneddatasets/broadband_summary.csv")
