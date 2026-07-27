
library(tidyverse)


#---appply county and year
read_ks4 <- function(path, county, year) {
  read_csv(path, show_col_types = FALSE, col_types = cols(.default = "c")) %>%
    mutate(
      county = county,
      academic_year = year
    )
}

nor_2122 <- read_ks4("~/Documents/school/education/2021-2022/926_ks4final.csv", "Norfolk", "2021-2022")
nor_2223 <- read_ks4("~/Documents/school/education/2022-2023/926_ks4final.csv", "Norfolk", "2022-2023")
nor_2324 <- read_ks4("~/Documents/school/education/2023-2024/926_ks4final.csv", "Norfolk", "2023-2024")
nor_2425 <- read_ks4("~/Documents/school/education/2024-2025/926_ks4final.csv", "Norfolk", "2024-2025")
suf_2122 <- read_ks4("~/Documents/school/education/2021-2022/935_ks4final.csv", "Suffolk", "2021-2022")
suf_2223 <- read_ks4("~/Documents/school/education/2022-2023/935_ks4final.csv", "Suffolk", "2022-2023")
suf_2324 <- read_ks4("~/Documents/school/education/2023-2024/935_ks4final.csv", "Suffolk", "2023-2024")
suf_2425 <- read_ks4("~/Documents/school/education/2024-2025/935_ks4final.csv", "Suffolk", "2024-2025")

# Combine all
schools_raw = bind_rows(
  nor_2122, nor_2223, nor_2324, nor_2425,
  suf_2122, suf_2223, suf_2324, suf_2425
)

# Search for ATT8 column
names(schools_raw)[grepl("ATT8", names(schools_raw), ignore.case = TRUE)]

schools_clean <- schools_raw %>%
  select(
    urn = URN,
    school_name = SCHNAME,
    postcode = PCODE,
    lea_code = LEA,
    county = county,
    academic_year = academic_year,
    total_pupils = TOTPUPS,
    att8_score = ATT8SCR
  ) %>%
  # Convert numeric columns
  mutate(
    att8_score = suppressWarnings(as.numeric(att8_score)),
    total_pupils = suppressWarnings(as.numeric(total_pupils)),
    postcode = gsub(" ", "", postcode)
  ) %>%
  
  filter(!is.na(att8_score))

glimpse(schools_clean)

write_csv(schools_clean, "~/Projects/Data science/cleaned_datasets/school_clean.csv")



