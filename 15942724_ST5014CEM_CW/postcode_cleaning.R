library(tidyverse)
library(stringr)

#Read BUA codes and onspd Lookup
bua <- read_csv("~/Documents/postcodes/BUA24.csv") # mapping towns
onspd <- read_csv("~/Documents/postcodes/ONSPD_MAY_2026_UK.csv") 

names(onspd)

library(tibble)

towns <- tribble(
  ~county,    ~town_name,
  
  # Norfolk
  "Norfolk", "Attleborough",
  "Norfolk", "Aylsham",
  "Norfolk", "Caister-on-Sea",
  "Norfolk", "Cromer",
  "Norfolk", "Dereham",
  "Norfolk", "Diss",
  "Norfolk", "Downham Market",
  "Norfolk", "Fakenham",
  "Norfolk", "Great Yarmouth",
  "Norfolk", "Harleston",
  "Norfolk", "Hingham",
  "Norfolk", "Holt",
  "Norfolk", "Hunstanton",
  "Norfolk", "King's Lynn",
  "Norfolk", "North Walsham",
  "Norfolk", "Norwich",
  "Norfolk", "Sheringham",
  "Norfolk", "Swaffham",
  "Norfolk", "Thetford",
  "Norfolk", "Watton",
  "Norfolk", "Wells-next-the-Sea",
  "Norfolk", "Wymondham",
  
  # Suffolk
  "Suffolk", "Aldeburgh",
  "Suffolk", "Beccles",
  "Suffolk", "Brandon",
  "Suffolk", "Bungay",
  "Suffolk", "Bury St Edmunds",
  "Suffolk", "Clare",
  "Suffolk", "Eye",
  "Suffolk", "Felixstowe",
  "Suffolk", "Framlingham",
  "Suffolk", "Hadleigh",
  "Suffolk", "Halesworth",
  "Suffolk", "Haverhill",
  "Suffolk", "Ipswich",
  "Suffolk", "Leiston",
  "Suffolk", "Lowestoft",
  "Suffolk", "Mildenhall",
  "Suffolk", "Needham Market",
  "Suffolk", "Newmarket",
  "Suffolk", "Orford",
  "Suffolk", "Saxmundham",
  "Suffolk", "Southwold",
  "Suffolk", "Stowmarket",
  "Suffolk", "Sudbury",
  "Suffolk", "Woodbridge"
)

bua <- bua %>%
  mutate(BUA24NM = case_when(
    BUA24NM == "Wymondham (South Norfolk)" ~ "Wymondham",
    TRUE ~ BUA24NM
  ))

bua_lookup <- bua %>%
  transmute(town_code = BUA24CD, town_name = BUA24NM)

onspd_clean <- onspd %>%
  select(
    postcode = pcds,
    town_code = bua24cd,
    lsoa_code = lsoa21cd,
  )

postcode_lookup <- onspd_clean %>%
  inner_join(bua_lookup, by = "town_code")

#filter to towns that exist only in suffolk and norfolk
postcode_lookup <- postcode_lookup %>% 
  inner_join(towns,by = "town_name") %>% 
  mutate(postcode = gsub(" ", "", postcode))
         
write_csv(postcode_lookup,"~/Projects/Data science/cleaned_datasets/postcode_lookup.csv")

#--------------------
#---lsoa 
lsoa_pcd <- read_csv("~/Downloads/PCD_OA21_LSOA21_MSOA21_LAD_MAY26_UK_LU.csv")

lsoa_pcd <- lsoa_pcd %>% 
  select(
    pcds,
    lsoa21cd,
  )

lsoa_pcd <- lsoa_pcd %>% 
  left_join(postcode_lookup, by = c("pcds" = "postcode"))

lsoa_towns <- lsoa_pcd %>%
  group_by(lsoa21cd) %>%
  summarise(
    n_towns = n_distinct(town_name),
    .groups = "drop"
  )

sum(lsoa_towns$n_towns > 1)

lsoa_pcd %>%
  filter(lsoa21cd %in% (
    lsoa_towns %>%
      filter(n_towns > 1) %>%
      slice_head(n = 5) %>%
      pull(lsoa21cd)
  )) %>%
  arrange(lsoa21cd)

n_distinct(lsoa_pcd$lsoa21cd)

lsoa_lookup <- lsoa_pcd %>%
  count(lsoa21cd, bua24cd, town_name) %>%
  group_by(lsoa21cd) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(lsoa21cd, bua24cd, town_name)

