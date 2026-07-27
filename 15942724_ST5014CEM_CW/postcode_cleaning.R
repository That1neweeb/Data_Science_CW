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