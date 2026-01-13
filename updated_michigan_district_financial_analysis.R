library(readxl)
library(dplyr)
library(stringr)
library(tidyr)


Michigan_2023_2024_financial_revenue_data_files <- read_excel("updated michigan district revenue.xlsx", sheet = "District Revenue Data")

View(Michigan_2023_2024_financial_revenue_data_files)


Michigan_2023_2024_financial_revenue_data_files <- Michigan_2023_2024_financial_revenue_data_files %>%
  mutate(Amount = as.numeric(gsub("-", "", Amount)))

School_District <- read_excel("School_District.xlsx")

Michigan_2023_2024_financial_revenue_data_files <- Michigan_2023_2024_financial_revenue_data_files %>%
  left_join(School_District %>% select(`DCode`, `FIPSCode`), by = c("District Code" = "DCode"))

staff_data <- read_excel("michigan_education_staff.xlsx")


## filter data to keep only data where the major class code description identified the source of revenue as "Federal"
## Clean up data to remove - symbol and rename Amount column

federal_revenue <- Michigan_2023_2024_financial_revenue_data_files %>%
  filter(grepl("Federal", `Major Class Code Description`, ignore.case = TRUE)) %>%
  select(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Fund Code`, 
         `Major Class Code`, `Major Class Code Description`, `Suffix Code`, 
         `Suffix Description`, `Amount`) %>%
  rename(`Total Federal Revenue` = Amount)

## Calculate the total revenue for each district
total_revenue <- Michigan_2023_2024_financial_revenue_data_files %>%
  group_by(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`) %>%
  summarize(`Amount` = sum(`Amount`, na.rm = TRUE), .groups = "drop") %>%
  rename(`Total Revenue` = Amount)


## Group by district and sum the total federal money received by each district

federal_revenue_summary <- federal_revenue %>%
  group_by(`Fiscal Year`, `District Code`,  `FIPSCode`,`District Name`) %>%
  summarize(`Total Federal Revenue` = sum(`Total Federal Revenue`, na.rm = TRUE), .groups = "drop")


## Join the federal revenue to the overall revenue and calculate percentage
federal_revenue_summary <- federal_revenue_summary %>%
  left_join(total_revenue %>% select(`District Code`, `Total Revenue`), by = "District Code")

federal_revenue_summary <- federal_revenue_summary %>%
  mutate(`Percent of Revenue from Federal` = (`Total Federal Revenue` / `Total Revenue`))

## Filter data to keep only data where the federal monies was identified as Title specific funding

title_revenue <- Michigan_2023_2024_financial_revenue_data_files %>%
  filter(grepl("Title", `Suffix Description`, ignore.case = TRUE)) %>%
  select(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Fund Code`, 
         `Major Class Code`, `Major Class Code Description`, `Suffix Code`, 
         `Suffix Description`, `Amount`) %>%
  rename(`Total Title Revenue` = Amount) %>%
  left_join(total_revenue %>% select(`District Code`, `Total Revenue`), by = "District Code") %>%
  mutate(`Percent of Title Revenue from Federal` = (`Total Title Revenue` / `Total Revenue`))

## Group by district and title category and sum the total within that grouping

title_revenue_summary <- title_revenue %>%
  group_by(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`) %>%
  summarize(
    `Total Title Revenue` = sum(`Total Title Revenue`, na.rm = TRUE),
    `Total Revenue` = first(`Total Revenue`), 
    `Percent of Title Revenue from Federal` = first(`Percent of Title Revenue from Federal`),
    .groups = "drop"
  ) %>%
  select(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Total Title Revenue`, `Total Revenue`, `Percent of Title Revenue from Federal`)



## Filter data to keep only data where the federal monies was identified as Title 1 funding

title_I_revenue <- Michigan_2023_2024_financial_revenue_data_files %>%
  filter(grepl("Title I Regular", `Suffix Description`, ignore.case = TRUE)) %>%
  select(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Fund Code`, 
         `Major Class Code`, `Major Class Code Description`, `Suffix Code`, 
         `Suffix Description`, `Amount`) %>%
  rename(`Total Federal Revenue` = Amount) %>%
  left_join(total_revenue %>% select(`District Code`, `Total Revenue`), by = "District Code") %>%
  mutate(`Percent of Revenue from Title I` = (`Total Federal Revenue` / `Total Revenue`))

## Group by district and sum the total amount of monies received by each district for Title 1 funding

title_I_revenue_summary <- title_I_revenue %>%
  group_by(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Total Revenue`, `Percent of Revenue from Title I`) %>%
  summarize(`Total Federal Revenue` = sum(`Total Federal Revenue`, na.rm = TRUE), .groups = "drop") %>%
  select(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Total Federal Revenue`, `Total Revenue`, `Percent of Revenue from Title I`) %>%
  rename(`Total Title I Revenue` = `Total Federal Revenue`)


## Title II
title_II_revenue <- Michigan_2023_2024_financial_revenue_data_files %>%
  filter(grepl("Title II", `Suffix Description`, ignore.case = TRUE)) %>%
  select(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Fund Code`, 
         `Major Class Code`, `Major Class Code Description`, `Suffix Code`, 
         `Suffix Description`, `Amount`) %>%
  rename(`Total Federal Revenue` = Amount) %>%
  left_join(total_revenue %>% select(`District Code`, `Total Revenue`), by = "District Code") %>%
  mutate(`Percent of Revenue from Title II` = (`Total Federal Revenue` / `Total Revenue`))


title_II_revenue_summary <- title_II_revenue %>%
  group_by(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Total Revenue`, `Percent of Revenue from Title II`) %>%
  summarize(`Total Federal Revenue` = sum(`Total Federal Revenue`, na.rm = TRUE), .groups = "drop") %>%
  select(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Total Federal Revenue`, `Total Revenue`, `Percent of Revenue from Title II`) %>%
  rename(`Total Title II Revenue` = `Total Federal Revenue`)





## Filter data to keep only data where the federal monies was identified for Title IV funding

title_IV <- Michigan_2023_2024_financial_revenue_data_files %>%
  filter(grepl("Title IV", `Suffix Description`, ignore.case = TRUE)) %>%
  select(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Fund Code`, 
         `Major Class Code`, `Major Class Code Description`, `Suffix Code`, 
         `Suffix Description`, `Amount`) %>%
  rename(`Total Federal Revenue` = Amount) %>%
  left_join(total_revenue %>% select(`District Code`, `Total Revenue`), by = "District Code") %>%
  mutate(`Percent of Revenue from Title IV` = (`Total Federal Revenue` / `Total Revenue`))


title_IV_revenue_summary <- title_IV %>%
  group_by(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Total Revenue`, `Percent of Revenue from Title IV`) %>%
  summarize(`Total Federal Revenue` = sum(`Total Federal Revenue`, na.rm = TRUE), .groups = "drop") %>%
  select(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Total Federal Revenue`, `Total Revenue`, `Percent of Revenue from Title IV`) %>%
  rename(`Total Title IV Revenue` = `Total Federal Revenue`)


## Title V

title_V <- Michigan_2023_2024_financial_revenue_data_files %>%
  filter(grepl("Title V", `Suffix Description`, ignore.case = TRUE)) %>%
  select(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Fund Code`, 
         `Major Class Code`, `Major Class Code Description`, `Suffix Code`, 
         `Suffix Description`, `Amount`) %>%
  rename(`Total Federal Revenue` = Amount) %>%
  left_join(total_revenue %>% select(`District Code`, `Total Revenue`), by = "District Code") %>%
  mutate(`Percent of Revenue from Title V` = (`Total Federal Revenue` / `Total Revenue`))


title_V_revenue_summary <- title_V %>%
  group_by(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Total Revenue`, `Percent of Revenue from Title V`) %>%
  summarize(`Total Federal Revenue` = sum(`Total Federal Revenue`, na.rm = TRUE), .groups = "drop") %>%
  select(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Total Federal Revenue`, `Total Revenue`, `Percent of Revenue from Title V`) %>%
  rename(`Total Title V Revenue` = `Total Federal Revenue`)




## Filter data to keep only data where the federal monies was identified as School Lunch funding

school_lunch_revenue <- federal_revenue %>%
  filter(grepl("School Lunch", `Suffix Description`, ignore.case = TRUE)) %>%
  select(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Fund Code`, 
         `Major Class Code`, `Major Class Code Description`, `Suffix Code`, 
         `Suffix Description`, `Total Federal Revenue`) %>%
  left_join(total_revenue %>% select(`District Code`, `Total Revenue`), by = "District Code") %>%
  mutate(`Percent of Revenue from School Lunch` = (`Total Federal Revenue` / `Total Revenue`))


## Group by district and sum the total amount of monies received by each district for School Lunch funding

school_lunch_revenue_summary <- school_lunch_revenue %>%
  group_by(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Total Revenue`, `Percent of Revenue from School Lunch`) %>%
  summarize(`Total Federal Revenue` = sum(`Total Federal Revenue`, na.rm = TRUE), .groups = "drop") %>%
  select(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Total Federal Revenue`, `Total Revenue`, `Percent of Revenue from School Lunch`) %>%
  rename(`Federal School Lunch Revenue` = `Total Federal Revenue`)




## Filter data to keep only data where the federal monies was identified as Special Education funding

special_education_revenue <- federal_revenue %>%
  filter(grepl("Special Education", `Suffix Description`, ignore.case = TRUE)) %>%
  select(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Fund Code`, 
         `Major Class Code`, `Major Class Code Description`, `Suffix Code`, 
         `Suffix Description`, `Total Federal Revenue`) %>%
  left_join(total_revenue %>% select(`District Code`, `Total Revenue`), by = "District Code") %>%
  mutate(`Percent of Revenue from Special Education` = (`Total Federal Revenue` / `Total Revenue`))


## Group by district and sum the total amount of monies received by each district for Special Education funding

special_education_revenue_summary <- special_education_revenue %>%
  group_by(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Total Revenue`, `Percent of Revenue from Special Education`) %>%
  summarize(`Total Federal Revenue` = sum(`Total Federal Revenue`, na.rm = TRUE), .groups = "drop") %>%
  select(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Total Federal Revenue`, `Total Revenue`, `Percent of Revenue from Special Education`) %>%
  rename(`Federal Special Education Revenue` = `Total Federal Revenue`)


## Bilingual Funding

bilingual_revenue <- federal_revenue %>%
  filter(grepl("Bilingual", `Suffix Description`, ignore.case = TRUE)) %>%
  select(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Fund Code`, 
         `Major Class Code`, `Major Class Code Description`, `Suffix Code`, 
         `Suffix Description`, `Total Federal Revenue`) %>%
  left_join(total_revenue %>% select(`District Code`, `Total Revenue`), by = "District Code") %>%
  mutate(`Percent of Revenue from Bilingual Funding` = (`Total Federal Revenue` / `Total Revenue`))


bilingual_revenue_summary <- bilingual_revenue %>%
  group_by(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Total Revenue`, `Percent of Revenue from Bilingual Funding`) %>%
  summarize(`Total Federal Revenue` = sum(`Total Federal Revenue`, na.rm = TRUE), .groups = "drop") %>%
  select(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Total Federal Revenue`, `Total Revenue`, `Percent of Revenue from Bilingual Funding`) %>%
  rename(`Federal Bilingual Revenue` = `Total Federal Revenue`)



## combine duplicate District Codes
title_IV_revenue_summary <- title_IV_revenue_summary %>%
  group_by(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`) %>%
  summarize(
    `Total Title IV Revenue` = sum(`Total Title IV Revenue`, na.rm = TRUE),
    `Total Revenue` = first(`Total Revenue`),
    .groups = "drop") %>%
  mutate(`Percent of Revenue from Title IV` = `Total Title IV Revenue` / `Total Revenue`) %>%
  select(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Total Title IV Revenue`, `Total Revenue`, `Percent of Revenue from Title IV`)



title_I_revenue_summary <- title_I_revenue_summary %>%
  group_by(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`) %>%
  summarize(
    `Total Title I Revenue` = sum(`Total Title I Revenue`, na.rm = TRUE),
    `Total Revenue` = first(`Total Revenue`),
    .groups = "drop") %>%
  mutate(`Percent of Revenue from Title I` = `Total Title I Revenue` / `Total Revenue`) %>%
  select(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Total Title I Revenue`, `Total Revenue`, `Percent of Revenue from Title I`)


title_II_revenue_summary <- title_II_revenue_summary %>%
  group_by(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`) %>%
  summarize(
    `Total Title II Revenue` = sum(`Total Title II Revenue`, na.rm = TRUE),
    `Total Revenue` = first(`Total Revenue`),
    .groups = "drop") %>%
  mutate(`Percent of Revenue from Title II` = `Total Title II Revenue` / `Total Revenue`) %>%
  select(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Total Title II Revenue`, `Total Revenue`, `Percent of Revenue from Title II`)


title_V_revenue_summary <- title_V_revenue_summary %>%
  group_by(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`) %>%
  summarize(
    `Total Title V Revenue` = sum(`Total Title V Revenue`, na.rm = TRUE),
    `Total Revenue` = first(`Total Revenue`),
    .groups = "drop") %>%
  mutate(`Percent of Revenue from Title V` = `Total Title V Revenue` / `Total Revenue`) %>%
  select(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Total Title V Revenue`, `Total Revenue`, `Percent of Revenue from Title V`)

school_lunch_revenue_summary <- school_lunch_revenue_summary %>%
  group_by(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`) %>%
  summarize(
    `Federal School Lunch Revenue` = sum(`Federal School Lunch Revenue`, na.rm = TRUE),
    `Total Revenue` = first(`Total Revenue`),
    .groups = "drop") %>%
  mutate(`Percent of Revenue from School Lunch` = `Federal School Lunch Revenue` / `Total Revenue`) %>%
  select(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Federal School Lunch Revenue`, `Total Revenue`, `Percent of Revenue from School Lunch`)

special_education_revenue_summary <- special_education_revenue_summary %>%
  group_by(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`) %>%
  summarize(
    `Federal Special Education Revenue` = sum(`Federal Special Education Revenue`, na.rm = TRUE),
    `Total Revenue` = first(`Total Revenue`),
    .groups = "drop") %>%
  mutate(`Percent of Revenue from Special Education` = `Federal Special Education Revenue` / `Total Revenue`) %>%
  select(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Federal Special Education Revenue`, `Total Revenue`, `Percent of Revenue from Special Education`)


bilingual_revenue_summary <- bilingual_revenue_summary %>%
  group_by(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`) %>%
  summarize(
    `Federal Bilingual Revenue` = sum(`Federal Bilingual Revenue`, na.rm = TRUE),
    `Total Revenue` = first(`Total Revenue`),
    .groups = "drop") %>%
  mutate(`Percent of Revenue from Bilingual Funding` = `Federal Bilingual Revenue` / `Total Revenue`) %>%
  select(`Fiscal Year`, `District Code`, `FIPSCode`, `District Name`, `Federal Bilingual Revenue`, `Total Revenue`, `Percent of Revenue from Bilingual Funding`)



district_revenue_analysis <- federal_revenue_summary %>%
  left_join(title_revenue_summary %>% select(`District Code`, `Total Title Revenue`, `Percent of Title Revenue from Federal`), by = "District Code") %>%
  left_join(title_I_revenue_summary %>% select(`District Code`, `Total Title I Revenue`, `Percent of Revenue from Title I`), by = "District Code")%>%
  left_join(title_II_revenue_summary %>% select(`District Code`, `Total Title II Revenue`, `Percent of Revenue from Title II`), by = "District Code")%>%
  left_join(title_IV_revenue_summary %>% select(`District Code`, `Total Title IV Revenue`, `Percent of Revenue from Title IV`), by = "District Code")%>%
  left_join(title_V_revenue_summary %>% select(`District Code`, `Total Title V Revenue`, `Percent of Revenue from Title V`), by = "District Code")%>%
  left_join(school_lunch_revenue_summary %>% select(`District Code`, `Federal School Lunch Revenue`, `Percent of Revenue from School Lunch`), by = "District Code") %>%
  left_join(special_education_revenue_summary %>% select(`District Code`, `Federal Special Education Revenue`, `Percent of Revenue from Special Education`), by = "District Code")%>%
  left_join(bilingual_revenue_summary %>% select(`District Code`, `Federal Bilingual Revenue`, `Percent of Revenue from Bilingual Funding`), by = "District Code")



## Import geographic data
michigan_district_geo <- read_excel("michigan_district_geo.xlsx", sheet = "Sheet1")

michigan_district_geo <- michigan_district_geo %>%
  mutate(LEAID = substr(LEAID, 3, nchar(LEAID))) %>%
  rename(`FIPSCode` = LEAID) 



## Import demographics data
michigan_district_demographics <- read_excel("michigan_district_demographics.xlsx", sheet = "state-wide demographics")

michigan_district_demographics <- michigan_district_demographics %>%
  rename_with(~ str_replace_all(., "_", " ") %>%
                str_to_title())

michigan_district_demographics <- michigan_district_demographics %>%
  filter(Buildingname == "All Buildings")



geo_selected_name <- michigan_district_geo %>%
  select(NAME, STREET, CITY, STATE, LAT, LON) %>%
  rename(
    STREET_alt = STREET,
    CITY_alt   = CITY,
    STATE_alt  = STATE,
    LAT_alt    = LAT,
    LON_alt    = LON
  )

district_revenue_analysis <- district_revenue_analysis %>%
  # Remove old location columns so we avoid .x/.y suffixes
  select(-any_of(c("STREET", "CITY", "STATE", "LAT", "LON"))) %>%
  left_join(
    michigan_district_geo %>% select(FIPSCode, STREET, CITY, STATE, LAT, LON),
    by = "FIPSCode"
  ) %>%
  left_join(
    geo_selected_name,
    by = c("District Name" = "NAME")
  ) %>%
  mutate(
    STREET = coalesce(STREET, STREET_alt),
    CITY   = coalesce(CITY,   CITY_alt),
    STATE  = coalesce(STATE,  STATE_alt),
    LAT    = coalesce(LAT,    LAT_alt),
    LON    = coalesce(LON,    LON_alt)
  ) %>%
  select(-STREET_alt, -CITY_alt, -STATE_alt, -LAT_alt, -LON_alt)



district_revenue_analysis <- district_revenue_analysis %>%
  select(-STREET, -CITY, -STATE)


district_revenue_analysis <- district_revenue_analysis %>%
  left_join(michigan_district_demographics %>%
              select(`Districtcode`, `Entitytype`, `Total Enrollment`, `Male Enrollment`, `Female Enrollment`, `American Indian Enrollment`, `Asian Enrollment`, 
                     `African American Enrollment`, `Hispanic Enrollment`, `Hawaiian Enrollment`, `White Enrollment`, `Two Or More Races Enrollment`, 
                     `Economic Disadvantaged Enrollment`, `Special Education Enrollment`, `English Language Learners Enrollment`), 
            by = c("District Code" = "Districtcode"))


district_revenue_analysis <- district_revenue_analysis %>%
  mutate(
    LAT  = coalesce(LAT, LAT.x, LAT.y),
    LON  = coalesce(LON, LON.x, LON.y),
    Entitytype = coalesce(Entitytype.y, Entitytype.x),
    `Total Enrollment` = coalesce(`Total Enrollment.y`, `Total Enrollment.x`),
    `Male Enrollment` = coalesce(`Male Enrollment.y`, `Male Enrollment.x`),
    `Female Enrollment` = coalesce(`Female Enrollment.y`, `Female Enrollment.x`),
    `American Indian Enrollment` = coalesce(`American Indian Enrollment.y`, `American Indian Enrollment.x`),
    `Asian Enrollment` = coalesce(`Asian Enrollment.y`, `Asian Enrollment.x`),
    `African American Enrollment` = coalesce(`African American Enrollment.y`, `African American Enrollment.x`),
    `Hispanic Enrollment` = coalesce(`Hispanic Enrollment.y`, `Hispanic Enrollment.x`),
    `Hawaiian Enrollment` = coalesce(`Hawaiian Enrollment.y`, `Hawaiian Enrollment.x`),
    `White Enrollment` = coalesce(`White Enrollment.y`, `White Enrollment.x`),
    `Two Or More Races Enrollment` = coalesce(`Two Or More Races Enrollment.y`, `Two Or More Races Enrollment.x`),
    `Economic Disadvantaged Enrollment` = coalesce(`Economic Disadvantaged Enrollment.y`, `Economic Disadvantaged Enrollment.x`),
    `Special Education Enrollment` = coalesce(`Special Education Enrollment.y`, `Special Education Enrollment.x`),
    `English Language Learners Enrollment` = coalesce(`English Language Learners Enrollment.y`, `English Language Learners Enrollment.x`)
  ) %>%
  select(
    -ends_with(".x"),
    -ends_with(".y")
  )


colnames(district_revenue_analysis)




## <- district_revenue_analysis %>%
##  mutate(across(ends_with("Enrollment"), as.numeric))


## Convert to long format for better use in Tableau

##district_revenue_long <- district_revenue_analysis %>%
##  select(`Fiscal Year`, `District Code`, FIPSCode, `District Name`, Entitytype, LAT, LON, 
##       starts_with("Total"), starts_with("Percent"), starts_with("Federal")) %>%
##pivot_longer(
##  cols = -c(`Fiscal Year`, `District Code`, FIPSCode, `District Name`, Entitytype, LAT, LON),
##  names_to = "Metric",
##  values_to = "Value"
##)


##district_enrollment_long <- district_revenue_analysis %>%
##select(`Fiscal Year`, `District Code`, FIPSCode, `District Name`, Entitytype, LAT, LON, 
##       ends_with("Enrollment")) %>%
##pivot_longer(
##  cols = -c(`Fiscal Year`, `District Code`, FIPSCode, `District Name`, Entitytype, LAT, LON),
##  names_to = "Enrollment Category",
##  values_to = "Enrollment Count"
##)



## Write summary to excel

library(openxlsx)

## write.xlsx(district_financial_summary, "michigan_school_districts_federal_funding_analysis.xlsx", overwrite = TRUE)
## write.xlsx(federal_revenue_summary, "district_total_fed_rev_summary.xlsx", overwrite = TRUE)
## write.xlsx(title_revenue_summary, "district_title_all_rev_summary.xlsx", overwrite = TRUE)
## write.xlsx(title_1_revenue_summary, "district_title1_rev_summary.xlsx", overwrite = TRUE)
## write.xlsx(school_lunch_revenue_summary, "district_school_lunch_rev_summary.xlsx", overwrite = TRUE)

write.xlsx(district_financial_expenditure_summary, file = "michigan_district_financial_expenditure_analysi.xlsx", overwrite = TRUE)
write.xlsx(federal_revenue_summary, file = "michigan_school_districts_federal_funding_analysis.xlsx", overwrite = TRUE)
write.xlsx(title_1_revenue_summary, file = "district_title_1_funding.xlsx", overwrite = TRUE)
write.xlsx(school_lunch_revenue_summary, file = "district_school_lunch_funding.xlsx", overwrite = TRUE)

write.xlsx(district_revenue_analysis, file = "updated_michigan_district_analysis.xlsx", overwrite = TRUE)



install.packages(c("tidyverse", "sf", "tigris", "ggplot2"))
library(tidyverse)
library(sf)
library(tigris)
library(ggplot2)


michigan_districts <- school_districts(state = "MI", year = 2023) %>%
  st_as_sf()


map_data <- michigan_districts %>%
  left_join(district_financial_summary, by = c("NAME" = "District Name"))



ggplot(map_data) +
  geom_sf(aes(fill = `Total Federal Revenue`), color = "black") +
  scale_fill_viridis_c(option = "plasma", na.value = "gray80") +
  theme_minimal() +
  labs(title = "Total Federal Revenue by Michigan School District",
       fill = "Federal Revenue ($)")


install.packages("ggmap")
library(ggmap)


register_google(key = "YOUR_GOOGLE_MAPS_API_KEY")  # Requires Google Maps API key
district_financial_summary <- district_financial_summary %>%
  mutate(geocode = map("District Name", ~ geocode(paste(.x, "Michigan")))) %>%
  unnest_wider(geocode)










## Import District Expenditures data

district_expenditures_1 <- read_excel("district_exp_a_k.xlsx")
district_expenditures_2 <- read_excel("district_exp_l_z.xlsx")


## Combine expenditures data into one data frame 

district_expenditures <- bind_rows(district_expenditures_1, district_expenditures_2)

## Group by District and total expenditures

district_expenditures_summary <- district_expenditures %>%
  group_by(`Fiscal Year`, `District Code`, `District Name`) %>%
  summarize(Amount = sum(Amount, na.rm=TRUE), .groups = "drop")

## Rename column names for consistency in order to merge df's

district_expenditures_summary <- district_expenditures_summary %>%
  rename(`Total Expenditure` = `Amount`)




## Merge summaries to compare total expenditures with total federal revenue

district_financial_expenditure_summary <- district_expenditures_summary %>%
  left_join(
    federal_revenue_summary %>% select(`Fiscal Year`, `District Code`, `District Name`, `Shape__Area`, `Shape__Length`, `Total Federal Revenue`), 
    by = c("Fiscal Year", "District Code", "District Name")) %>%
  select(`Fiscal Year`, `District Code`, `District Name`, `Shape__Area`, `Shape__Length`, `Total Expenditure`, `Total Federal Revenue`)


## Calculate the percentage of total expenses are made up of federal revenue

district_financial_expenditure_summary <- district_financial_expenditure_summary %>%
  mutate(`Percentage of Expenditures from Federal Revenue` = ifelse(`Total Expenditure` > 0, 
                                                                    (`Total Federal Revenue` / `Total Expenditure`), 
                                                                    NA))