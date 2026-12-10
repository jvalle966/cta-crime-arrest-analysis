# 02 - Data Cleaning

library(tidyverse)
library(lubridate)
library(janitor)

# Load raw dataset
cta_crimes <- readRDS("data/raw/cta_crimes_raw.rds")

# inspect 
glimpse(cta_crimes)
dim(cta_crimes)

#check for missing values and duplicates
missing_values <- cta_crimes %>% 
  summarise(across(everything(), ~sum(is.na(.)))) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "missing"
  ) %>%
  mutate(
    percent_missing = round(missing / nrow(cta_crimes) * 100, 2)
  ) %>%
  arrange(desc(missing))

View(missing_values)

sum(duplicated(cta_crimes$id))
sum(duplicated(cta_crimes$case_number))

#examine frequency of crime categories
crime_types <- cta_crimes %>%
  count(primary_type, sort = TRUE)

View(crime_types)

# narrow observation down to passengar-facing locations
cta_crimes_clean <- cta_crimes %>%
  filter(location_description %in% c(
    "CTA TRAIN",
    'CTA "L" TRAIN',
    "CTA BUS",
    "CTA PLATFORM",
    'CTA "L" PLATFORM',
    "CTA STATION",
    "CTA SUBWAY STATION",
    "CTA BUS STOP"
  ))

#verify number of retained and excluded records
nrow(cta_crimes_clean)
nrow(cta_crimes) - nrow(cta_crimes_clean)

# standardize transit location classifications
cta_crimes_clean <- cta_crimes_clean %>%
  mutate(
    transit_location = case_when(
      location_description %in% c(
        "CTA TRAIN", 'CTA "L" TRAIN'
      ) ~ "Train",
      
      location_description == "CTA BUS" ~ "Bus",
      
      location_description %in% c(
        "CTA PLATFORM", 'CTA "L" PLATFORM'
      ) ~ "Platform",
      
      location_description %in% c(
        "CTA STATION", "CTA SUBWAY STATION"
      ) ~ "Station",
      
      location_description == "CTA BUS STOP" ~ "Bus Stop",
      
      TRUE ~ NA_character_
    )
  )

# create transit mode variable
cta_crimes_clean <- cta_crimes_clean %>%
  mutate(
    transit_mode = case_when(
      transit_location %in% c("Bus", "Bus Stop") ~ "Bus",
      transit_location %in% c(
        "Train", "Platform", "Station"
      ) ~ "Rail",
      TRUE ~ NA_character_
    )
  )

# check standardized location categories
cta_crimes_clean %>%
  count(transit_location, sort = TRUE)

# check transit mode categories
cta_crimes_clean %>%
  count(transit_mode)

# check for missing classifications
sum(is.na(cta_crimes_clean$transit_location))
sum(is.na(cta_crimes_clean$transit_mode))

cta_crimes_clean <- cta_crimes_clean %>% # convert variable data types
  mutate(
    date = ymd_hms(date, tz = "America/Chicago"),
    year = as.integer(year),
    latitude = as.numeric(latitude),
    longitude = as.numeric(longitude),
    district = as.factor(district),
    community_area = as.factor(community_area),
    primary_type = as.factor(primary_type),
    transit_location = as.factor(transit_location),
    transit_mode = as.factor(transit_mode)
  )
# above step necessary because police districts and community areas are identifiers and not numerical measures

# create temporal variables
cta_crimes_clean <- cta_crimes_clean %>%
  mutate(
    month = month(date, label = TRUE),
    day_of_week = wday(date, label = TRUE),
    hour = hour(date),
    weekend = if_else(
      wday(date) %in% c(1, 7),
      "Weekend",
      "Weekday"
    )
  )
#create time of day categories 
# Create time-of-day categories
cta_crimes_clean <- cta_crimes_clean %>%
  mutate(
    time_of_day = case_when(
      hour >= 0 & hour < 6 ~ "Overnight",
      hour >= 6 & hour < 12 ~ "Morning",
      hour >= 12 & hour < 18 ~ "Afternoon",
      hour >= 18 & hour < 24 ~ "Evening",
      TRUE ~ NA_character_
    )
  )

# verify temporal classifications and check for missing date and time classifications
cta_crimes_clean %>%
  count(time_of_day)
cta_crimes_clean %>%
  count(day_of_week)
cta_crimes_clean %>%
  count(weekend)

sum(is.na(cta_crimes_clean$date))
sum(is.na(cta_crimes_clean$time_of_day))

# create binary arrest outcome varaible
cta_crimes_clean <- cta_crimes_clean %>%
  mutate(
    arrest_binary = if_else(arrest == TRUE, 1L, 0L)
  )

# Examine cleaned arrest outcome distribution
cta_crimes_clean %>%
  count(arrest_binary) %>%
  mutate(
    percentage = round(n / sum(n) * 100, 2)
  )

# remove redundant nested location column
cta_crimes_clean <- cta_crimes_clean %>%
  select(-location)

#check final dataset dimensions and structure
dim(cta_crimes_clean)
glimpse(cta_crimes_clean)

# Recode invalid community area values as missing
cta_crimes_clean <- cta_crimes_clean %>%
  mutate(
    community_area = na_if(community_area, "0")
  )

# Verify community area correction
sum(is.na(cta_crimes_clean$community_area))
n_distinct(cta_crimes_clean$community_area, na.rm = TRUE)

# Final missing value assessment
final_missing <- cta_crimes_clean %>%
  summarise(across(everything(), ~sum(is.na(.)))) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "missing"
  ) %>%
  mutate(
    percent_missing = round(missing / nrow(cta_crimes_clean) * 100, 2)
  ) %>%
  arrange(desc(missing))

View(final_missing)

# Check for duplicate records
sum(duplicated(cta_crimes_clean$id))

# Verify binary outcome
unique(cta_crimes_clean$arrest_binary)

# Verify study period
range(cta_crimes_clean$year)

# Verify that parsed dates match reported years
sum(year(cta_crimes_clean$date) != cta_crimes_clean$year,
    na.rm = TRUE)

# save cleaned dataset
saveRDS(
  cta_crimes_clean,
  "data/cleaned/cta_crimes_clean.rds"
)


