
# 01 - Data Acquisition

library(httr)
library(jsonlite)
library(tidyverse)
url <- "https://data.cityofchicago.org/resource/ijzp-q8t2.json"
# Test API connection

response <- GET(
  url,
  query = list("$limit" = 5)
)

status_code(response)

sample_crimes <- fromJSON( # Convert JSON response into a dataframe
  content(response, as = "text", encoding = "UTF-8")
)

# Inspect sample data
View(sample_crimes)

location_response <- GET( # Identify CTA-related location classifications
  url,
  query = list(
    "$select" = "location_description, count(*) AS total",
    "$where" = "location_description LIKE 'CTA%' AND year BETWEEN 2021 AND 2025",
    "$group" = "location_description",
    "$order" = "total DESC",
    "$limit" = 1000
  )
)

stop_for_status(location_response)

cta_locations <- fromJSON( # Convert API response into a dataframe
  content(location_response, as = "text", encoding = "UTF-8")
)

cta_locations <- cta_locations %>%
  mutate(total = as.numeric(total))

View(cta_locations)

# count total CTA-related crime records
sum(cta_locations$total)

arrest_response <- GET( # Examine arrest outcome distribution
  url,
  query = list(
    "$select" = "arrest, count(*) AS total",
    "$where" = "location_description LIKE 'CTA%' AND year BETWEEN 2021 AND 2025",
    "$group" = "arrest"
  )
)

stop_for_status(arrest_response)

# Convert response and calculate percentages
arrest_distribution <- fromJSON(
  content(arrest_response, as = "text", encoding = "UTF-8")
)

arrest_distribution <- arrest_distribution %>%
  mutate(
    total = as.numeric(total),
    percentage = round(total / sum(total) * 100, 2)
  )

View(arrest_distribution)

crime_response <- GET( # Retrieve all CTA-related crime records from 2021-2025
  url,
  query = list(
    "$where" = "location_description LIKE 'CTA%' AND year BETWEEN 2021 AND 2025",
    "$limit" = 50000,
    "$order" = "id ASC"
  )
)

stop_for_status(crime_response)

# Convert JSON response into a dataframe

cta_crimes_raw <- fromJSON(
  content(crime_response, as = "text", encoding = "UTF-8")
)

# Examine dataset dimensions
dim(cta_crimes_raw)

# Examine variable names
names(cta_crimes_raw)

# Examine data structure
glimpse(cta_crimes_raw)

# View dataset
View(cta_crimes_raw)


nrow(cta_crimes_raw) # Verify that all expected records were retrieved
nrow(cta_crimes_raw) == sum(arrest_distribution$total)

saveRDS(cta_crimes_raw, "data/raw/cta_crimes_raw.rds") #save original dataset and verify that it was sucessful
file.exists("data/raw/cta_crimes_raw.rds")

