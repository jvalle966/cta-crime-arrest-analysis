# 03 - Exploratory Analysis

library(tidyverse)
library(lubridate)

#load cleaned dataset
cta_crimes <- readRDS("data/cleaned/cta_crimes_clean.rds")

#inspect dataset
glimpse(cta_crimes)
dim(cta_crimes)

# get descriptive stats
overall_summary <- cta_crimes %>%
  summarise(
    total_crimes = n(),
    total_arrests = sum(arrest_binary),
    no_arrest = sum(arrest_binary == 0),
    arrest_rate = round(mean(arrest_binary) * 100, 2),
    unique_crime_types = n_distinct(primary_type),
    unique_districts = n_distinct(district, na.rm = TRUE),
    unique_community_areas = n_distinct(community_area, na.rm = TRUE)
  )

View(overall_summary)

# check community area values (after having to recode)
cta_crimes %>%
  filter(!is.na(community_area),
         !community_area %in% as.character(1:77)) %>%
  count(community_area)

# arrest outcomes by transit location
# Arrest outcomes by transit location

location_summary <- cta_crimes %>%
  group_by(transit_location) %>%
  summarise(
    total_crimes = n(),
    total_arrests = sum(arrest_binary),
    no_arrest = sum(arrest_binary == 0),
    arrest_rate = round(mean(arrest_binary) * 100, 2)
  ) %>%
  arrange(desc(arrest_rate))

View(location_summary)

# arrest outcomes by mode
mode_summary <- cta_crimes %>%
  group_by(transit_mode) %>%
  summarise(
    total_crimes = n(),
    total_arrests = sum(arrest_binary),
    no_arrest = sum(arrest_binary == 0),
    arrest_rate = round(mean(arrest_binary) * 100, 2)
  )

View(mode_summary)

# visualize arrest rates by location and mode
location_visual <- ggplot(location_summary,
       aes(x = reorder(transit_location, arrest_rate),
           y = arrest_rate)) +
  geom_col(fill = "steelblue") +
  geom_hline(
    yintercept = overall_summary$arrest_rate,
    linetype = "dashed"
  ) +
  coord_flip() +
  labs(
    title = "Arrest Rates by CTA Transit Location",
    subtitle = "Reported crimes, 2021–2025",
    x = "Transit Location",
    y = "Arrest Rate (%)",
    caption = "Source: Chicago Police Department Crime Data"
  ) +
  theme_minimal()

location_visual

mode_visual <- ggplot(mode_summary,
       aes(x = transit_mode, y = arrest_rate)) +
  geom_col(fill = "steelblue", width = 0.5) +
  geom_hline(
    yintercept = overall_summary$arrest_rate,
    linetype = "dashed"
  ) +
  labs(
    title = "Arrest Rates by CTA Transit Mode",
    subtitle = "Reported crimes, 2021–2025",
    x = "Transit Mode",
    y = "Arrest Rate (%)",
    caption = "Source: Chicago Police Department Crime Data"
  ) +
  theme_minimal()

mode_visual

# arrest outcomes by crime category
crime_summary <- cta_crimes %>%
  group_by(primary_type) %>%
  summarise(
    total_crimes = n(),
    total_arrests = sum(arrest_binary),
    no_arrest = sum(arrest_binary == 0),
    arrest_rate = round(mean(arrest_binary) * 100, 2)
  ) %>%
  arrange(desc(arrest_rate))

View(crime_summary)

# Identify crime categories with at least 100 reported crimes
crime_summary_filtered <- crime_summary %>%
  filter(total_crimes >= 100)

# produce visualization of arrest rates by crime category

crime_visual <- ggplot(crime_summary_filtered,
                     aes(x = reorder(primary_type, arrest_rate),
                         y = arrest_rate)) +
  geom_col(fill = "steelblue") +
  geom_text(
    aes(label = paste0(arrest_rate, "%")),
    hjust = -0.2
  ) +
  geom_hline(
    yintercept = overall_summary$arrest_rate,
    linetype = "dashed"
  ) +
  coord_flip() +
  ylim(0, 110) +
  labs(
    title = "Arrest Rates by Crime Category",
    subtitle = "2021–2025 | Categories with at least 100 reported crimes",
    x = "Crime Category",
    y = "Arrest Rate (%)",
    caption = "Source: CPD Crime Data | Dashed line: overall arrest rate (23.73%)"
  ) +
  theme_minimal()

view(crime_summary_filtered)
crime_visual

# arrange arrest outcomes by year

year_summary <- cta_crimes %>%
  group_by(year) %>%
  summarise(
    total_crimes = n(),
    total_arrests = sum(arrest_binary),
    no_arrest = sum(arrest_binary == 0),
    arrest_rate = round(mean(arrest_binary) * 100, 2)
  ) %>%
  arrange(year)

View(year_summary)

#visualize annual arrest rates
# Visualize annual arrest rates

year_plot <- ggplot(year_summary,
                    aes(x = as.numeric(year), y = arrest_rate)) +
  geom_line(color = "steelblue") +
  geom_point(color = "steelblue") +
  geom_text(
    aes(label = paste0(arrest_rate, "%")),
    vjust = -1
  ) +
  geom_hline(
    yintercept = overall_summary$arrest_rate,
    linetype = "dashed"
  ) +
  labs(
    title = "Annual Arrest Rates on CTA",
    subtitle = "2021–2025 | Dashed line: overall arrest rate",
    x = "Year",
    y = "Arrest Rate (%)",
    caption = "Source: Chicago Police Department Crime Data"
  ) +
  theme_minimal()

year_plot

# arrest outcomes by community area
community_summary <- cta_crimes %>%
  filter(!is.na(community_area)) %>%
  group_by(community_area) %>%
  summarise(
    total_crimes = n(),
    total_arrests = sum(arrest_binary),
    no_arrest = sum(arrest_binary == 0),
    arrest_rate = round(mean(arrest_binary) * 100, 2)
  ) %>%
  arrange(desc(total_crimes))

View(community_summary)

# examine distribution of reported crimes across communities
summary(community_summary$total_crimes)

# community areas with the most reported crimes
head(community_summary, 10)

# Create figures directory if it does not exist

if (!dir.exists("figures")) {
  dir.create("figures")
}

# Save exploratory analysis visualizations
ggsave(
  "figures/arrest_rate_by_location.png",
  plot = location_visual,
  width = 10,
  height = 6,
  dpi = 300
)

ggsave(
  "figures/arrest_rate_by_mode.png",
  plot = mode_visual,
  width = 10,
  height = 6,
  dpi = 300
)

ggsave(
  "figures/arrest_rate_by_crime.png",
  plot = crime_plot,
  width = 12,
  height = 8,
  dpi = 300
)

ggsave(
  "figures/arrest_rate_by_year.png",
  plot = year_plot,
  width = 10,
  height = 6,
  dpi = 300
)


