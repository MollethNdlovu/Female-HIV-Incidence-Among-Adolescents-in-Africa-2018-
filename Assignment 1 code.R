# Load libraries
library(ggplot2)
library(dplyr)
library(readr)
library(janitor)

# Import dataset
setwd("C:/Users/molle/Downloads/Visualizing African Societies")
data <- read_csv("Jan 2021 Data - Viz5 Gender Inequality and HIVAIDS.csv") %>%
  clean_names()

# Filter for 2018, Age 10-19, Female incidence
female_2018 <- data %>%
  filter(year == 2018, age == "Age 10-19", sex == "Female") %>%
  select(
    country,
    region = unicef_region,
    incidence_rate = estimated_incidence_rate_of_new_hiv_infection_per_1_000_uninfected_population
  )

# Ensure unique rows, order from highest to lowest, and fix factor levels
female_2018 <- female_2018 %>%
  distinct(country, .keep_all = TRUE) %>%
  arrange(desc(incidence_rate)) %>%
  mutate(country = factor(country, levels = rev(unique(country))))

# Plot bar chart (top 20 countries)
ggplot(head(female_2018, 20), aes(x = country, y = incidence_rate, fill = region)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Top 20 African Countries by Female HIV Incidence (Ages 10–19, 2018)",
    x = NULL,
    y = "Female HIV Incidence (per 1,000 uninfected population)",
    fill = "UNICEF Region",
    caption = "Data source: UNICEF / UNAIDS (2021)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.y = element_text(size = 9)
  )

# Save chart
ggsave("HIV_female_incidence_bar_chart_2018.png", width = 9, height = 7)


