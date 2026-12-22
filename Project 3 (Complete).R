library(tidyverse)
library(janitor)


base_url <- paste0(
  "https://raw.githubusercontent.com/tomsca/data_sets/",
  "refs/heads/main/intro-to-ds/group_project_3_datasets/")

files <- c(
  "readings_a.csv", "readings_b.csv",
  "places.csv", "measures.csv",
  "readings_a_dictionary.csv", "readings_b_dictionary.csv",
  "places_dictionary.csv", "measures_dictionary.csv")
dir.create("gp3_data", showWarnings = FALSE)
for (f in files) {
  download.file(paste0(base_url, f),
                destfile = file.path("gp3_data", f),
                mode = "wb")}

readings_a    <- read_csv("gp3_data/readings_a.csv",          show_col_types = FALSE)
readings_b    <- read_csv("gp3_data/readings_b.csv",          show_col_types = FALSE)
places        <- read_csv("gp3_data/places.csv",              show_col_types = FALSE)
measures      <- read_csv("gp3_data/measures.csv",            show_col_types = FALSE)
places_dict   <- read_csv("gp3_data/places_dictionary.csv",   show_col_types = FALSE)
measures_dict <- read_csv("gp3_data/measures_dictionary.csv", show_col_types = FALSE)

glimpse(readings_a)
glimpse(readings_b)
glimpse(places)
glimpse(measures)
places_dict


# Data preparation

readings_stacked <- bind_rows(readings_a, readings_b) |>
  clean_names() |>
  distinct()

nrow(readings_a) + nrow(readings_b)   
nrow(readings_stacked)

# separate indicator and measure using Delim
readings_split <- readings_stacked |>
  separate_wider_delim(
    indicator_measure,
    delim = "::",
    names = c("indicator", "measure")
  ) |>
  mutate(across(c(indicator, measure), str_trim))

# Check the split
readings_split |> distinct(indicator) |> head(20)
readings_split |> distinct(measure)   |> head(20)

# left_join places + measures, drop rows with no place name
readings_joined <- readings_split |>
  left_join(places |> clean_names(),   by = c("geo_join_id", "geo_type")) |>
  left_join(measures |> clean_names(), by = "indicator_id") |>
  filter(!is.na(place_name))

nrow(readings_joined)


# keep UHF42 neighborhoods only (this is what removes the Borough and Citywide summary rows,
# and also the UHF34 and CD geography rows)
readings_uhf42 <- readings_joined |>
  filter(geo_type == "UHF42")

nrow(readings_uhf42)
readings_uhf42 |> distinct(geo_type)  


borough_colors <- c(
  "Bronx"         = "#E69F00",
  "Brooklyn"      = "#009E73",
  "Manhattan"     = "#0072B2",
  "Queens"        = "#D55E00",
  "Staten Island" = "#CC79A7"
)

# assign borough from UHF42 code using case_when()

readings_clean <- readings_uhf42 |>
  mutate(
    borough = case_when(
      between(geo_join_id, 101, 107) ~ "Bronx",
      between(geo_join_id, 201, 211) ~ "Brooklyn",
      between(geo_join_id, 301, 310) ~ "Manhattan",
      between(geo_join_id, 401, 410) ~ "Queens",
      between(geo_join_id, 501, 504) ~ "Staten Island",
      TRUE ~ NA_character_
    ))

# verification of Task 1 cleaning

nrow(readings_clean)

readings_clean |> filter(is.na(borough)) |> count(geo_join_id, place_name)

readings_clean |> distinct(borough, place_name) |> count(borough, name = "n_neighborhoods")

# V4 — confirm 2024 exists and covers both pollutants and all 3 PM2.5 measures
readings_clean |>
  filter(time_period == "2024",
         indicator %in% c("Fine particles (PM 2.5)", "Nitrogen dioxide (NO2)")) |>
  count(indicator, measure, sort = TRUE)


# Task 2 — Table 1: 2024 annual mean PM2.5 by borough

table_1 <- readings_clean |>
  filter(indicator   == "Fine particles (PM 2.5)",measure     == "Annual mean",
         time_period == "2024") |>group_by(borough) |>summarize(
           n_neighborhoods = n_distinct(place_name),
           median_pm25     = median(data_value, na.rm = TRUE),
           min_pm25        = min(data_value,    na.rm = TRUE),
           max_pm25        = max(data_value,    na.rm = TRUE),
           .groups = "drop") |> arrange(median_pm25)

table_1

# Borough order to be reused by Figure 1 AND Figure 2
borough_order <- table_1$borough
borough_order

write_csv(table_1, "gp3_data/table_1.csv")



# Figure 1: 2024 PM2.5 summer & winter means by borough
# Boroughs ordered by median annual mean from Table 1 (reorder)

fig_1_data <- readings_clean |>
  filter(
    indicator   == "Fine particles (PM 2.5)",
    measure     %in% c("Summer mean", "Winter mean"),
    time_period == "2024"
  ) |>
  left_join(
    table_1 |> select(borough, median_pm25),
    by = "borough"
  ) |>
  mutate(
    borough = reorder(borough, median_pm25)   # ← literally calls reorder()
  )

figure_1 <- ggplot(fig_1_data,
                   aes(x = borough, y = data_value, fill = borough)) +
  geom_boxplot(alpha = 0.85) +
  facet_wrap(~ measure) +                        # one panel per season
  scale_fill_manual(values = borough_colors) +
  scale_y_continuous(limits = c(0, NA)) +        # y-axis includes 0
  theme_minimal() +
  labs(
    title    = "Seasonal PM2.5 means by borough, 2024",
    subtitle = "Boxes summarize UHF42 neighborhoods within each borough",
    x        = "Borough (ordered by median annual mean PM2.5)",
    y        = "PM2.5 concentration (\u00b5g/m\u00b3)",
    fill     = "Borough"
  ) +
  theme(
    axis.text.x     = element_text(angle = 30, hjust = 1),
    legend.position = "bottom",
    plot.title      = element_text(face = "bold")
  )

figure_1



# Figure 2. Scatterplot with facet_grid()
pm25_2024 <- readings_clean |>
  filter(
    indicator == "Fine particles (PM 2.5)",
    measure %in% c("Summer mean", "Winter mean"),
    time_period == "2024"
  ) |>
  select(geo_join_id, place_name, borough, measure, time_period, pm25 = data_value)

no2_2024 <- readings_clean |>
  filter(
    indicator == "Nitrogen dioxide (NO2)",
    measure %in% c("Summer mean", "Winter mean"),
    time_period == "2024"
  ) |>
  select(geo_join_id, measure, time_period, no2 = data_value)


fig_2_data <- pm25_2024 |>
  left_join(no2_2024, by = c("geo_join_id", "measure", "time_period")) |>
  left_join(table_1 |> select(borough, median_pm25), by = "borough") |>
  mutate(
    borough = reorder(borough, median_pm25)
  )

nrow(fig_2_data)
fig_2_data |> count(borough, measure)

figure_2 <- ggplot(fig_2_data,
                   aes(x = pm25, y = no2, color = borough)) +
  geom_point(size = 2.2, alpha = 0.85) +
  facet_grid(measure ~ borough) +
  scale_color_manual(values = borough_colors) +
  scale_x_continuous(limits = c(0, NA)) +
  scale_y_continuous(limits = c(0, NA)) +
  theme_minimal() +
  labs(
    title = "Relationship between seasonal PM2.5 and NO2 across NYC neighborhoods, 2024",
    subtitle = "Each point represents one UHF42 neighborhood; boroughs ordered by median annual PM2.5",
    x = "Fine particles, PM2.5 (\u00b5g/m\u00b3)",
    y = "Nitrogen dioxide, NO2 (ppb)",
    color = "Borough"
  ) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )

figure_2
