# Load required packages
library(tidyverse)   # for data manipulation and ggplot2
library(readxl)      # for reading Excel files
library(scales)      # for percentage formatting
library(janitor)     # for cleaning column names
library(lubridate)   # for working with dates
library(treemapify)

# -------- Load and clean datasets -------- 
# 1) carTheftMap Cleaning
car_thefts_map <- readr::read_csv("carTheftsMap.csv", show_col_types = FALSE) %>%
  clean_names() %>% # standardize column names
  mutate(
    # convert year columns to numeric
    across(starts_with("count_car_thefts20"), ~ suppressWarnings(as.numeric(.))),
    percent_change2019to2022 = as.numeric(percent_change2019to2022)
  )
# 2) KiaHyundaiMilwaukee Cleaning 
kia_hyundai_milwaukee <- readr::read_csv("KiaHyundaiMilwaukeeData.csv",show_col_types = FALSE) %>%
  clean_names() %>% # standardize column names
  # create full date column from year and month
  mutate(date = as.Date(paste(year, month, "1"), format = "%Y %b %d")) # make month index

# 3) kiaHyundaiThefts Cleaning 
kia_hyundai_thefts <- readr::read_csv("kiaHyundaiThefts.csv",show_col_types = FALSE) %>%
  clean_names() %>% # standardize column names
  # create consistent date column
  mutate(date = as.Date(paste(year, month, "1"), format = "%Y %b %d"))

# 4) VICE Cleaning 
vice_raw <- read_excel("Motherboard VICE News Kia Hyundai Theft Data.xlsx",
                       .name_repair = "minimal")

# Define Helper function - VICE dataset (get one city)
get_vice_city <- function(vice_tbl, city_name, from = "2021-01-01", to = "2022-12-31") {
  nm <- names(vice_tbl)
  idx <- which(nm == city_name) # find city column index
  stopifnot(length(idx) == 1)   # city must exist
  
  vice_tbl %>%
    # select date, Kia thefts, total thefts, and percent columns for the city
    select(date = 1, kia = all_of(idx), all = all_of(idx + 1), pct = all_of(idx + 2)) %>%
    filter(!is.na(date)) %>%
    mutate(
      # ensure numeric columns are properly formatted
      across(c(kia, all, pct), ~ suppressWarnings(as.numeric(.))),
      date = as.Date(date)
    ) %>%
    filter(date >= as.Date(from), date <= as.Date(to)) %>%
    # drop any remaining NA values in key columns
    drop_na(kia, all)
}


# -------- Visuals -------- 
# Visual 1: Stacked Area Chart
# Kia/Hyundai vs Other over time
peer_cities <- c("Chicago", "Cleveland")

area_df <- kia_hyundai_thefts %>%
  filter(city %in% peer_cities) %>%
  transmute(city, date,
            kia = count_kia_hyundai_thefts,
            other = count_other_thefts) %>%
  pivot_longer(c(kia, other), names_to = "type", values_to = "count")

p_area <- ggplot(area_df, aes(date, count, fill = type)) +
  geom_area(alpha = 0.9) +
  facet_wrap(~ city, ncol = 2, scales = "free_y") +
  scale_fill_manual(values = c(kia = "#2E86AB", other = "#BDBDBD"),
                    labels = c("Kia/Hyundai", "Other")) +
  labs(title = "Monthly Vehicle Thefts: Kia/Hyundai vs Other (Selected Cities)",
       x = NULL, y = "Thefts", fill = NULL) +
  theme(legend.position = "top")

p_area

# Visual 2: Treemap
# PDs with the largest absolute change and % change
tm_df <- car_thefts_map %>%
  mutate(change_abs = count_car_thefts2022 - count_car_thefts2019) %>%
  drop_na(percent_change2019to2022, change_abs, geo_name) %>%
  slice_max(order_by = abs(change_abs), n = 24)

p_tree <- ggplot(tm_df,
                 aes(area = abs(change_abs),
                     fill = percent_change2019to2022,
                     label = paste0(geo_name, "\n",
                                    percent(percent_change2019to2022, accuracy = 1)))) +
  geom_treemap() +
  geom_treemap_text(colour = "white", place = "centre", grow = TRUE, reflow = TRUE) +
  scale_fill_gradient2(low = "#B22222", mid = "#F0F0F0", high = "#1B7837",
                       midpoint = 0, name = "% change\n2019->2022",
                       labels = percent_format(accuracy = 1)) +
  labs(title = "Big Movers in Vehicle Thefts by Agency (2019->2022)",
       subtitle = "Size = absolute change; Color = % change") +
  theme(legend.position = "right")

p_tree

# Visual 3: Donut 
# Aggregates Kia/Hyundai vs Other across the period.
vice_mke <- get_vice_city(vice_raw, "Milwaukee, WI", from = "2021-01-01", to = "2022-12-31") %>%
  summarise(kia = sum(kia, na.rm = TRUE),
            other = sum(all, na.rm = TRUE) - kia) %>%
  pivot_longer(everything(), names_to = "type", values_to = "n")

p_donut <- ggplot(vice_mke, aes(x = 2, y = n, fill = type)) +
  geom_col(width = 1) +
  coord_polar(theta = "y") +
  xlim(0.5, 2.5) +
  scale_fill_manual(values = c(kia = "#2E86AB", other = "#D9D9D9"),
                    labels = c("Kia/Hyundai", "Other")) +
  labs(title = "Milwaukee — Share of Kia/Hyundai Thefts (VICE 2021–2022)",
       fill = NULL) +
  theme_void(base_size = 11) +
  theme(legend.position = "bottom") +
  annotate("rect", xmin = 0.5, xmax = 1.5, ymin = -Inf, ymax = Inf,
           fill = "white", color = NA)

p_donut

# Visual 4: Stacked bars 
# Monthly counts stacked by type
mke_long <- kia_hyundai_milwaukee %>%
  transmute(date, Month = format(date, "%Y-%m"),
            kia = count_kia_hyundai_thefts,
            other = count_other_thefts) %>%
  pivot_longer(c(kia, other), names_to = "type", values_to = "count")

p_stack <- ggplot(mke_long, aes(Month, count, fill = type)) +
  geom_col() +
  scale_fill_manual(values = c(kia = "#2E86AB", other = "#BDBDBD"),
                    labels = c("Kia/Hyundai", "Other")) +
  labs(title = "Milwaukee — Monthly Thefts (Stacked by Type)",
       x = NULL, y = "Thefts", fill = NULL) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, size = 8),
        legend.position = "top")

p_stack

# Visual 5: Area Chart 
# Kia/Hyundai share (%) over time.
p_area_pct <- ggplot(kia_hyundai_milwaukee, aes(date, percent_kia_hyundai)) +
  geom_area(fill = "#2E86AB", alpha = 0.85) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(title = "Milwaukee — Kia/Hyundai Share of Thefts Over Time",
       x = NULL, y = "Share of total thefts") +
  theme()

p_area_pct

# Visual 6: Pie Chart
# Uses most recent month
latest_mke <- kia_hyundai_milwaukee %>%
  slice_max(date, n = 1) %>%
  transmute(kia = count_kia_hyundai_thefts,
            other = count_other_thefts) %>%
  pivot_longer(everything(), names_to = "type", values_to = "n")

p_pie <- ggplot(latest_mke, aes(x = "", y = n, fill = type)) +
  geom_col(width = 1) +
  coord_polar(theta = "y") +
  scale_fill_manual(values = c(kia = "#2E86AB", other = "#D9D9D9"),
                    labels = c("Kia/Hyundai", "Other")) +
  labs(title = "Milwaukee — Latest Month Split",
       fill = NULL) +
  theme_void(base_size = 11) +
  theme(legend.position = "bottom")

p_pie

# Save all visuals to working directory:
ggsave("A_stacked_area_cities.png", p_area, width = 9, height = 6, dpi = 300)
ggsave("B_treemap_agency_change.png", p_tree, width = 9, height = 6, dpi = 300)
ggsave("C_donut_mke_share.png", p_donut, width = 6, height = 6, dpi = 300)
ggsave("D_stacked_bars_mke.png", p_stack, width = 10, height = 5, dpi = 300)
ggsave("E_area_share_mke.png", p_area_pct, width = 9, height = 5, dpi = 300)
ggsave("F_pie_latest_mke.png", p_pie, width = 5, height = 5, dpi = 300)

