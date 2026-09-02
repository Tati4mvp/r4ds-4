#
#
#
#
#
#
#
#
#| message: false
library(tidyverse)
library(arrow)
library(lubridate)
#
#
#
#| message: false
arrow::read_parquet("data/daily_prices.parquet", as_data_frame = FALSE) |>
  schema()
#
#
#
#| message: false
prices <- arrow::read_parquet("data/daily_prices.parquet")
metadata <- arrow::read_parquet("data/coin_metadata.parquet")
categories <- arrow::read_parquet("data/categories.parquet")

metadata <- metadata |>
  mutate(
    launch_date_parsed = case_when(
      str_detect(launch_date, "-") ~ as.Date(ymd(launch_date)),
      TRUE ~ as.Date(mdy(launch_date))
    )
  )

metadata |>
  select(coin_id, coin_name, launch_date, launch_date_parsed) |>
  arrange(launch_date_parsed)
#
#
#
#| message: false
prices |>
  left_join(metadata, by = "coin_id") |>
  left_join(
    categories |>
      rename(category_description = description),
    by = "category_id"
  ) |>
  mutate(date = as.Date(date_raw)) |>
  slice_head(n = 5) |>
  print()
#
#
#
#| message: false
prices |>
  mutate(date = as.Date(date_raw)) |>
  summarise(min_date = min(date, na.rm = TRUE), max_date = max(date, na.rm = TRUE))
#
#
#
#| message: false
prices |>
  mutate(market_cap_billions = market_cap_usd / 1e9) |>
  group_by(coin_id) |>
  mutate(median_cap = median(market_cap_billions, na.rm = TRUE)) |>
  ungroup() |>
  mutate(coin_id = fct_reorder(coin_id, median_cap)) |>
  ggplot(aes(x = coin_id, y = market_cap_billions)) +
  geom_boxplot(width = 0.6, outlier.alpha = 0.35) +
  scale_y_log10(labels = scales::label_comma()) +
  labs(
    x = "Coin",
    y = "Market cap (USD billions)",
    title = "Market cap distribution by coin"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
#
#
#
#
