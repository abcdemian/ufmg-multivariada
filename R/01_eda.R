# Data Cleaning & Exploratory Data Analysis (EDA)
library(here)
library(tidyverse)
library(janitor)

here::i_am("R/01_eda.R")

raw_file <- here("data", "raw", "CC GENERAL.csv")

if (!file.exists(raw_file)) {
  source(here("R", "00_download_data.R"))
}

# Load raw data and standardize column names
df <- read_csv(raw_file, show_col_types = FALSE) |>
  clean_names() |>
  mutate(cust_id = as.character(cust_id))

# Quick overview
glimpse(df)

# Missing values per column
df |>
  summarise(across(everything(), \(x) sum(is.na(x)))) |>
  pivot_longer(everything(), names_to = "variable", values_to = "n_missing") |>
  filter(n_missing > 0) |>
  arrange(desc(n_missing)) |>
  print()
