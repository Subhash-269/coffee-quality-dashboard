# prep_coffee.R — clean the CQI coffee quality data for the Shiny dashboard
# Source: Volpatto (2019), Coffee Quality database from CQI, Kaggle.
# Run from the repo root:  Rscript pipeline/prep_coffee.R
# Needs data/raw/merged_data_cleaned.csv from the Kaggle dataset (see README).

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
})

raw <- read_csv("data/raw/merged_data_cleaned.csv", show_col_types = FALSE,
                name_repair = "unique_quiet")

coffee <- raw |>
  # Arabica only: Robusta (n = 28) is cupped on a different protocol
  filter(Species == "Arabica", Total.Cup.Points > 0) |>
  transmute(
    country   = Country.of.Origin,
    region    = Region,
    variety   = Variety,
    process   = Processing.Method,
    year      = as.integer(str_extract(Grading.Date, "\\d{4}$")),
    altitude  = altitude_mean_meters,
    aroma     = Aroma,
    flavor    = Flavor,
    aftertaste = Aftertaste,
    acidity   = Acidity,
    body      = Body,
    balance   = Balance,
    total     = Total.Cup.Points
  ) |>
  mutate(
    country = case_when(
      country == "United States (Hawaii)"       ~ "Hawaii (US)",
      country == "Tanzania, United Republic Of" ~ "Tanzania",
      country == "Cote d?Ivoire"                ~ "Côte d'Ivoire",
      TRUE ~ country
    ),
    process = case_when(
      is.na(process)                        ~ "Not reported",
      process == "Washed / Wet"             ~ "Washed",
      process == "Natural / Dry"            ~ "Natural",
      process == "Semi-washed / Semi-pulped" ~ "Semi-washed",
      process == "Pulped natural / honey"   ~ "Honey",
      TRUE ~ "Other"
    ),
    # Implausible altitudes (data-entry errors, e.g. 190,164 m) set to NA
    altitude = if_else(altitude >= 200 & altitude <= 3000, altitude, NA_real_)
  ) |>
  filter(!is.na(country))

write_csv(coffee, "app/data/coffee_clean.csv")
cat("Rows:", nrow(coffee), "| countries:", n_distinct(coffee$country),
    "| altitude NA:", sum(is.na(coffee$altitude)), "\n")
