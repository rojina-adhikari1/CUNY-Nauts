# CUNY-Nauts — shared data script. Every SQ file starts with source("00_data.R")
library(tidyverse)
library(glue)
library(janitor)

dir.create("data/ipeds", recursive = TRUE, showWarnings = FALSE)
dir.create("data/nyod",  recursive = TRUE, showWarnings = FALSE)

# Copy manually downloaded files (committed in data_manual/) into data/ipeds/
file.copy(list.files("data_manual", pattern = "\\.zip$", full.names = TRUE),
          "data/ipeds", overwrite = FALSE)

# ---- SOURCE 1: IPEDS (adapted from STA 9750 MP#01) ----
# Paste get_ipeds_enrollment() function here

# IPEDS <- get_ipeds_enrollment(start_year = 2015, end_year = 2024)

# ---- SOURCE 2: NY Open Data — CUNY Enrollment Trends by College ----
nyod_file <- "data/nyod/cuny_enrollment_nyod.csv"
if (!file.exists(nyod_file)) {
  download.file("https://data.ny.gov/api/views/487n-fp4r/rows.csv?accessType=DOWNLOAD",
                destfile = nyod_file, mode = "wb")
}
CUNY_NYOD <- read_csv(nyod_file, show_col_types = FALSE) |>
  clean_names() |>
  mutate(year = as.integer(str_extract(fall_term, "\\d{4}"))) |>
  filter(year >= 2015)
