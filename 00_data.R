# =========================================================================
# CUNY-Nauts — shared data script
# Every SQ file starts with: source("00_data.R")
# Creates: IPEDS (2015–2024, all US institutions), CUNY_IPEDS, CUNY_NYOD
# =========================================================================

library(tidyverse)
library(glue)
library(janitor)
options(timeout = 600)   # allow up to 10 minutes per file (default is 60 seconds)

dir.create("data/ipeds", recursive = TRUE, showWarnings = FALSE)
dir.create("data/nyod",  recursive = TRUE, showWarnings = FALSE)

# Manually downloaded files (committed in data_manual/) -> data/ipeds/
file.copy(list.files("data_manual", pattern = "\\.zip$", full.names = TRUE),
          "data/ipeds", overwrite = FALSE)

# -------------------------------------------------------------------------
# SOURCE 1: IPEDS Fall Enrollment (EF A) + Institutional Directory (HD)
# Download logic adapted from STA 9750 Mini-Project #01 (M. Weylandt)
# -------------------------------------------------------------------------
get_ipeds_enrollment <- function(start_year = 2015, end_year = 2024){
  
  data_dir <- file.path("data", "ipeds")
  
  # Download once; on failure delete the partial file and stop with a clear message
  fetch <- function(url, dest){
    if(!file.exists(dest)){
      message(glue("Downloading {basename(dest)} ..."))
      ok <- tryCatch({
        download.file(url, destfile = dest, quiet = TRUE, mode = "wb")
        TRUE
      }, error = function(e) FALSE)
      if(!ok || file.size(dest) == 0){
        if(file.exists(dest)) file.remove(dest)
        stop(glue("Could not download {basename(dest)}. Download it manually ",
                  "from the IPEDS Data Files page and save it in data_manual/ ",
                  "as {basename(dest)}"))
      }
    }
  }
  
  YEARS <- seq(start_year, end_year)
  
  EFA_ALL <- map(YEARS, function(yy){
    ef_file <- file.path(data_dir, glue("ef{yy}a.csv.zip"))
    fetch(glue("https://nces.ed.gov/ipeds/datacenter/data/EF{yy}A.zip"), ef_file)
    
    zip_files <- unzip(ef_file, list = TRUE)$Name
    csv_name  <- if (any(grepl("_rv", zip_files))) zip_files[grepl("_rv", zip_files)][1] else zip_files[1]
    read_csv(unz(ef_file, csv_name), show_col_types = FALSE) |>
      mutate(year = yy,
             enrollment_m_aian = EFAIANM, enrollment_f_aian = EFAIANW,
             enrollment_m_asia = EFASIAM, enrollment_f_asia = EFASIAW,
             enrollment_m_bkaa = EFBKAAM, enrollment_f_bkaa = EFBKAAW,
             enrollment_m_hisp = EFHISPM, enrollment_f_hisp = EFHISPW,
             enrollment_m_nhpi = EFNHPIM, enrollment_f_nhpi = EFNHPIW,
             enrollment_m_whit = EFWHITM, enrollment_f_whit = EFWHITW,
             enrollment_m_2mor = EF2MORM, enrollment_f_2mor = EF2MORW,
             enrollment_m_unkn = EFUNKNM, enrollment_f_unkn = EFUNKNW,
             enrollment_m_nral = EFNRALM, enrollment_f_nral = EFNRALW) |>
      filter((EFALEVEL %in% c(2, 12)) | (LINE %in% c(1, 15))) |>
      mutate(level = case_when(
        EFALEVEL == 2  ~ "all undergrad",
        EFALEVEL == 12 ~ "all graduate",
        LINE %in% c(1, 15) ~ "first year undergrad")) |>
      select(institution_id = UNITID, year, level, starts_with("enrollment_")) |>
      group_by(institution_id, year, level) |>
      summarize(across(starts_with("enrollment_"), sum), .groups = "drop")
  }) |> bind_rows()
  
  DESC_ALL <- map(YEARS, function(yy){
    hd_file <- file.path(data_dir, glue("hd{yy}.csv.zip"))
    fetch(glue("https://nces.ed.gov/ipeds/datacenter/data/HD{yy}.zip"), hd_file)
    
    suppressWarnings(
      read_csv(hd_file, show_col_types = FALSE,
               locale = locale(encoding = if_else(yy >= 2024, "utf-8", "windows-1252"))) |>
        select(institution_id = UNITID,
               institution_name = INSTNM,
               state = STABBR) |>
        mutate(year = yy)
    )
  }) |> bind_rows()
  
  inner_join(EFA_ALL, DESC_ALL, join_by(institution_id, year))
}

IPEDS <- get_ipeds_enrollment(start_year = 2015, end_year = 2024)

# CUNY subset (excludes the System Office, which has no students).
# NOTE: in IPEDS, School of Medicine is counted inside City College, and
# SPS, SLU, Journalism and Public Health inside the Graduate Center.
CUNY_IPEDS <- IPEDS |>
  filter(str_detect(institution_name, "CUNY"),
         institution_name != "CUNY System Office") |>
  mutate(total = rowSums(across(starts_with("enrollment_"))),
         sector = case_when(
           str_detect(institution_name, "Community College") ~ "Community",
           str_detect(institution_name, "Graduate School|School of Law") ~ "Graduate/Professional",
           TRUE ~ "Senior"))

# -------------------------------------------------------------------------
# SOURCE 2: NY Open Data — CUNY Enrollment Trends by College (CUNY OIRA)
# https://data.ny.gov/d/487n-fp4r
# -------------------------------------------------------------------------
nyod_file <- "data/nyod/cuny_enrollment_nyod.csv"
if (!file.exists(nyod_file)) {
  download.file("https://data.ny.gov/api/views/487n-fp4r/rows.csv?accessType=DOWNLOAD",
                destfile = nyod_file, mode = "wb")
}

CUNY_NYOD <- read_csv(nyod_file, show_col_types = FALSE) |>
  clean_names() |>
  mutate(year = as.integer(str_extract(fall_term, "\\d{4}"))) |>  # fixes "Fall"/"FALL"
  filter(year >= 2015)
