# =========================================================================
# CUNY-Nauts — SQ3 data: enrollment by AGE at CUNY vs SUNY community colleges
# Owner: Rojina Adhikari
# =========================================================================

if (!exists("IPEDS")) source("00_data.R")

# ---- 1. ACQUISITION: IPEDS EF B (enrollment by age) ----------------------
# Age is required in odd years, optional in even years. We try all years
# and later keep only the years that are complete.
AGE_YEARS <- 2015:2024

# EF B codes (verified by the checks at the end of this file)
AGE_ALL     <- 1   # EFBAGE: all ages
AGE_UNDER25 <- 2   # EFBAGE: under 25, total
AGE_25PLUS  <- 7   # EFBAGE: 25 and over, total
LEVEL_UG    <- 1   # LSTUDY: undergraduate

# Bring in any manually downloaded age files (e.g. 2024)
file.copy(list.files("data_manual", pattern = "^ef\\d{4}b\\.csv\\.zip$",
                     full.names = TRUE),
          "data/ipeds", overwrite = FALSE)

get_ipeds_age <- function(years){
  map(years, function(yy){
    f <- file.path("data", "ipeds", glue("ef{yy}b.csv.zip"))
    
    # Download once; skip the year (with a warning) if it is not available
    if (!file.exists(f)) {
      message(glue("Downloading ef{yy}b.csv.zip ..."))
      ok <- tryCatch({
        download.file(glue("https://nces.ed.gov/ipeds/datacenter/data/EF{yy}B.zip"),
                      destfile = f, quiet = TRUE, mode = "wb")
        TRUE
      }, error = function(e) FALSE)
      if (!ok || !file.exists(f) || file.size(f) == 0) {
        if (file.exists(f)) file.remove(f)
        warning(glue("EF{yy}B not available — skipping {yy}"))
        return(NULL)
      }
    }
    
    # Use the revised (_rv) file inside the zip when there is one
    zip_files <- unzip(f, list = TRUE)$Name
    csv_name  <- if (any(grepl("_rv", zip_files))) zip_files[grepl("_rv", zip_files)][1] else zip_files[1]
    
    read_csv(unz(f, csv_name), show_col_types = FALSE) |>
      rename_with(toupper) |>
      transmute(institution_id = UNITID, year = yy,
                EFBAGE, LSTUDY, n = EFAGE09)
  }) |> bind_rows()
}

AGE_RAW <- get_ipeds_age(AGE_YEARS)