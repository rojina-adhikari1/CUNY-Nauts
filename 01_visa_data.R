
# ============================================================
# CUNY-Nauts — F-1 Visa Statistics
# Source: U.S. Department of State
# Period: Fiscal Years 2015–2024
#
# Extracts F-1 visa statistics from annual PDF reports.
#
# Report formats:
# 2015–2018: Issued, Refused, Total Workload, Waived/Overcome
# 2019–2024: Issued, Refused, Total Applications
#
# Output: data/visa/f1_visa_2015_2024.csv
# ============================================================

library(tidyverse)
library(pdftools)

# ------------------------------------------------------------
# 1. Define the PDF extraction function
# ------------------------------------------------------------

extract_f1 <- function(year) {
  
  pdf_file <- paste0("data/visa/visa_", year, ".pdf")
  
  # Check that the PDF exists
  if (!file.exists(pdf_file)) {
    stop(paste("PDF file not found:", pdf_file))
  }
  
  # Read the PDF
  visa_text <- pdftools::pdf_text(pdf_file)
  
  # Split the extracted text into individual lines
  visa_lines <- visa_text |>
    paste(collapse = "\n") |>
    stringr::str_split("\n") |>
    unlist()
  
  # Locate the F-1 visa category
  f1_row <- visa_lines |>
    stringr::str_squish() |>
    stringr::str_subset("^F1\\s+")
  
  if (length(f1_row) != 1) {
    stop(paste("Expected exactly one F1 row for", year))
  }
  
  # Extract numerical values, excluding the 1 in F1
  numbers <- f1_row |>
    stringr::str_remove("^F1\\s+") |>
    stringr::str_extract_all("[0-9,]+") |>
    unlist() |>
    stringr::str_remove_all(",") |>
    as.numeric()
  
  # Validate the expected report format
  expected_columns <- if (year <= 2018) 4 else 3
  
  if (length(numbers) != expected_columns) {
    stop(paste("Unexpected report format for", year))
  }
  
  # Return a standardized row
  tibble(
    year = year,
    visa_type = "F1",
    issued = numbers[1],
    refused = numbers[2],
    total_reported = numbers[3],
    waived_overcome = if (year <= 2018) {
      numbers[4]
    } else {
      NA_real_
    }
  )
}

# ------------------------------------------------------------
# 2. Extract data for all fiscal years (2015–2024)
# ------------------------------------------------------------

f1_data <- purrr::map_dfr(2015:2024, extract_f1)

# ------------------------------------------------------------
# 3. Validate the extracted data
# ------------------------------------------------------------

f1_data <- f1_data |>
  mutate(
    totals_match = issued + refused == total_reported
  )

# Stop if any year fails validation
if (!all(f1_data$totals_match)) {
  stop("Validation failed: issued + refused != total")
}

# Check that all 10 years are present
if (nrow(f1_data) != 10 ||
    !setequal(f1_data$year, 2015:2024)) {
  stop("Validation failed: missing or duplicate years")
}

# ------------------------------------------------------------
# 4. Display the validated dataset
# ------------------------------------------------------------

print(f1_data, n = Inf)

# ------------------------------------------------------------
# 5. Save the cleaned dataset
# ------------------------------------------------------------

readr::write_csv(
  f1_data |> select(-totals_match),
  "data/visa/f1_visa_2015_2024.csv"
)

message("F-1 visa dataset saved successfully.")
