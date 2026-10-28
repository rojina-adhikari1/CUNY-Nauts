# =========================================================================
# CUNY-Nauts — SQ3 data: undergraduate enrollment by AGE at CUNY vs SUNY
# Owner: Rojina Adhikari
# Creates AGE_PANEL: one row per CUNY/SUNY college per year, with
# total, under-25 and 25+ undergraduates and the data source.
# =========================================================================

library(tidyverse)
library(glue)
library(janitor)

if (!exists("IPEDS")) source("00_data.R")


# ===== CHUNK 2: Settings ===================================================
# Age is required in odd years, optional in even years. We try all years and
# later keep only the years that are complete.
AGE_YEARS <- 2015:2025

# IPEDS EF B codes (verified by Checks A and B)
AGE_ALL     <- 1   # EFBAGE: all ages
AGE_UNDER25 <- 2   # EFBAGE: under 25, total
AGE_25PLUS  <- 7   # EFBAGE: 25 and over, total
LEVEL_UG    <- 2   # LSTUDY: 1 = all students, 2 = undergraduate, 5 = graduate
# (verified: with 1, four-year totals exceeded EF A
#  undergrad totals by the size of graduate enrollment)

# DATA ACQUISITION
# ===== CHUNK 3: Download age data ==========================================
# Bring in manually downloaded age files (e.g. 2024) from data_manual/
file.copy(list.files("data_manual", pattern = "^ef\\d{4}b\\.csv\\.zip$",
                     full.names = TRUE),
          "data/ipeds", overwrite = FALSE)

get_ipeds_age <- function(years){
  map(years, function(yy){
    f <- file.path("data", "ipeds", glue("ef{yy}b.csv.zip"))
    
    # Download once; skip the year if it is not available
    if (!file.exists(f)) {
      message(glue("Downloading ef{yy}b.csv.zip ..."))
      ok <- tryCatch({
        download.file(glue("https://nces.ed.gov/ipeds/datacenter/data/EF{yy}B.zip"),
                      destfile = f, quiet = TRUE, mode = "wb")
        TRUE
      }, error = function(e) FALSE)
      if (!ok || !file.exists(f) || file.size(f) == 0) {
        if (file.exists(f)) file.remove(f)
        return(NULL)
      }
    }
    
    # Use the revised (_rv) file inside the zip when there is one
    zip_files <- unzip(f, list = TRUE)$Name
    csv_name  <- if (any(grepl("_rv", zip_files))) {
      zip_files[grepl("_rv", zip_files)][1]
    } else {
      zip_files[1]
    }
    
    read_csv(unz(f, csv_name), show_col_types = FALSE) |>
      rename_with(toupper) |>
      transmute(institution_id = UNITID, year = yy,
                EFBAGE, LSTUDY, n = EFAGE09)
  }) |> bind_rows()
}

AGE_RAW <- suppressWarnings(get_ipeds_age(AGE_YEARS))


# ===== CHUNK 4: Missing-years warning ======================================
missing_years <- setdiff(AGE_YEARS, unique(AGE_RAW$year))

if (length(missing_years) > 0) {
  warning(glue(
    "No IPEDS age data for: {paste(missing_years, collapse = ', ')}. ",
    "Fall 2025 IPEDS enrollment has not been released yet (checked Oct 2026). ",
    "SQ3 uses the years that are available, plus the CUNY Data Book."
  ), call. = FALSE)
} else {
  message("IPEDS age data loaded for all years: ", paste(AGE_YEARS, collapse = ", "))
}

# DATA CLEANING AND PREPARATION
# ===== CHUNK 5: Pick the CUNY and SUNY colleges ============================
# CONTROL 1 = public; ICLEVEL 1 = four-year, 2 = two-year.
# Excluded: system offices (no students) and the Fashion Institute of
# Technology (a SUNY community college by statute but four-year in IPEDS).
NY_PUBLIC <- read_csv("data/ipeds/hd2024.csv.zip", show_col_types = FALSE,
                      locale = locale(encoding = "utf-8")) |>
  rename_with(toupper) |>
  filter(STABBR == "NY", CONTROL == 1, ICLEVEL %in% c(1, 2),
         F1SYSNAM %in% c("City University of New York",
                         "State University of New York System")) |>
  transmute(institution_id   = UNITID,
            institution_name = INSTNM,
            system = if_else(F1SYSNAM == "City University of New York",
                             "CUNY", "SUNY"),
            sector = if_else(ICLEVEL == 2, "Community", "Four-year")) |>
  filter(!str_detect(institution_name, "System Office"),
         institution_name != "Fashion Institute of Technology")


# ===== CHUNK 6: Clean into one row per college per year ===================
AGE_CC <- AGE_RAW |>
  filter(LSTUDY == LEVEL_UG,
         EFBAGE %in% c(AGE_ALL, AGE_UNDER25, AGE_25PLUS)) |>
  mutate(group = case_when(EFBAGE == AGE_ALL     ~ "total",
                           EFBAGE == AGE_UNDER25 ~ "under25",
                           EFBAGE == AGE_25PLUS  ~ "age25plus")) |>
  select(institution_id, year, group, n) |>
  pivot_wider(names_from = group, values_from = n, values_fn = sum) |>
  inner_join(NY_PUBLIC, by = "institution_id") |>
  filter(total > 0) |>
  mutate(unknown_age  = total - under25 - age25plus,
         share_25plus = age25plus / total)

# Total undergrad enrollment for the same colleges, every year (EF A)
CC_TOTAL <- IPEDS |>
  filter(level == "all undergrad") |>
  mutate(total = rowSums(across(starts_with("enrollment_")))) |>
  select(institution_id, year, total) |>
  inner_join(NY_PUBLIC, by = "institution_id") |>
  filter(total > 0)

#DATA QUALITY CHECKS
# ===== CHUNK 7: Coverage by year ===========================================
# A year is usable for a group if >= 90% of its colleges reported age that
# year (age is optional in even years).
AGE_COVERAGE <- AGE_CC |>
  count(year, system, sector, name = "n_reporting") |>
  left_join(CC_TOTAL |>
              filter(year %in% unique(AGE_CC$year)) |>
              count(year, system, sector, name = "n_colleges"),
            by = c("year", "system", "sector")) |>
  mutate(pct_reporting = n_reporting / n_colleges)

# Years where all four groups are complete
AGE_YEARS_OK <- AGE_COVERAGE |>
  group_by(year) |>
  summarize(ok = all(pct_reporting >= 0.9) & n() == 4, .groups = "drop") |>
  filter(ok) |>
  pull(year)

#DATA QUALITY CHECKS
# ===== CHUNK 8: Checks A and B =============================================
message("\n---- SQ3 data checks ----")

message("\nColleges per group (expect CUNY 7 + 13, SUNY 29 + 29):")
print(count(NY_PUBLIC, system, sector))

message("\nShare of colleges reporting age, by year:")
print(AGE_COVERAGE |>
        mutate(group = paste(system, sector)) |>
        select(year, group, pct_reporting) |>
        pivot_wider(names_from = group, values_from = pct_reporting),
      n = Inf)

message("\nComplete years kept for analysis: ",
        paste(AGE_YEARS_OK, collapse = ", "))

message("\nCheck A — share of students with unknown age (should be small):")
print(AGE_CC |>
        summarize(max_unknown_share = max(unknown_age / total, na.rm = TRUE),
                  min_unknown       = min(unknown_age, na.rm = TRUE)))

message("\nCheck B — EF B total equals EF A undergrad total:")
print(AGE_CC |>
        inner_join(CC_TOTAL |> select(institution_id, year, efa_total = total),
                   by = c("institution_id", "year")) |>
        summarize(rows_checked  = n(),
                  exact_matches = sum(total == efa_total),
                  max_abs_diff  = max(abs(total - efa_total))))


#Data cleaning and preparation
# ===== CHUNK 9: Data Book name -> IPEDS ID table ===========================
# IPEDS reports CUNY sub-schools inside a parent institution:
# Medicine in City College; Journalism, SPS, SLU and Public Health in the
# Graduate Center. Several Data Book rows can share one IPEDS ID.
DATABOOK_IDS <- tribble(
  ~college,                 ~institution_id,
  "Baruch",                 190512,
  "Brooklyn",               190549,
  "City",                   190567,
  "Medical School",         190567,
  "Hunter",                 190594,
  "John Jay",               190600,
  "Lehman",                 190637,
  "Medgar Evers",           190646,
  "NYCCT",                  190655,
  "Queens",                 190664,
  "Staten Island",          190558,
  "York",                   190691,
  "Graduate School",        190576,
  "Journalism",             190576,
  "Professional Studies",   190576,
  "Labor & Urban Studies",  190576,
  "Public Health",          190576,
  "Law School",             190682,
  "BMCC",                   190521,
  "Bronx",                  190530,
  "Guttman",                475565,
  "Hostos",                 190585,
  "Kingsborough",           190619,
  "LaGuardia",              190628,
  "Queensborough",          190673
)


# ===== CHUNK 10: Read the Data Book files ==================================
# Manual exports from https://insights.cuny.edu (Student Data Book >
# Enrollment), Column Header = Age Group, Fall, undergraduate degree levels,
# saved as data_manual/cuny_age_fall<YEAR>.csv.
# Tableau exports these as UTF-16, tab-separated, with commas in numbers.
read_cuny_age <- function(yy){
  f <- file.path("data_manual", glue("cuny_age_fall{yy}.csv"))
  if (!file.exists(f)) return(NULL)
  
  raw <- read.delim(f, fileEncoding = "UTF-16", header = FALSE, skip = 1,
                    colClasses = "character", strip.white = TRUE)
  names(raw)[1:5] <- c("databook_sector", "college", "under25", "age25plus", "total")
  
  raw |>
    filter(college != "Total", databook_sector != "University Total") |>
    mutate(across(c(under25, age25plus, total), readr::parse_number),
           across(c(under25, age25plus, total), ~ replace_na(.x, 0)),
           year = yy)
}

DATABOOK_RAW <- map(2015:2025, read_cuny_age) |> bind_rows()

# Any Data Book school names we could not map to an IPEDS ID?
unmapped <- setdiff(unique(DATABOOK_RAW$college), DATABOOK_IDS$college)
if (length(unmapped) > 0) {
  warning("Unmapped Data Book schools: ", paste(unmapped, collapse = ", "),
          call. = FALSE)
}

#DATA QUALITY CHECKS
# ===== CHUNK 11: Combine the Data Book + Check C ===========================
# Roll sub-schools up to their IPEDS parent: one row per college x year
AGE_DATABOOK <- DATABOOK_RAW |>
  inner_join(DATABOOK_IDS, by = "college") |>
  group_by(institution_id, year) |>
  summarize(across(c(under25, age25plus, total), sum), .groups = "drop") |>
  inner_join(NY_PUBLIC, by = "institution_id") |>
  mutate(share_25plus = age25plus / total,
         source = "CUNY Data Book")

# Check C: Data Book vs IPEDS in the year(s) both report
overlap_years <- intersect(unique(AGE_DATABOOK$year),
                           unique(AGE_CC$year[AGE_CC$system == "CUNY"]))

AGE_VALIDATION <- AGE_DATABOOK |>
  filter(year %in% overlap_years) |>
  select(institution_id, institution_name, year,
         db_total = total, db_25plus = age25plus) |>
  inner_join(AGE_CC |> select(institution_id, year,
                              ipeds_total = total, ipeds_25plus = age25plus),
             by = c("institution_id", "year")) |>
  mutate(pct_total  = (db_total  - ipeds_total)  / ipeds_total,
         pct_25plus = (db_25plus - ipeds_25plus) / ipeds_25plus)

message("\nCheck C — CUNY Data Book vs IPEDS (overlap years: ",
        paste(overlap_years, collapse = ", "), "):")
print(AGE_VALIDATION |>
        select(institution_name, year, db_total, ipeds_total, pct_total,
               db_25plus, ipeds_25plus, pct_25plus) |>
        arrange(desc(abs(pct_total))),
      n = Inf, width = Inf)

# DATA COMBINATION
# ===== CHUNK 12: Splice and build the final table ==========================
# IPEDS is the primary source. For CUNY years IPEDS lacks (2022, 2024, 2025)
# we use the CUNY Data Book, rescaled ("spliced") to the IPEDS definition
# using each college's IPEDS / Data Book ratio in 2023, the year both report.

# IPEDS rows: keep a year for a group if >= 90% of its colleges reported
IPEDS_OK <- AGE_COVERAGE |>
  filter(pct_reporting >= 0.9) |>
  select(year, system, sector)

PANEL_IPEDS <- AGE_CC |>
  semi_join(IPEDS_OK, by = c("year", "system", "sector")) |>
  select(institution_id, institution_name, system, sector, year,
         total, under25, age25plus) |>
  mutate(source = "IPEDS")

# College-level ratios IPEDS / Data Book in the overlap year
SPLICE_YEAR <- 2023

SPLICE_RATIOS <- AGE_DATABOOK |>
  filter(year == SPLICE_YEAR) |>
  select(institution_id, db_total = total, db_u25 = under25, db_25p = age25plus) |>
  inner_join(AGE_CC |>
               filter(year == SPLICE_YEAR) |>
               select(institution_id, ip_total = total, ip_u25 = under25,
                      ip_25p = age25plus),
             by = "institution_id") |>
  transmute(institution_id,
            r_total = ip_total / db_total,
            r_u25   = ip_u25   / db_u25,
            r_25p   = ip_25p   / db_25p)

# Data Book rows only for CUNY years IPEDS does not cover
cuny_ipeds_years <- PANEL_IPEDS |>
  filter(system == "CUNY") |>
  distinct(year) |>
  pull(year)

PANEL_DATABOOK <- AGE_DATABOOK |>
  filter(!year %in% cuny_ipeds_years) |>
  inner_join(SPLICE_RATIOS, by = "institution_id") |>
  transmute(institution_id, institution_name, system, sector, year,
            total     = total     * r_total,
            under25   = under25   * r_u25,
            age25plus = age25plus * r_25p,
            source    = "CUNY Data Book (spliced to IPEDS)")

# Final analysis table
AGE_PANEL <- bind_rows(PANEL_IPEDS, PANEL_DATABOOK) |>
  mutate(share_25plus = age25plus / total) |>
  arrange(system, sector, institution_name, year)


# ===== CHUNK 13: Final summary printout ====================================
message("\n---- AGE_PANEL: final SQ3 analysis table ----")
print(AGE_PANEL |>
        count(year, system, sector, source) |>
        mutate(group = paste(system, sector)) |>
        select(year, group, n, source) |>
        pivot_wider(names_from = group, values_from = n),
      n = Inf, width = Inf)

message("\nSplice ratios (IPEDS / Data Book, ", SPLICE_YEAR,
        "): 1.00 = identical; below 1 = Data Book higher")
print(SPLICE_RATIOS |>
        left_join(NY_PUBLIC |> select(institution_id, institution_name),
                  by = "institution_id") |>
        select(institution_name, r_total, r_25p) |>
        arrange(r_total),
      n = Inf)

message("\nYears available per system:")
print(AGE_PANEL |>
        group_by(system) |>
        summarize(years = paste(sort(unique(year)), collapse = ", ")),
      width = Inf)

## CHART showing exploratory analysis for SQ3-age share (mid-term check in)
```{r}
#| label: fig-sq3-adult-share-v2
#| fig-width: 10
#| fig-height: 6
#| 
# Load SQ3 data and colors if they are not in memory yet
if (!exists("AGE_PANEL"))  source("03_data_age.R")
if (!exists("SYS_COLORS")) SYS_COLORS <- c(CUNY = "#1f5aa6", SUNY = "#c8781e")

# Which sectors to show: "Community" only, or both (side by side)
SECTORS_TO_SHOW <- c("Community")
# SECTORS_TO_SHOW <- c("Community", "Four-year")

# Program dates (context lines, not tested effects)
EVENT_LINES <- tibble(
  year  = c(2021, 2022, 2025),
  label = c("Comeback", "Reconnect", "Free CC"),
  hjust = c(1.05, -0.05, 1.05)      # labels right of the line; 2025 to the left
)

# Share aged 25+ per system x sector x year
SHARE_DATA <- AGE_PANEL |>
  filter(sector %in% SECTORS_TO_SHOW) |>
  group_by(system, sector, year) |>
  summarize(share  = sum(age25plus) / sum(total),
            source = first(source),
            .groups = "drop") |>
  complete(system, sector, year = 2015:2025) |>   # missing years -> NA -> line breaks
  mutate(source = if_else(str_detect(coalesce(source, ""), "Data Book"),
                          "CUNY Data Book (spliced)", "IPEDS"))

p_share <- ggplot(SHARE_DATA, aes(year, share, color = system)) +
  geom_vline(data = EVENT_LINES, aes(xintercept = year),
             linetype = "dotted", color = "grey45") +
  geom_text(data = EVENT_LINES,
            aes(x = year, y = Inf, label = label, hjust = hjust),
            inherit.aes = FALSE, vjust = 1.6, size = 3.6, color = "grey30") +
  geom_line(linewidth = 1.1, na.rm = TRUE) +
  geom_point(aes(shape = source), size = 3, stroke = 1.2,
             fill = "white", na.rm = TRUE) +
  scale_shape_manual(values = c("IPEDS" = 16, "CUNY Data Book (spliced)" = 21),
                     name = NULL) +
  scale_color_manual(values = SYS_COLORS, name = NULL) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     expand = expansion(mult = c(0.05, 0.18))) +  # empty band on top for labels
  scale_x_continuous(breaks = 2015:2025) +
  facet_wrap(~ sector, labeller = as_labeller(c(Community   = "Community colleges",
                                                `Four-year` = "Four-year colleges"))) +
  labs(title    = "CUNY’s Adult Enrollment Share Fell Sharply After 2021, Then Recovered",
       subtitle = "Share of undergraduates aged 25 and over, Fall 2015–2025",
       x = NULL, y = "Share aged 25+",
       caption  = paste0(
         "Sources: IPEDS Fall Enrollment Part B; CUNY Student Data Book ",
         "(2022, 2024, 2025, spliced to IPEDS using 2023 ratios).\n",
         "Gaps = years not reported (CUNY 2018) or < 90% of colleges reporting. ",
         "SUNY 2025 pending (SUNY Fact Book). Dotted lines mark dates, not effects.")) +
  theme_minimal(base_size = 13) +
  theme(legend.position  = "bottom",
        panel.grid.minor = element_blank(),
        plot.caption     = element_text(hjust = 0, color = "grey40", size = 9),
        strip.text       = element_text(face = "bold"))

p_share

dir.create("figures", showWarnings = FALSE)
ggsave("figures/sq3_adult_share_v2.png", p_share,
       width = 10, height = 6, dpi = 300, bg = "white")
```

```{r}
#| label: fig-sq3-adult-share-communityVS4-yearcolleges
#| fig-width: 13
#| fig-height: 6

# Load SQ3 data and colors if they are not in memory yet
if (!exists("AGE_PANEL"))  source("03_data_age.R")
if (!exists("SYS_COLORS")) SYS_COLORS <- c(CUNY = "#1f5aa6", SUNY = "#c8781e")

# Program dates (context lines, not tested effects); short labels for narrow panels
EVENT_LINES_2 <- tibble(
  year  = c(2021, 2022, 2025),
  label = c("Comeback", "Reconnect", "Free CC"),
  hjust = c(1.05, -0.05, 1.05)
)

# Share aged 25+ per system x sector x year, both sectors
SHARE_SECTORS <- AGE_PANEL |>
  group_by(system, sector, year) |>
  summarize(share  = sum(age25plus) / sum(total),
            source = first(source),
            .groups = "drop") |>
  complete(system, sector, year = 2015:2025) |>   # missing years -> NA -> line breaks
  mutate(source = if_else(str_detect(coalesce(source, ""), "Data Book"),
                          "CUNY Data Book (spliced)", "IPEDS"))

p_sectors <- ggplot(SHARE_SECTORS, aes(year, share, color = system)) +
  geom_vline(data = EVENT_LINES_2, aes(xintercept = year),
             linetype = "dotted", color = "grey45") +
  geom_text(data = EVENT_LINES_2,
            aes(x = year, y = Inf, label = label, hjust = hjust),
            inherit.aes = FALSE, vjust = 1.6, size = 3.2, color = "grey30") +
  geom_line(linewidth = 1.1, na.rm = TRUE) +
  geom_point(aes(shape = source), size = 2.8, stroke = 1.2,
             fill = "white", na.rm = TRUE) +
  scale_shape_manual(values = c("IPEDS" = 16, "CUNY Data Book (spliced)" = 21),
                     name = NULL) +
  scale_color_manual(values = SYS_COLORS, name = NULL) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     expand = expansion(mult = c(0.05, 0.18))) +
  scale_x_continuous(breaks = seq(2015, 2025, 2)) +   # every 2nd year so labels fit
  facet_wrap(~ sector,
             labeller = as_labeller(c(Community   = "Community colleges",
                                      `Four-year` = "Four-year colleges"))) +
  labs(title    = "WRITE YOUR TITLE HERE (state the main point)",
       subtitle = "Share of undergraduates aged 25 and over, Fall 2015–2025",
       x = NULL, y = "Share aged 25+",
       caption  = paste0(
         "Sources: IPEDS Fall Enrollment Part B; CUNY Student Data Book ",
         "(2022, 2024, 2025, spliced to IPEDS using 2023 ratios).\n",
         "Gaps = years not reported or < 90% of colleges reporting. ",
         "SUNY 2025 pending (SUNY Fact Book). Dotted lines mark dates, not effects. ",
         "Free CC = free community college for ages 25–55 (CUNY + SUNY).")) +
  theme_minimal(base_size = 13) +
  theme(legend.position  = "bottom",
        panel.grid.minor = element_blank(),
        panel.spacing    = unit(2, "lines"),
        plot.caption     = element_text(hjust = 0, color = "grey40", size = 9),
        strip.text       = element_text(face = "bold", size = 13))

p_sectors

# Quick check: the numbers behind the chart
SHARE_SECTORS |>
  filter(!is.na(share), year %in% c(2019, 2021, 2023, 2024, 2025)) |>
  mutate(share = scales::percent(share, accuracy = 0.1)) |>
  select(sector, system, year, share) |>
  pivot_wider(names_from = year, values_from = share) |>
  print()

dir.create("figures", showWarnings = FALSE)
ggsave("figures/sq3_adult_share_sectors.png", p_sectors,
       width = 13, height = 6, dpi = 300, bg = "white")
```


# CHART showing exploratory analysis for SQ3-age counts (mid-term check in)
```{r}
#| label: fig-sq3-age-counts
#| fig-width: 12
#| fig-height: 6

# Load SQ3 data if it is not in memory yet
if (!exists("AGE_PANEL")) source("03_data_age.R")

# Program dates (context lines, not tested effects)
EVENT_LINES_3 <- tibble(
  system = c("CUNY",     "CUNY",      "CUNY",    "SUNY"),
  year   = c(2021,       2022,        2025,      2025),
  label  = c("Comeback", "Reconnect", "Free CC", "Free CC"),
  hjust  = c(1.05,       -0.05,       1.05,      1.05)
)

# Community colleges: adults vs under 25, counts indexed to Fall 2019 = 100
COUNT_DATA <- AGE_PANEL |>
  filter(sector == "Community") |>
  group_by(system, year) |>
  summarize(n_colleges = n(),
            age25plus  = sum(age25plus),
            under25    = sum(under25),
            source     = first(source),
            .groups = "drop") |>
  group_by(system) |>
  filter(n_colleges == max(n_colleges)) |>   # only years where ALL colleges reported
  ungroup() |>
  pivot_longer(c(age25plus, under25), names_to = "group", values_to = "students") |>
  group_by(system, group) |>
  mutate(index = students / students[year == 2019] * 100) |>
  ungroup() |>
  complete(system, group, year = 2015:2025) |>   # missing years -> line breaks
  mutate(group  = recode(group, age25plus = "Aged 25+", under25 = "Under 25"),
         source = if_else(str_detect(coalesce(source, ""), "Data Book"),
                          "CUNY Data Book (spliced)", "IPEDS"))

p_counts <- ggplot(COUNT_DATA, aes(year, index, color = group)) +
  geom_hline(yintercept = 100, color = "grey70") +
  geom_vline(data = EVENT_LINES_3, aes(xintercept = year),
             linetype = "dotted", color = "grey45") +
  geom_text(data = EVENT_LINES_3,
            aes(x = year, y = Inf, label = label, hjust = hjust),
            inherit.aes = FALSE, vjust = 1.6, size = 3.4, color = "grey30") +
  geom_line(linewidth = 1.1, na.rm = TRUE) +
  geom_point(aes(shape = source), size = 2.8, stroke = 1.2,
             fill = "white", na.rm = TRUE) +
  scale_color_manual(values = c("Aged 25+" = "#7b3294", "Under 25" = "#008837"),
                     name = NULL) +
  scale_shape_manual(values = c("IPEDS" = 16, "CUNY Data Book (spliced)" = 21),
                     name = NULL) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.18))) +
  scale_x_continuous(breaks = seq(2015, 2025, 2)) +
  facet_wrap(~ system,
             labeller = as_labeller(c(CUNY = "CUNY community colleges",
                                      SUNY = "SUNY community colleges"))) +
  labs(title    = "Adult Enrollment Recovered More Slowly Than Younger Enrollment at Both CUNY and SUNY",
       subtitle = "Undergraduate enrollment by age group, indexed to Fall 2019 = 100, 2015–2025.",
       x = NULL, y = "Index (Fall 2019 = 100)",
       caption  = paste0(
         "Sources: IPEDS Fall Enrollment Part B; CUNY Student Data Book ",
         "(2022, 2024, 2025, spliced to IPEDS using 2023 ratios).\n",
         "Only years where every community college in the system reported age. ",
         "SUNY 2025 pending (SUNY Fact Book). Dotted lines mark dates, not effects. ",
         "Free CC = free community college for ages 25–55 (CUNY + SUNY).")) +
  theme_minimal(base_size = 13) +
  theme(legend.position  = "bottom",
        panel.grid.minor = element_blank(),
        panel.spacing    = unit(2, "lines"),
        plot.caption     = element_text(hjust = 0, color = "grey40", size = 9),
        strip.text       = element_text(face = "bold", size = 13))

p_counts

# Numbers behind the chart
COUNT_DATA |>
  filter(!is.na(index), year %in% c(2019, 2021, 2022, 2023, 2024, 2025)) |>
  mutate(index = round(index, 1)) |>
  select(system, group, year, index) |>
  pivot_wider(names_from = year, values_from = index) |>
  print()

dir.create("figures", showWarnings = FALSE)
ggsave("figures/sq3_age_counts.png", p_counts,
       width = 12, height = 6, dpi = 300, bg = "white")
```

```{r}
#| label: fig-sq3-age-counts-full
#| fig-width: 12
#| fig-height: 6

# Full 2015-2025 chart: dashed lines bridge years with incomplete reporting
p_counts_full <- p_counts +
  geom_line(data = filter(COUNT_DATA, !is.na(index)),
            aes(year, index, color = group),
            inherit.aes = FALSE, linetype = "dashed", linewidth = 0.5) +
  scale_x_continuous(breaks = 2015:2025) +
  labs(caption = paste0(
    "Sources: IPEDS Fall Enrollment Part B; CUNY Student Data Book ",
    "(2022, 2024, 2025, spliced to IPEDS using 2023 ratios).\n",
    "Solid = consecutive years with every college reporting; dashed = bridges ",
    "a missing year (not every college reported age).\n",
    "SUNY 2025 pending (SUNY Fact Book). Dotted lines mark dates, not effects. ",
    "Free CC = free community college for ages 25–55 (CUNY + SUNY)."))

p_counts_full

ggsave("figures/sq3_age_counts_full.png", p_counts_full,
       width = 12, height = 6, dpi = 300, bg = "white")
```