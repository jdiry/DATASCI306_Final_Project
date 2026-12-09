# ==============================================================================
# FINAL PROJECT STARTER SHINY APP (3-TAB TEMPLATE - app.R)
# ==============================================================================
# How to run this app:
#   0. Prerequisites: Make sure R (>= 4.1.0, recommended 4.4.x or 4.5.x) and
#      RStudio Desktop are installed on your computer first, along with the
#      required packages (run once inside the R Console):
#        install.packages(c("shiny", "shinydashboard", "tidyverse", "scales", "broom"))
#   1. Download the BLS CSVs into `data/` (run once in Terminal):
#        Rscript fetch_bls_data.R
#   2. Do NOT rename this file - leave it named `app.R` right next to the `data/`
#      folder so RStudio's green "Run App" button and `shiny::runApp()` find it.
#   3. Launch the app using either method:
#      (a) RStudio (easiest): Open `app.R` and click the green "Run App" button
#          at the top-right of the script editor.
#      (b) R Console (the `>` prompt - NOT bash/Terminal!):
#          - In RStudio: click the "Console" tab (bottom-left pane with the `>`
#            prompt), set your working directory (Session -> Set Working
#            Directory -> To Source File Location), then type:
#              shiny::runApp()
#          - From a system Terminal (macOS / Linux / Windows): first `cd` into
#            your project folder, type `R` and press Enter to open the
#            interactive R Console (`>`), then type:
#              shiny::runApp()
#            (Type `q()` to exit the R Console when finished. Do NOT type
#            `shiny::runApp()` directly into bash/Terminal.)
#      To stop the app, click the red Stop icon in RStudio (or press Ctrl+C).
#   4. Fill in your R code at each clearly marked `# TODO (STEP 1..7)` section.
#
# All responsive CSS (side-by-side KPI cards, smooth right-pane scrolling,
# mobile/narrow sidebar overlay, and auto-resizing plots) is ALREADY built in -
# you do NOT need to write any CSS! (You are welcome to customize the styling
# or design a different dashboard layout if you like, but it is not required.)
# ==============================================================================

library(shiny)
library(shinydashboard)
library(tidyverse)
library(lubridate)
library(scales)
library(broom)

# Shared colorblind-safe ggplot2 theme (feel free to customize)
theme_bls <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 1.5, margin = margin(b = 4)),
      plot.subtitle    = element_text(color = "#4a5568", size = base_size - 0.8, margin = margin(b = 8)),
      plot.caption     = element_text(color = "#718096", size = base_size - 2.5, hjust = 0, margin = margin(t = 8)),
      panel.grid.minor = element_blank(),
      strip.text       = element_text(face = "bold", size = base_size - 0.8),
      legend.position  = "top",
      plot.margin      = margin(10, 18, 10, 10)
    )
}

# Helper placeholder plot so the starter app runs cleanly before you add charts
placeholder_plot <- function(msg) {
  ggplot() +
    annotate("text", x = 0.5, y = 0.5, label = msg, size = 4.5, color = "#718096", fontface = "italic") +
    theme_void()
}

# Ready-to-use lookup table: 2-digit State FIPS -> postal abbreviation & U.S. Census Region
# Use with QCEW via: mutate(state_fips = str_sub(area_fips, 1, 2)) |> left_join(state_lookup, by = "state_fips")
state_lookup <- tibble(
  state_fips = c(
    "01","02","04","05","06","08","09","10","11","12","13","15","16","17","18",
    "19","20","21","22","23","24","25","26","27","28","29","30","31","32","33",
    "34","35","36","37","38","39","40","41","42","44","45","46","47","48","49",
    "50","51","53","54","55","56"
  ),
  state_abbr = c(
    "AL","AK","AZ","AR","CA","CO","CT","DE","DC","FL","GA","HI","ID","IL","IN",
    "IA","KS","KY","LA","ME","MD","MA","MI","MN","MS","MO","MT","NE","NV","NH",
    "NJ","NM","NY","NC","ND","OH","OK","OR","PA","RI","SC","SD","TN","TX","UT",
    "VT","VA","WA","WV","WI","WY"
  ),
  region = c(
    "South","West","West","South","West","West","Northeast","South","South","South","South","West","West","Midwest","Midwest",
    "Midwest","Midwest","South","South","Northeast","South","Northeast","Midwest","Midwest","South","Midwest","West","Midwest","West","Northeast",
    "Northeast","West","Northeast","South","Midwest","Midwest","South","West","Northeast","Northeast","South","Midwest","South","South","West",
    "Northeast","South","West","South","Midwest","West"
  )
)

# ==============================================================================
# TODO (STEP 1): LOAD & CLEAN YOUR BLS DATASETS (AT THE TOP OF app.R)
# ==============================================================================
# Put your data-loading, auditing, cleaning, and feature-engineering R code
# right here in the TOP section of app.R (above `ui <-` and `server <-`).
# No separate .Rmd or extra script is needed! Code up here runs ONCE when the
# app starts, and every object you create is automatically available inside
# `server()` below.
#
# Choose at least 2 BLS datasets from `data/` that match your Task 1 lens.
# IMPORTANT: Never call install.packages() or live BLS APIs inside app.R!
#
# 1a. Uncomment and load the CSVs you plan to use from `data/`:
# --- YOUR CODE HERE (STEP 1a: Load CSVs from data/) --------------------------

# Use of the data for questions 2 and 3
qcew_raw <- read_csv(
  "data/bls_qcew_county.csv",
  col_types = cols(area_fips = col_character(), industry_code = col_character(), .default = col_guess()),
  show_col_types = FALSE
)

# Use of the data for question 1
ts_raw <- read_csv("data/bls_timeseries.csv", show_col_types = FALSE)

# oews_nat <- read_csv(
#   "data/bls_oews_national.csv",
#   col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
#   show_col_types = FALSE
# )
# oews_msa <- read_csv(
#   "data/bls_oews_msa.csv",
#   col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
#   show_col_types = FALSE
# )


# --- END STEP 1a -------------------------------------------------------------

# 1b. TODO (Task 2): Write your data audit, cleaning, and feature-engineering code here!

# ---- Q1: bls_timeseries.csv ----------------------------------------------------
# Audit: 6 NAs, all on 2025-10-01 (5 CPI series + unemployment rate).
# BLS footnote: "Data unavailable due to the 2025 lapse in appropriations".
# Handling: filled by mean of Sep & Nov 2025, flagged imputed = TRUE.
# Justification: headline CPI moved only +0.25% from Sep to Nov 2025 (unemployment +0.1 pp),
# so interpolation error is negligible (1 of 132 months). Rows are kept (not dropped)
# so lag(..., 12) stays aligned to calendar months.
ts_missing <- ts_raw |> filter(is.na(value))   # used in the Tab 1 audit table

# Display labels & units (value mixes $, %, thousands, and index points)
# Will be used later for charts
ts_labels <- tribble(
  ~metric,                       ~label,                          ~unit,
  "Avg_Hourly_Earnings_Private", "Avg Hourly Earnings (Private)", "$/hour",
  "CPI_All_Items",               "CPI: All Items",                "Index",
  "CPI_Core_Ex_Food_Energy",     "CPI: Core (ex. Food & Energy)", "Index",
  "CPI_Energy",                  "CPI: Energy",                   "Index",
  "CPI_Food",                    "CPI: Food",                     "Index",
  "CPI_Shelter",                 "CPI: Shelter",                  "Index",
  "Unemployment_Rate_Pct",       "Unemployment Rate",             "%",
  "Total_Nonfarm_Payrolls_k",    "Nonfarm Payrolls",              "Thousands",
  "JOLTS_Job_Openings_k",        "Job Openings",                  "Thousands",
  "JOLTS_Hires_k",               "Hires",                         "Thousands",
  "JOLTS_Quits_k",               "Quits",                         "Thousands",
  "JOLTS_Layoffs_Discharges_k",  "Layoffs & Discharges",          "Thousands"
)

# Wide format: one row per month 
ts_wide <- ts_raw |>
  select(date, metric, value) |>
  pivot_wider(names_from = metric, values_from = value) |>
  rename(wage = Avg_Hourly_Earnings_Private, cpi = CPI_All_Items) |>
  arrange(date)

# columns with NA
gap_cols <- c("cpi", "CPI_Core_Ex_Food_Energy", "CPI_Energy",
              "CPI_Food", "CPI_Shelter", "Unemployment_Rate_Pct")

# mark whether the column was empty, and calculate the mean value of lag and lead
ts_wide <- ts_wide |>
  mutate(
    imputed = if_any(all_of(gap_cols), is.na),                  
    across(all_of(gap_cols),
           ~ if_else(is.na(.x), (lag(.x) + lead(.x)) / 2, .x))  # NA -> mean of sep & nov
  )

# DEC 2025 would be the standard to get the value of the previous dollars 
cpi_base <- ts_wide$cpi[ts_wide$date == as.Date("2025-12-01")]  # deflate to Dec 2025 dollars

ts_wide <- ts_wide |>
  mutate(
    era = case_when(
      year(date) <= 2019 ~ "2015-2019",
      year(date) == 2020 ~ "2020",
      year(date) <= 2023 ~ "2021-2023",
      TRUE               ~ "2024-2025"
    ),
    month_lbl        = month(date, label = TRUE),           
    real_wage        = wage * cpi_base / cpi,                       # Dec 2025 dollars
    real_yoy         = 100 * (real_wage / lag(real_wage, 12) - 1),  # % vs. same month last year
    quits_to_layoffs = JOLTS_Quits_k / JOLTS_Layoffs_Discharges_k   # >1 = workers quit faster than laid off
  )

# Long format for multi-series charts (Index = 100 lines, facets, YoY)
ts_long <- ts_wide |>
  rename(Avg_Hourly_Earnings_Private = wage, CPI_All_Items = cpi) |>
  select(date, era, imputed, all_of(ts_labels$metric), real_wage) |>
  pivot_longer(-c(date, era, imputed), names_to = "metric", values_to = "value") |>
  left_join(ts_labels, by = "metric") |>
  mutate(label = coalesce(label, "Real Hourly Earnings (Dec 2025 $)"),
         unit  = coalesce(unit, "$/hour")) |>
  group_by(metric) |>
  arrange(date, .by_group = TRUE) |>
  mutate(yoy_pct = if_else(unit == "%", NA_real_,                      # % change of a rate is misleading
                           100 * (value / lag(value, 12) - 1))) |>     # full series, before any window filter
  ungroup()

# One row per series: shows how far apart the scales are (for the Tab 1 audit)
ts_units_audit <- ts_long |>
  group_by(label, unit) |>
  summarise(min = min(value, na.rm = TRUE),
            max = max(value, na.rm = TRUE), .groups = "drop") |>
  arrange(unit, label)

# Rescale each series to 100 at the first month of a chart's window.
# Call it inside renderPlot()/reactive() with the date-range inputs so the base resets.
index_window <- function(long_df, start_date, end_date) {
  long_df |>
    filter(date >= start_date, date <= end_date) |>
    group_by(metric) |>
    arrange(date, .by_group = TRUE) |>
    mutate(index = 100 * value / first(value[!is.na(value)])) |>
    ungroup()
}

# ---- Q2/Q3: bls_qcew_county.csv ----
qcew_step1 <- qcew_raw   |> filter(!str_detect(area_fips, "(000|999)$"))   # real counties only
qcew_step2 <- qcew_step1 |> filter(str_sub(area_fips, 1, 2) <= "56")       # 50 states + DC
qcew_step3 <- qcew_step2 |> filter(!str_detect(industry_label, "^Total"))  # drop Total_All_Industries
qcew_step4 <- qcew_step3 |> filter(annual_avg_emplvl > 0, annual_avg_estabs > 0,
                                   annual_avg_wkly_wage > 0)               # guards ratios/logs; drops NAs too

qcew_clean <- qcew_step4 |>
  mutate(state_fips        = str_sub(area_fips, 1, 2),
         industry_clean    = str_replace_all(industry_label, "_", " "),
         workers_per_estab = annual_avg_emplvl / annual_avg_estabs) |>   # avg workplace size
  left_join(state_lookup, by = "state_fips") |>                          # adds state_abbr + region
  filter(!is.na(region))                                                 # safety net: unmatched state codes


# Disclosure suppression: how many counties each industry reports
n_counties_total <- n_distinct(qcew_clean$area_fips)
qcew_county_counts <- qcew_clean |>
  count(industry_clean, name = "counties") |>
  mutate(pct_of_counties = round(100 * counties / n_counties_total, 1)) |>
  arrange(counties)

# Should be 0: one row per county x industry
n_dupes <- qcew_clean |> count(area_fips, industry_clean) |> filter(n > 1) |> nrow()

# QCEW rows for the Tab 1 audit table
qcew_audit <- tibble(
  `Audit Check` = c("QCEW: raw rows",
                    "QCEW: area_fips read as 5-character text",
                    "QCEW dropped: statewide/unknown rows (FIPS ends in 000/999)",
                    "QCEW dropped: territories (Puerto Rico 72, Virgin Islands 78)",
                    "QCEW dropped: all-industry total row",
                    "QCEW dropped: zero, negative or missing jobs/estabs/wage",
                    "QCEW clean rows",
                    "QCEW duplicate county-industry rows",
                    "QCEW counties reported per industry",
                    "QCEW small-county outliers"),
  Result = c(comma(nrow(qcew_raw)),
             if_else(all(nchar(qcew_clean$area_fips) == 5),
                     paste0("All IDs 5 characters, leading zeros kept (e.g., ", qcew_clean$area_fips[1], ")"),
                     "Problem: some IDs lost leading zeros, check STEP 1a"),
             comma(nrow(qcew_raw) - nrow(qcew_step1)),
             comma(nrow(qcew_step1) - nrow(qcew_step2)),
             comma(nrow(qcew_step2) - nrow(qcew_step3)),
             comma(nrow(qcew_step3) - nrow(qcew_step4)),
             paste0(comma(nrow(qcew_clean)), " rows: ", comma(n_counties_total), " counties x ",
                    n_distinct(qcew_clean$industry_clean), " industries"),
             as.character(n_dupes),
             paste0(paste0(qcew_county_counts$industry_clean, ": ", comma(qcew_county_counts$counties),
                           " (", qcew_county_counts$pct_of_counties, "%)"), collapse = "; ") |>
               paste0(". Fewer counties = more counties hidden by BLS for confidentiality"),
             "Tab 2 'Minimum County Employment' slider filters tiny counties before charting")
)

# code for QCEW cleaning: Leading Zeroes & Non-County Rows/Territories; put under QCEW cleaning comment 
# (A: QCEW cleaning goes here)
qcew_size <- qcew_clean |> filter(annual_avg_emplvl >= 50) #reduces noise from small county-industries

qcew_audit <- qcew_audit |> mutate(Result = if_else(
  `Audit Check` == "QCEW small-county outliers", 
  paste0(nrow(qcew_clean) - nrow(qcew_size), " rows below 50 employees excluded for Q3."),
  Result
))

# ---- Task 3 verification: BLS published national total (US000) ----------------
# fetch_bls_data.R drops US000, so BLS's published 2024 figure is entered here (no API call).
# Source: https://www.bls.gov/cew/publications/employment-and-wages-annual-averages/2024/chart-data.htm
#   Nation, Total Covered, all industries: employment 154,990,441; total wages $11,714,940,541,109
bls_us000_emp  <- 154990441
bls_us000_wkly <- 11714940541109 / bls_us000_emp / 52                    # about $1,454 / week

# Same metric rebuilt from our county rows (all-industry total rows, before step 3 drops them)
qcew_total_rows <- qcew_step2 |> filter(str_detect(industry_label, "^Total"))
our_us_emp  <- sum(qcew_total_rows$annual_avg_emplvl)
our_us_wkly <- sum(qcew_total_rows$total_annual_wages) / (52 * our_us_emp)

us000_check <- sprintf(
  "BLS US000 check (all industries, 2024): our county-summed weighted wage is %s/week vs. BLS's published %s/week (%+.1f%%), covering %.1f%% of national jobs. The small gap comes from counties BLS suppresses for confidentiality, unknown-county (999) rows, and territories, which are in US000 but not in our county file.",
  dollar(our_us_wkly, accuracy = 1), dollar(bls_us000_wkly, accuracy = 1),
  100 * (our_us_wkly / bls_us000_wkly - 1), 100 * our_us_emp / bls_us000_emp)

# --- END STEP 1b -------------------------------------------------------------

# TODO: Replace with real dropdown choices from your cleaned dataset (e.g., sort(unique(qcew_clean$industry_clean)))
filter_choices <- c("TODO: Load your data in STEP 1")
filter_choices <- sort(unique(qcew_clean$industry_clean))

# ==============================================================================
# TODO (STEP 2): RUN YOUR STATISTICAL HYPOTHESIS TEST (Task 5A)
# ==============================================================================
# Run your Module 18 statistical hypothesis test here (t.test, aov, chisq.test,
# or cor.test). Note: Linear regression model building (lm()) goes LAST in
# STEP 7 at the bottom of server(), after your EDA charts!
#
# Pattern:
#   my_test <- aov(your_outcome ~ your_group, data = your_clean_df)  # or t.test / chisq.test / cor.test
#   my_test_summary <- broom::tidy(my_test)
# --- YOUR CODE HERE (STEP 2: Statistical Hypothesis Test) --------------------
# ---- Q1 (Time): pre- vs post-COVID, Welch two-sample t-tests -----------------
# 2020 is excluded: it is the shock year itself (composition effect), not "before" or "after".
q1_test_df <- ts_wide |>
  filter(year(date) != 2020) |>
  mutate(period = factor(if_else(year(date) <= 2019, "Pre-COVID", "Post-COVID"),
                         levels = c("Pre-COVID", "Post-COVID")))

q1_growth_test   <- t.test(real_yoy  ~ period, data = q1_test_df)       # main test (Welch); 2015 YoY NAs dropped
q1_level_test    <- t.test(real_wage ~ period, data = q1_test_df)       # supporting test
q1_growth_wilcox <- wilcox.test(real_yoy ~ period, data = q1_test_df)   # robustness: no normality assumption

# sample sizes per group (Pre first, Post second)
q1_n <- q1_test_df |>
  summarise(growth = sum(!is.na(real_yoy)), level = sum(!is.na(real_wage)), .by = period) |>
  arrange(period)


# --- END STEP 2 --------------------------------------------------------------


# ==============================================================================
# 3. USER INTERFACE (UI) - 3-TAB LAYOUT WITH ALL CSS PRE-BUILT
# ==============================================================================
ui <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(title = "BLS Final Project", titleWidth = 260),
  
  dashboardSidebar(
    width = 260,
    div(class = "sidebar-section-label", "Navigation"),
    sidebarMenu(
      id = "tabs",
      menuItem("Overview & Data Audit",  tabName = "overview", icon = icon("info-circle")),
      menuItem("Data Story & Charts",    tabName = "charts",   icon = icon("chart-bar")),
      menuItem("Test, lm() & Predictor", tabName = "model",    icon = icon("calculator"))
    ),
    
    # --- Sidebar Filters for Tab 2 (Charts) ---
    # TODO (STEP 4A): Customize these inputs to match your chosen focus area & charts
    conditionalPanel(
      condition = "input.tabs == 'charts'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("sliders-h"), " Chart Filters"),
        selectInput("selected_industry", "Category / Sector Filter", choices = filter_choices),
        sliderInput("min_emp", "Minimum County Employment", min = 0, max = 5000, value = 50, step = 50),
        dateRangeInput("date_range", "Time Window (Q1 charts)",
                       start = min(ts_wide$date), end = max(ts_wide$date),
                       min   = min(ts_wide$date), max = max(ts_wide$date),
                       format = "yyyy-mm", startview = "year")
      )
    ),
    
    # --- Sidebar Note for Tab 3 (Model) ---
    conditionalPanel(
      condition = "input.tabs == 'model'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("chart-line"), " Task 5 Model Summary"),
        p("After exploring the EDA charts, inspect your hypothesis test, fit lm() in STEP 7, review diagnostics, and test live predictions on this tab.",
          style = "font-size: 12px; color: #475569; margin-bottom: 0;")
      )
    ),
    
    div(
      class = "sidebar-footer-note",
      "Source: U.S. Bureau of Labor Statistics (BLS)."
    )
  ),
  
  dashboardBody(
    # --------------------------------------------------------------------------
    # PRE-BUILT RESPONSIVE CSS & JS (OPTIONAL TO EDIT)
    # You are welcome to customize or build a different dashboard layout,
    # but it is not required. Fixes: (1) Side-by-side equal-height KPI cards,
    # (2) Smooth scrolling when sidebar opens, (3) Overlay sidebar on narrow
    # screens so plots never clip, and (4) Auto-resize plots on sidebar toggle.
    # --------------------------------------------------------------------------
    tags$head(
      tags$style(HTML("
        /* Modern clean header & light pill-based sidebar navigation */
        .skin-blue .main-header .logo {
          background-color: #1e3a5f;
          font-weight: 700;
          letter-spacing: -0.01em;
          border-right: 1px solid rgba(255, 255, 255, 0.08);
        }
        .skin-blue .main-header .logo:hover { background-color: #172e4d; }
        .skin-blue .main-header .navbar {
          background-color: #1e3a5f;
          box-shadow: 0 1px 4px rgba(15, 23, 42, 0.12);
        }
        .skin-blue .main-header .navbar .sidebar-toggle:hover { background-color: #172e4d; }

        .skin-blue .main-sidebar,
        .skin-blue .left-side {
          background-color: #ffffff !important;
          border-right: 1px solid #e2e8f0;
          color: #334155;
        }
        .sidebar-section-label {
          padding: 16px 18px 6px 18px;
          font-size: 11px;
          font-weight: 700;
          letter-spacing: 0.08em;
          text-transform: uppercase;
          color: #94a3b8;
        }
        .skin-blue .sidebar-menu { padding: 0 10px; }
        .skin-blue .sidebar-menu > li { margin-bottom: 4px; }
        .skin-blue .sidebar-menu > li > a {
          color: #334155;
          font-size: 13.5px;
          font-weight: 500;
          border-left: none !important;
          border-radius: 8px;
          padding: 10px 12px;
          transition: background-color 0.15s ease, color 0.15s ease;
        }
        .skin-blue .sidebar-menu > li > a .fa,
        .skin-blue .sidebar-menu > li > a .fas,
        .skin-blue .sidebar-menu > li > a .far {
          width: 20px;
          color: #64748b;
          margin-right: 6px;
        }
        .skin-blue .sidebar-menu > li:hover > a {
          background-color: #f1f5f9 !important;
          color: #0f172a !important;
        }
        .skin-blue .sidebar-menu > li.active > a {
          background-color: #eff6ff !important;
          color: #1d4ed8 !important;
          font-weight: 600;
          box-shadow: inset 3px 0 0 #2563eb;
        }
        .skin-blue .sidebar-menu > li.active > a .fa,
        .skin-blue .sidebar-menu > li.active > a .fas,
        .skin-blue .sidebar-menu > li.active > a .far {
          color: #2563eb;
        }
        .sidebar-filter-card {
          background-color: #f8fafc;
          border: 1px solid #e2e8f0;
          border-radius: 10px;
          margin: 14px 12px 10px 12px;
          padding: 12px 12px 6px 12px;
          color: #1e293b;
        }
        .sidebar-card-title {
          font-size: 11.5px;
          font-weight: 700;
          text-transform: uppercase;
          letter-spacing: 0.06em;
          color: #475569;
          margin-bottom: 10px;
          padding-bottom: 6px;
          border-bottom: 1px solid #e2e8f0;
        }
        .sidebar-filter-card .shiny-input-container {
          padding: 0 !important;
          margin-bottom: 12px !important;
          width: 100% !important;
        }
        .sidebar-filter-card label,
        .sidebar-filter-card .control-label {
          color: #334155 !important;
          font-size: 12.5px;
          font-weight: 600;
        }
        .sidebar-filter-card .radio label,
        .sidebar-filter-card .checkbox label {
          font-weight: 400;
          color: #334155 !important;
        }
        .sidebar-footer-note {
          margin: 14px 14px 20px 14px;
          padding-top: 12px;
          border-top: 1px solid #e2e8f0;
          font-size: 11.5px;
          line-height: 1.45;
          color: #64748b;
        }

        .kpi-row {
          display: flex;
          flex-wrap: nowrap;
          gap: 14px;
          margin: 0 0 18px 0;
          align-items: stretch;
        }
        .kpi-row > div {
          flex: 1 1 0;
          min-width: 0;
          width: auto !important;
          float: none !important;
          padding: 0 !important;
          display: flex;
        }
        .kpi-row .shiny-html-output > div {
          width: 100% !important;
          float: none !important;
          padding: 0 !important;
        }
        .kpi-row .small-box {
          width: 100%;
          margin-bottom: 0 !important;
          display: flex;
          flex-direction: column;
          justify-content: space-between;
        }
        .kpi-row .small-box .inner { padding: 12px 14px; }
        .kpi-row .small-box h3 {
          font-size: clamp(18px, 2vw, 28px);
          margin: 0 0 6px 0;
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
        }
        .kpi-row .small-box p { font-size: 13px; margin: 0; line-height: 1.3; }
        @media (max-width: 680px) {
          .kpi-row { flex-wrap: wrap; }
          .kpi-row > div { flex: 1 1 46%; }
        }

        html, body {
          height: auto !important;
          min-height: 100%;
          overflow-y: auto !important;
          overflow-x: hidden;
        }
        .wrapper {
          height: auto !important;
          min-height: 100vh;
          overflow: visible !important;
        }
        .main-header { position: fixed; top: 0; left: 0; right: 0; z-index: 1050; }
        .main-sidebar {
          position: fixed !important;
          top: 0; bottom: 0;
          overflow-y: auto !important;
          z-index: 1040;
        }
        .content-wrapper, .right-side {
          padding-top: 50px;
          min-height: 100vh !important;
          height: auto !important;
          overflow-x: auto !important;
          overflow-y: visible !important;
          box-sizing: border-box;
        }
        @media (min-width: 768px) {
          .content-wrapper, .right-side { margin-left: 260px; }
          .sidebar-collapse .content-wrapper,
          .sidebar-collapse .right-side { margin-left: 0 !important; }
        }
        @media (max-width: 767px) {
          body.sidebar-open { overflow-y: auto !important; }
          .sidebar-open .content-wrapper,
          .sidebar-open .right-side {
            -webkit-transform: none !important;
            transform: none !important;
            margin-left: 0 !important;
          }
          .sidebar-open .main-sidebar { box-shadow: 4px 0 18px rgba(0, 0, 0, 0.35); }
          .content-wrapper, .right-side { padding-top: 100px; }
        }

        .box-body {
          overflow-x: auto;
          -webkit-overflow-scrolling: touch;
        }
        .shiny-plot-output {
          width: 100% !important;
          max-width: 100% !important;
          overflow-x: auto !important;
          -webkit-overflow-scrolling: touch;
        }
        .shiny-plot-output img {
          min-width: 480px;
          width: 100%;
          height: auto !important;
          display: block;
        }
      ")),
      tags$script(HTML("
        $(document).on('click', '.sidebar-toggle', function() {
          setTimeout(function() { $(window).trigger('resize'); }, 350);
        });
      "))
    ),
    
    tabItems(
      # =======================================================================
      # TAB 1: OVERVIEW & DATA AUDIT (Task 1 & Task 2)
      # TODO (STEP 3): Replace the title, lens, and research questions below
      # =======================================================================
      tabItem(
        tabName = "overview",
        fluidRow(
          box(
            width = 12, status = "primary",
            # h3("TODO: Your Project Title Here (BLS Labor Market Data Story)", style = "margin-top: 0; font-weight: 600;"),
            h3("WAGES — what shapes how much U.S. workers earn?", style = "margin-top: 0; font-weight: 600;"),
            
            # p("TODO: Briefly state your Task 1 Focus Area (e.g., Wages/Inflation/Turnover, Industry Spotlight, Geographic Divide, or Career Earnings) and which 2+ BLS datasets you are analyzing.",
            #   style = "color: #4a5568;"),
            # tags$ol(
            #   tags$li("TODO: Research Question 1..."),
            #   tags$li("TODO: Research Question 2..."),
            #   tags$li("TODO: Research Question 3...")
            p("Focus Area: Wages. Using two BLS datasets — monthly national time series (bls_timeseries.csv, 2015–2025) and 2024 county-level wages (bls_qcew_county.csv) — we examine how U.S. wages changed over time and how they differ across places and business sizes.",
              style = "color: #4a5568;"),
            tags$ol(
              tags$li(tags$b("Time: "),
                      "How has U.S. wage growth changed over time after adjusting for inflation, especially during the COVID-19 pandemic?"),
              tags$li(tags$b("Place: "),
                      "Do average weekly wages differ significantly across U.S. regions (Northeast / Midwest / South / West), and does the gap depend on industry?"),
              tags$li(tags$b("Business size: "),
                      "Within the same region, do counties with larger businesses (more workers per establishment) pay significantly higher weekly wages?")
            )
          )
        ),
        
        # Side-by-side KPI cards (always use width = NULL inside .kpi-row)
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_overview_1", width = NULL),
          valueBoxOutput("kpi_overview_2", width = NULL),
          valueBoxOutput("kpi_overview_3", width = NULL)
        ),
        
        fluidRow(
          box(
            title = "Data Cleaning & Audit Summary (Task 2)",
            status = "warning", solidHeader = TRUE, width = 6,
            p("How we checked and cleaned each dataset at app startup (before ui/server)."),
            tableOutput("audit_table")
          ),
          box(
            title = "Engineered Features Summary (Task 2)",
            status = "success", solidHeader = TRUE, width = 6,
            p("Derived variables created for our Time, Place, and Business-size questions."),
            tableOutput("features_table")
          )
        )
      ),
      
      # =======================================================================
      # TAB 2: INTERACTIVE DATA STORY & CHARTS (Task 3 + Task 4: 6+ Chart Types)
      # TODO (STEP 4B): Wire your 6+ distinct ggplot2 charts & written insights
      # =======================================================================
      tabItem(
        tabName = "charts",
        # Task 3 Weighted vs. Unweighted KPIs
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_total_emp", width = NULL),
          valueBoxOutput("kpi_weighted_avg", width = NULL),
          valueBoxOutput("kpi_unweighted_med", width = NULL)
        ),
        
        # Chart 1 + Task 3 Summary Table
        fluidRow(
          box(
            title = "Chart 1 (Task 3): Typical County vs. Typical Worker (National)",
            status = "primary", solidHeader = TRUE, width = 7,
            plotOutput("chart_1", height = 340),
            p(tags$b("Insight: "),
              "In every industry the typical worker earns more than the typical county, because a few large, high-paying counties hold most of the jobs. ",
              "The gap is modest in Healthcare (about $1,039 vs. $1,250, +20%) and Retail (+24%), but huge in Information Tech & Media: ",
              "the median county pays about $1,343/week while the typical worker earns about $3,412 (+154%), showing that tech jobs are concentrated in a few metro counties.",
              style = "margin-top: 8px; color: #4a5568;"),
            p(tags$b("Verification: "), textOutput("us000_note", inline = TRUE),
              style = "margin-top: 4px; color: #4a5568; font-size: 13px;")
          ),
          box(
            title = "Task 3 Summary Table (Typical County vs. Typical Worker)",
            status = "info", solidHeader = TRUE, width = 5,
            tableOutput("task3_table")
          )
        ),
        
        # Charts 2 & 3
        fluidRow(
          box(
            title = "Chart 2 (Q1 Time): Did Pay Keep Up with Prices? (Index = 100)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_2", height = 330),
            p(tags$b("Insight: "),
              "From Jan 2015 to Dec 2025, nominal hourly pay rose about 50% while consumer prices rose about 39%, ",
              "so real (inflation-adjusted) pay grew only about 8%. Real pay spiked in spring 2020, when mostly ",
              "low-wage workers lost their jobs and the average rose (a composition effect), then fell through 2021–2022 ",
              "as inflation outpaced raises, before recovering in 2023–2025.",
              style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 3 (Q1 Time): Real Wage Growth by Month (YoY %)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_3", height = 330),
            p(tags$b("Insight: "),
              "Before COVID (2016–2019), real pay grew slowly, about +1% a year. It jumped to +7.8% in April 2020, ",
              "but only because low-wage jobs disappeared. From April 2021 to April 2023, real pay fell for 25 months ",
              "in a row (worst: −3.4% in April 2021, −3.3% in June 2022) as inflation outran raises. ",
              "Growth turned positive again in May 2023 and has stayed near +1% since.",
              style = "margin-top: 8px; color: #4a5568;")
          )
        ),
        
        # Charts 4 & 5
        fluidRow(
          box(
            title = "Chart 4 (Q2 Place): County Weekly Wages by Region",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_4", height = 330),
            p(tags$b("Insight: "),
              "(Default view: Healthcare Social Assistance; change the sector filter to compare.) In Healthcare & Social Assistance, the Northeast has the highest typical county wage (about $1,100 a week) and the Midwest and South the lowest (about $1,000), with the West in between. That gap of roughly $100 a week is small next to the spread within each region, where counties range from about $550 to over $1,800, so the regional boxes overlap heavily. In every region the employment-weighted mean (white diamond, about $1,150 to $1,170) sits above the median, because most workers live in higher-paying counties.",
              style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 5 (Q2 Place): Regional Wage Range by Industry",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_5", height = 330),
            p(tags$b("Insight: "),
              "The length of each bar is the regional gap, and it depends heavily on the industry. In Information Tech & Media, weighted weekly wages run from about $2,050 in the Midwest to about $4,870 in the West, a gap of more than 2x. In Retail Trade the bar is much shorter (about $730 to $885, roughly 20%), and in Healthcare & Social Assistance the four regions nearly overlap (about $1,227 to $1,271, under 4%). The West sits at or near the top and the Midwest at or near the bottom in all three industries, so the ranking of regions is fairly stable even though the size of the gap is not.",
              style = "margin-top: 8px; color: #4a5568;")
          )
        ),
        
        # Chart 6
        fluidRow(
          box(
            title = "Chart 6 (Q3 Business Size): Workplace Size vs. Weekly Wage",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 340),
            p(tags$b("Insight: "),
              "(Default view: Healthcare Social Assistance.) Within every region, counties with larger workplaces (more workers per establishment) tend to pay higher weekly wages, since all four fitted lines slope upward. The slope is steepest in the Midwest, where wages rise from about $650 at the smallest workplaces to about $1,150 at the largest, and flatter in the West and Northeast. The points are widely scattered around each line, so workplace size explains only part of the variation in wages. This is an association, not proof that bigger employers cause higher pay.",
              style = "margin-top: 8px; color: #4a5568;")
          ), 
          box(
            title = "Chart 7 (Q3 Business Size): Wage Premium by Size Quartile, Within Region & Industry",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_7", height = 340),
            p(tags$b("Insight: "),
              "After comparing each county only with others in the same industry and region, the bars for the smallest three size quartiles stay within about 5% of the median, while the tallest bar in every region is the largest 25% of workplaces. That top quartile earns about 13% to 27% more, with the biggest premium in the West (about +27%), then the Northeast (about +18%), the Midwest (about +15%) and the South (about +13%). So larger workplaces pay more even within the same industry and region, but the premium shows up only at the top end of the size range.",
              style = "margin-top: 8px; color: #4a5568;")
          )
        )
      ),
      
      # =======================================================================
      # TAB 3: HYPOTHESIS TEST, LINEAR MODEL (lm) & LIVE PREDICTOR (Task 5)
      # TODO (STEP 5): Update labels & prediction inputs to match your lm()
      # =======================================================================
      tabItem(
        tabName = "model",
        # Task 5A: Statistical Hypothesis Test
        fluidRow(
          box(
            title = "Task 5A: Statistical Hypothesis Test (t.test, aov, chisq.test, or cor.test)",
            status = "warning", solidHeader = TRUE, width = 12,
            p("We test whether COVID-19 changed U.S. real wages by comparing months before (2015–2019) and after (2021–2025) ",
              "the pandemic with Welch two-sample t-tests; 2020 is excluded as the shock year. Caveat: monthly values are ",
              "autocorrelated (and YoY windows overlap), so these p-values are optimistic. A Wilcoxon rank-sum test checks that ",
              "the result does not depend on normality, but it also assumes independence, so both p-values are approximate."),
            tableOutput("hypothesis_test_table")
          )
        ),
        
        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Linear Regression Model (lm) & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            p("Target: log(annual_avg_wkly_wage). Predictors: log(workers_per_estab), region, and industry. Linear regression is appropriate because weekly wages are continuous, and the log-log form turns the right-skewed wage and workplace-size values into a roughly linear relationship, so the slope reads as an elasticity. Region and industry are included so the size effect is compared within the same region and industry.", style = "color: #4a5568;"),
            uiOutput("lm_equation")
          )
        ),
        
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_r2", width = NULL),
          valueBoxOutput("kpi_n", width = NULL),
          valueBoxOutput("kpi_fstat", width = NULL)
        ),
        
        # Live Prediction Inputs + Benchmark Plot
        fluidRow(
          box(
            title = "Enter Values for Live Prediction (predict())",
            status = "primary", solidHeader = TRUE, width = 4,
            selectInput("pred_industry", "Category / Sector", choices = filter_choices),
            selectInput("pred_region", "Region", choices = c("Midwest", "Northeast", "South", "West")),
            sliderInput("pred_wpe", "Workers per Establishment", min = 2, max = 250, value = 25)
          ),
          box(
            title = "Live Prediction & Benchmark Comparison",
            status = "primary", solidHeader = TRUE, width = 8,
            plotOutput("pred_plot", height = 290),
            tableOutput("pred_table")
          )
        ),
        
        # Coefficient Table + Trend & Residual Diagnostics
        fluidRow(
          box(
            title = "OLS Coefficient Table (broom::tidy)",
            status = "info", solidHeader = TRUE, width = 12,
            tableOutput("lm_coef_table")
          )
        ),
        
        fluidRow(
          box(
            title = "Linear Trend Plot (geom_smooth(method = 'lm'))",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_trend_plot", height = 330),
            p(tags$b("Insight: "), "Pooling all three industries, the line slopes slightly downward, because Retail has large workplaces but low pay, which drags the pooled trend down. Once the model holds industry and region fixed, the workplace-size slope turns positive (see the coefficient table): within the same industry and region, larger workplaces pay more. This sign flip is an example of Simpson's paradox and is why region and industry are in the model.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 330),
            p(tags$b("Diagnostics & Limitations: "), "Linearity: residuals are centered around zero with no curve, so the log-log form fits reasonably. Clusters: the left cloud is Retail (lower predicted wages) and the right cloud is Healthcare and Tech, which is expected because industry is a dummy variable. Spread: the right cloud is wider and has more large positive outliers (high-paying tech counties), so variance is not perfectly constant and standard errors may be a bit optimistic. Limitations: one year (2024) of county averages, so this shows association, not causation; it leaves out cost of living, occupation mix and education; and back-transforming with exp() gives a typical (geometric-mean) wage rather than the exact average.", style = "margin-top: 8px; color: #4a5568;"))
        )
      )
    )
  )
)

# ==============================================================================
# TODO (STEP 6): FILL IN YOUR SERVER LOGIC (REACTIVES, CHARTS, TABLES, PREDICT)
# ==============================================================================
server <- function(input, output, session) {
  
  # --- TAB 1 OUTPUTS (Overview & Data Audit) ---------------------------------
  output$kpi_overview_1 <- renderValueBox({
    valueBox(comma(nrow(qcew_clean)),
             paste0("QCEW county-industry rows (", comma(n_counties_total), " counties, 2024)"),
             color = "light-blue", width = NULL)
  })
  output$kpi_overview_2 <- renderValueBox({
    valueBox(nrow(ts_wide),
             paste0("Months of time series (", format(min(ts_wide$date), "%b %Y"), " – ",
                    format(max(ts_wide$date), "%b %Y"), ")"),
             color = "teal", width = NULL)
  })
  output$kpi_overview_3 <- renderValueBox({
    first_rw <- ts_wide$real_wage[1]
    last_rw  <- ts_wide$real_wage[nrow(ts_wide)]
    valueBox(paste0(ifelse(last_rw >= first_rw, "+", ""), round(100 * (last_rw / first_rw - 1), 1), "%"),
             "Real hourly pay change, 2015 → 2025 (Dec 2025 $)",
             color = "purple", width = NULL)
  })
  
  # ---- Tab 1: Data Cleaning & Audit Summary (Task 2) ---------------------------
  output$audit_table <- renderTable({
    ts_audit <- tibble(
      `Audit Check` = c("Time series: missing values",
                        "Time series: mixed units in value"),
      Result = c(
        paste0(sum(is.na(ts_raw$value)), " NAs, all on 2025-10-01 (2025 shutdown, per BLS footnote); ",
               "filled with Sep/Nov average (CPI moved only +0.25%), flagged imputed"),
        paste0(n_distinct(ts_long$unit), " unit types (", paste(sort(unique(ts_long$unit)), collapse = "; "),
               "). Never plotted on one raw axis: shown as Index = 100, YoY %, or free-y facets")
      )
    )
    bind_rows(ts_audit, qcew_audit)   # time-series rows + QCEW rows
  }, striped = TRUE, width = "100%")
  
  # ---- Tab 1: Engineered Features Summary (Task 2) -----------------------------
  output$features_table <- renderTable({
    tibble(
      Feature = c("real_wage",
                  "yoy_pct / real_yoy",
                  "index (index_window())",
                  "era",
                  "quits_to_layoffs",
                  "month_lbl",
                  "imputed",
                  "workers_per_estab",
                  "region",
                  "industry_clean"),
      # TODO (A): add QCEW features here, e.g. "region", "workers_per_estab"
      Meaning = c("Hourly pay in Dec 2025 dollars (wage × CPI_base / CPI)",
                  "% change vs. the same month one year earlier",
                  "Each series = 100 at the start of the chart window",
                  "Period label: 2015–19 / 2020 / 2021–23 / 2024–25",
                  "JOLTS quits ÷ layoffs; > 1 means workers quit faster than they are laid off",
                  "Ordered month label (Jan–Dec) so heatmaps stay in calendar order",
                  "TRUE for the filled-in Oct 2025 month",
                  "Avg workplace size: county jobs ÷ number of establishments",
                  "U.S. Census region (Northeast / Midwest / South / West) via state FIPS",
                  "Readable industry label (underscores removed)")
    )
  }, striped = TRUE, width = "100%")
  
  # --- TAB 2 OUTPUTS (Interactive Explorer, Task 3 & 6+ Charts) --------------
  # TODO: Create a reactive() that filters your cleaned dataset using input$selected_industry / input$min_emp
  # filtered_data <- reactive({ ... })
  
  # Counties for the selected industry, respecting the sidebar slider
  county_sel <- reactive({
    qcew_clean |>
      filter(industry_clean == input$selected_industry,
             annual_avg_emplvl >= input$min_emp)
  })
  
  # Colorblind-safe (Okabe-Ito) palette for regions
  region_cols <- c(Northeast = "#0072B2", Midwest = "#009E73",
                   South = "#D55E00", West = "#E69F00")
  
  output$kpi_total_emp <- renderValueBox({
    df <- county_sel()
    req(nrow(df) > 0)
    valueBox(comma(sum(df$annual_avg_emplvl)),
             paste0("Jobs in ", input$selected_industry, " (", comma(nrow(df)), " counties)"),
             color = "light-blue", width = NULL)
  })
  
  output$kpi_weighted_avg <- renderValueBox({
    df <- county_sel()
    req(nrow(df) > 0)
    valueBox(dollar(weighted.mean(df$annual_avg_wkly_wage, df$annual_avg_emplvl)),
             "Weekly wage: employment-weighted mean (typical worker)",
             color = "teal", width = NULL)
  })
  
  output$kpi_unweighted_med <- renderValueBox({
    df <- county_sel()
    req(nrow(df) > 0)
    valueBox(dollar(median(df$annual_avg_wkly_wage)),
             "Weekly wage: unweighted median (typical county)",
             color = "purple", width = NULL)
  })
  
  output$task3_table <- renderTable({
    qcew_clean |>
      filter(annual_avg_emplvl >= input$min_emp) |>
      group_by(industry_clean) |>
      summarise(med = median(annual_avg_wkly_wage),
                wavg = weighted.mean(annual_avg_wkly_wage, annual_avg_emplvl),
                .groups = "drop") |>
      mutate(gap = 100 * (wavg / med - 1)) |>
      arrange(desc(gap)) |>
      transmute(Industry             = industry_clean,
                `Unweighted Median`  = dollar(med),
                `Weighted Average`   = dollar(wavg),
                `Gap (%)`            = paste0(round(gap, 1), "%"))
  }, striped = TRUE, width = "100%")
  
  # TODO: Replace each placeholder_plot(...) below with your real ggplot2 charts!
  output$us000_note <- renderText(us000_check)
  output$chart_1 <- renderPlot({
    df <- county_sel()
    req(nrow(df) > 0)
    
    stats <- tibble(
      stat  = c("Unweighted median\n(typical county)", "Employment-weighted mean\n(typical worker)"),
      value = c(median(df$annual_avg_wkly_wage),
                weighted.mean(df$annual_avg_wkly_wage, df$annual_avg_emplvl))
    )
    
    ggplot(df, aes(x = "All U.S. counties", y = annual_avg_wkly_wage)) +
      geom_violin(fill = "#0072B2", alpha = 0.25, color = NA) +
      geom_boxplot(width = 0.15, outlier.alpha = 0.3, fill = "white") +
      geom_point(data = stats, aes(y = value, shape = stat, fill = stat),
                 size = 4.5, color = "black", position = position_nudge(x = 0.3)) +
      geom_text(data = stats, aes(x = "All U.S. counties", y = value, label = dollar(value)),
                inherit.aes = FALSE, hjust = 0, nudge_x = 0.36, size = 3.6) +
      scale_y_log10(labels = dollar) +
      scale_shape_manual(values = c(21, 23), name = NULL) +
      scale_fill_manual(values = c("#E69F00", "#D55E00"), name = NULL) +
      labs(title = paste("County weekly wages:", input$selected_industry),
           subtitle = "Each county is one observation\nmarkers compare the typical county with the typical worker",
           x = NULL, y = "Average weekly wage (log scale)",
           caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024)") +
      theme_bls() +
      theme(axis.text.x = element_blank())
  }, res = 96)
  # output$chart_2 <- renderPlot({ placeholder_plot("TODO: Add Chart 2 (e.g., Indexed Line or Histogram + Density)") }, res = 96)
  # ---- Chart 2 (Q1): Index = 100 lines for nominal wage, CPI, real wage --------
  index_data <- reactive({
    req(input$date_range)
    index_window(ts_long, input$date_range[1], input$date_range[2]) |>
      filter(metric %in% c("Avg_Hourly_Earnings_Private", "CPI_All_Items", "real_wage"))
  })
  
  output$chart_2 <- renderPlot({
    df <- index_data()
    validate(need(n_distinct(df$date) >= 2, "Please select a window of at least 2 months."))
    
    covid_start <- as.Date("2020-03-01")
    covid_end   <- as.Date("2020-12-31")
    show_covid  <- input$date_range[1] <= covid_end && input$date_range[2] >= covid_start
    
    ggplot(df, aes(date, index, color = label)) +
      { if (show_covid) annotate("rect", xmin = max(covid_start, input$date_range[1]),
                                 xmax = min(covid_end, input$date_range[2]),
                                 ymin = -Inf, ymax = Inf, fill = "grey85", alpha = 0.5) } +
      geom_hline(yintercept = 100, linetype = "dashed", color = "grey50") +
      geom_line(linewidth = 1) +
      geom_point(data = filter(df, imputed, metric != "Avg_Hourly_Earnings_Private"),
                 shape = 21, fill = "white", size = 2.5, show.legend = FALSE) +
      scale_color_manual(values = c("Avg Hourly Earnings (Private)"     = "#0072B2",
                                    "CPI: All Items"                    = "#D55E00",
                                    "Real Hourly Earnings (Dec 2025 $)" = "#009E73")) +
      labs(title    = "Nominal pay vs. prices vs. real pay",
           subtitle = paste0("Index = 100 at ", format(min(df$date), "%b %Y\n"),
                             "grey band = 2020 COVID shock\n",
                             "open circle = Oct 2025 (interpolated CPI)"),
           x = NULL, y = "Index (start of window = 100)", color = NULL,
           caption = "Source: U.S. Bureau of Labor Statistics (CES & CPI-U). Real pay in Dec 2025 dollars.") +
      guides(color = guide_legend(nrow = 2)) +
      theme_bls()
  }, res = 96)
  # ---- Chart 3 (Q1): calendar heatmap of real wage YoY % -----------------------
  output$chart_3 <- renderPlot({
    req(input$date_range)
    df <- ts_wide |>
      filter(!is.na(real_yoy),
             date >= input$date_range[1], date <= input$date_range[2]) |>
      mutate(year = factor(year(date), levels = rev(sort(unique(year(date))))))
    validate(need(nrow(df) > 0, "No YoY data in this window (2015 has no prior-year baseline)."))
    
    lim <- max(abs(df$real_yoy))   # symmetric color scale around 0
    
    ggplot(df, aes(month_lbl, year, fill = real_yoy)) +
      geom_tile(color = "white", linewidth = 0.4) +
      geom_tile(data = filter(df, imputed), fill = NA, color = "black", linewidth = 0.7) +
      scale_fill_gradient2(low = "#B2182B", mid = "#F7F7F7", high = "#2166AC",
                           midpoint = 0, limits = c(-lim, lim),
                           labels = function(x) paste0(x, "%")) +
      labs(title    = "Real wage growth vs. same month a year earlier",
           subtitle = "Blue = real pay up | Red = real pay down\nblack outline = Oct 2025 (interpolated CPI)",
           x = NULL, y = NULL, fill = "Real YoY",
           caption = "Source: U.S. Bureau of Labor Statistics (CES & CPI-U)\n2015 omitted: no 2014 baseline for YoY") +
      theme_bls() +
      theme(panel.grid = element_blank(),
            legend.position = "right")
  }, res = 96)
  # ---- Chart 4 (Q2): wage distribution by region, selected industry ----------
  output$chart_4 <- renderPlot({
    df <- county_sel()
    req(nrow(df) > 0)
    
    wmeans <- df |>
      group_by(region) |>
      summarise(w_mean = weighted.mean(annual_avg_wkly_wage, annual_avg_emplvl),
                .groups = "drop")
    
    ggplot(df, aes(x = reorder(region, annual_avg_wkly_wage, median),
                   y = annual_avg_wkly_wage, fill = region)) +
      geom_violin(alpha = 0.35, color = NA) +
      geom_boxplot(width = 0.18, outlier.shape = NA, alpha = 0.8) +
      geom_point(data = wmeans, aes(x = region, y = w_mean),
                 inherit.aes = FALSE, shape = 23, size = 3.5,
                 fill = "white", color = "black") +
      scale_y_log10(labels = dollar) +
      scale_fill_manual(values = region_cols, guide = "none") +
      labs(title = str_wrap(paste("Weekly wages by region:", input$selected_industry), 45),
           subtitle = "Each county is one observation\ndiamond = employment-weighted mean",
           x = NULL, y = "Average weekly wage (log scale)",
           caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024)") +
      theme_bls()
  }, res = 96)
  
  # ---- Chart 5 (Q2): does the regional gap depend on industry? ---------------
  output$chart_5 <- renderPlot({
    d <- qcew_size |>
      group_by(industry_clean, region) |>
      summarise(w_wage = weighted.mean(annual_avg_wkly_wage, annual_avg_emplvl),
                .groups = "drop") |>
      mutate(industry_clean = str_wrap(industry_clean, 28))
    
    rng <- d |>
      group_by(industry_clean) |>
      summarise(lo = min(w_wage), hi = max(w_wage), .groups = "drop") |>
      mutate(gap_pct = 100 * (hi / lo - 1))
    
    lvls <- rng |> arrange(hi) |> pull(industry_clean)
    d   <- d   |> mutate(industry_clean = factor(industry_clean, levels = lvls))
    rng <- rng |> mutate(industry_clean = factor(industry_clean, levels = lvls))
    
    ggplot() +
      geom_segment(data = rng,
                   aes(x = lo, xend = hi, y = industry_clean, yend = industry_clean),
                   color = "grey60", linewidth = 1.6) +
      geom_point(data = d,
                 aes(x = w_wage, y = industry_clean, color = region),
                 size = 4.5) +
      geom_text(data = rng,
                aes(x = hi, y = industry_clean, label = paste0(round(gap_pct), "% gap")),
                hjust = -0.25, size = 3.6, color = "#4a5568") +
      scale_x_log10(labels = dollar, expand = expansion(mult = c(0.05, 0.45))) +
      scale_color_manual(values = region_cols, name = NULL) +
      labs(title = "Regional wage gap varies by industry",
           subtitle = "Dot = one region's employment-weighted wage\nbar = lowest to highest region",
           x = "Weighted average weekly wage (log scale)", y = NULL,
           caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024)\nCounties with 50+ employees in the industry") +
      theme_bls()
  }, res = 96)
  # ---- Chart 6 (Q3): workplace size vs. wage, fit within each region ---------
  output$chart_6 <- renderPlot({
    df <- county_sel()
    req(nrow(df) > 0)
    
    ggplot(df, aes(x = workers_per_estab, y = annual_avg_wkly_wage, color = region)) +
      geom_point(alpha = 0.35, size = 1.4) +
      geom_smooth(method = "lm", se = TRUE, linewidth = 1.1, alpha = 0.15) +
      scale_x_log10() +
      scale_y_log10(labels = dollar) +
      scale_color_manual(values = region_cols, name = NULL) +
      labs(title = paste0("Do larger workplaces pay more?\n", input$selected_industry),
           subtitle = "One line per region (fit on log-log scale)",
           x = "Workers per establishment (log scale)",
           y = "Average weekly wage (log scale)",
           caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024)") +
      theme_bls()
  }, res = 96)
  
  # ---- Chart 7 (Q3): size quartiles, controlling for industry and region -----
  output$chart_7 <- renderPlot({
    q_df <- qcew_size |>
      group_by(industry_clean, region) |>
      filter(n() >= 8) |>
      mutate(size_q   = ntile(workers_per_estab, 4),
             rel_wage = annual_avg_wkly_wage / median(annual_avg_wkly_wage)) |>
      ungroup() |>
      mutate(size_q = factor(size_q, levels = 1:4,
                             labels = c("Smallest 25%", "2nd", "3rd", "Largest 25%")))
    
    q_sum <- q_df |>
      group_by(region, size_q) |>
      summarise(premium = 100 * (mean(rel_wage) - 1), .groups = "drop")
    
    ggplot(q_sum, aes(x = region, y = premium, fill = size_q)) +
      geom_col(position = position_dodge(width = 0.8), width = 0.75) +
      geom_hline(yintercept = 0, color = "#4a5568") +
      geom_text(data = filter(q_sum, size_q == "Largest 25%"),
                aes(label = paste0(round(premium), "%")),
                position = position_dodge(width = 0.8), vjust = -0.5, size = 3.6) +
      scale_fill_brewer(palette = "Blues", name = "Workplace size quartile") +
      scale_y_continuous(labels = function(x) paste0(x, "%"),
                         expand = expansion(mult = c(0.08, 0.12))) +
      labs(title = "Wage premium by workplace-size quartile",
           subtitle = "Size quartiles and wages are both compared\nwithin the same industry and region",
           x = NULL, y = "Wage vs. industry-region median",
           caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024)\nCounties with 50+ employees in the industry") +
      theme_bls()
  }, res = 96)
  
  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
  output$hypothesis_test_table <- renderTable({
    fmt_p  <- function(p) if (p < 0.001) "< 0.001" else sprintf("= %.3f", p)
    decide <- function(p) if (p < 0.05) "Reject H0" else "Fail to reject H0"
    g  <- tidy(q1_growth_test)     # estimate1 = Pre mean, estimate2 = Post mean
    l  <- tidy(q1_level_test)
    wx <- tidy(q1_growth_wilcox)
    
    tibble(
      Test = c("Q1a: two-sample t-test (real wage growth, YoY %)",
               "Q1b: two-sample t-test (real hourly pay, Dec 2025 $)"),
      `H0 vs. H1` = c(
        "H0: average real-wage growth was the same before (2016–19) and after (2021–25) COVID. H1: it was different.",
        "H0: average real hourly pay was the same before (2015–19) and after (2021–25) COVID. H1: it was different."),
      `Statistic & p-value` = c(
        sprintf("Pre %+.2f%% (n = %d) vs. Post %+.2f%% (n = %d); t = %.2f, df = %.1f, p %s; 95%% CI of change [%+.2f, %+.2f] pp; Wilcoxon p %s",
                g$estimate1, q1_n$growth[1], g$estimate2, q1_n$growth[2],
                g$statistic, g$parameter, fmt_p(g$p.value), -g$conf.high, -g$conf.low, fmt_p(wx$p.value)),
        sprintf("Pre $%.2f (n = %d) vs. Post $%.2f (n = %d); t = %.2f, df = %.1f, p %s; 95%% CI of change [$%.2f, $%.2f]",
                l$estimate1, q1_n$level[1], l$estimate2, q1_n$level[2],
                l$statistic, l$parameter, fmt_p(l$p.value), -l$conf.high, -l$conf.low)),
      `Decision (α = 0.05)` = c(decide(g$p.value), decide(l$p.value)),
      `Plain-English Conclusion` = c(
        sprintf("Before COVID, real pay grew about %.2f%% a year; in 2021–2025 it averaged %+.2f%%, roughly %.1f percentage points slower each year. A gap this large is very unlikely to be random chance (p %s): post-COVID inflation measurably slowed real wage growth.",
                g$estimate1, g$estimate2, g$estimate1 - g$estimate2, fmt_p(g$p.value)),
        sprintf("After adjusting for inflation, average hourly pay was $%.2f higher in 2021–2025 than in 2015–2019 ($%.2f vs. $%.2f, p %s). So the level of real pay is higher (partly a holdover of the 2020 jump) even though its growth slowed.",
                l$estimate2 - l$estimate1, l$estimate2, l$estimate1, fmt_p(l$p.value)))
    )
  }, striped = TRUE, width = "100%")
  
  # ============================================================================
  # TODO (STEP 7 - LAST, AFTER EDA): MODEL BUILDING (lm()), DIAGNOSTICS & PREDICT
  # ============================================================================
  # Fit your linear regression model (lm()) right here OUTSIDE any reactive(),
  # so it runs once per session (after your EDA and hypothesis test) rather than
  # refitting on every slider change. Only put predict() inside a reactive().
  #
  # Pattern:
  #   my_lm        <- lm(your_y ~ your_x1 + your_x2, data = your_clean_df)
  #   my_lm_glance <- broom::glance(my_lm)
  #   my_lm_tidy   <- broom::tidy(my_lm)
  #   my_lm_aug    <- broom::augment(my_lm, data = your_clean_df)
  # --- YOUR CODE HERE (STEP 7: Fit lm() Model) --------------------------------
  qcew_model <- qcew_model_data <- qcew_clean %>% 
    filter(!is.na(annual_avg_wkly_wage), annual_avg_wkly_wage > 0, !is.na(workers_per_estab), workers_per_estab > 0,
      !is.na(annual_avg_estabs), annual_avg_estabs > 0, !is.na(region), !is.na(industry_clean)) %>% 
    mutate(region = factor(region), industry_clean = factor(industry_clean))
  
  
  
  my_lm <- lm(log(annual_avg_wkly_wage) ~ log(workers_per_estab) + region + industry_clean, data = qcew_model)
  
  my_lm_glance <- broom::glance(my_lm)
  
  my_lm_tidy <- broom::tidy(my_lm) %>%
    mutate(meaning = case_when(
      term == "(Intercept)" ~ "Baseline for the reference region and industry",
      term == "log(workers_per_estab)" ~ "Approximate percentage change in wages for a 1% increase in workers per establishment",
      startsWith(term, "region") ~ "Difference compared with the reference region",
      startsWith(term, "industry_clean") ~ "Difference compared with the reference industry",
      TRUE ~ "Model coefficient"
    ))
  
  my_lm_aug <- broom::augment(my_lm, data = qcew_model)
  
  lm_coef_meaning <- my_lm_tidy$meaning
  
  pred_ci <- reactive({
    user_row <- tibble(
      workers_per_estab = input$pred_wpe,
      industry_clean = factor(input$pred_industry, levels = levels(qcew_model$industry_clean)),
      region = factor(input$pred_region, levels = levels(qcew_model$region))
    )
    prediction <- predict(my_lm, newdata = user_row, interval = "confidence")
    exp(prediction)
  })
  
  
  
  # --- END STEP 7 -------------------------------------------------------------
  
  fmt_p_val <- function(p) if_else(p < 0.001, "< 0.001", as.character(round(p, 3)))

  output$kpi_r2    <- renderValueBox({
    valueBox(paste0(round(my_lm_glance$r.squared, 3), " / ", round(my_lm_glance$adj.r.squared, 3)),
             "R² / Adjusted R² (share of log-wage variation explained)", color = "light-blue", width = NULL)
  })
  output$kpi_n     <- renderValueBox({
    valueBox(comma(nobs(my_lm)), "Model Sample Size (N county-industry rows)", color = "teal", width = NULL)
  })
  output$kpi_fstat <- renderValueBox({
    valueBox(paste0("F = ", comma(round(my_lm_glance$statistic, 1)), ", p ", fmt_p_val(my_lm_glance$p.value)),
             paste0("F-statistic & p-value (RSE = ", round(my_lm_glance$sigma, 3), " log points)"),
             color = "green", width = NULL)
  })

  # Fitted equation with the actual estimates (reference groups = first factor level)
  output$lm_equation <- renderUI({
    b <- setNames(round(coef(my_lm), 3), names(coef(my_lm)))
    terms <- names(b)[-1] |>
      str_replace("^log\\(workers_per_estab\\)$", "log(workers_per_estab)") |>
      str_replace("^region", "Region: ") |>
      str_replace("^industry_clean", "Industry: ")
    rhs <- paste0(sprintf("%+.3f", b[-1]), " × [", terms, "]", collapse = " ")
    p(tags$b("Fitted equation: "),
      tags$code(paste0("log(weekly wage) = ", b[1], " ", rhs)),
      tags$br(),
      tags$small(paste0("Reference groups: Region = ", levels(qcew_model$region)[1],
                        ", Industry = ", levels(qcew_model$industry_clean)[1],
                        ". Region/Industry terms are 1 for that group and 0 otherwise.")),
      style = "color: #4a5568;")
  })

  output$lm_coef_table <- renderTable({
    my_lm_tidy |>
      mutate(meaning = case_when(
        term == "(Intercept)" ~
          sprintf("Predicted log wage for a %s county in %s with 1 worker per establishment (exp = %s/week); a baseline, not a real county",
                  levels(qcew_model$industry_clean)[1], levels(qcew_model$region)[1], dollar(exp(estimate))),
        term == "log(workers_per_estab)" ~
          sprintf("A 1%% larger average workplace is linked to about %.2f%% higher weekly wages; doubling workplace size → about %+.1f%%, holding region and industry fixed",
                  estimate, 100 * (2^estimate - 1)),
        startsWith(term, "region") ~
          sprintf("Counties in the %s pay about %+.1f%% vs. the %s, same industry and workplace size",
                  str_remove(term, "^region"), 100 * (exp(estimate) - 1), levels(qcew_model$region)[1]),
        startsWith(term, "industry_clean") ~
          sprintf("%s pays about %+.1f%% vs. %s, same region and workplace size",
                  str_remove(term, "^industry_clean"), 100 * (exp(estimate) - 1), levels(qcew_model$industry_clean)[1]),
        TRUE ~ meaning
      )) |>
      transmute(Term = term,
                Estimate = round(estimate, 3),
                `Std. Error` = round(std.error, 4),
                `t-statistic` = round(statistic, 2),
                `p-value` = fmt_p_val(p.value),
                `Plain-English Meaning` = meaning)
  }, striped = TRUE, width = "100%", digits = 3)
  

  
  output$pred_table <- renderTable({
    prediction <- pred_ci()
    
    benchmark <- median(qcew_model$annual_avg_wkly_wage[
      qcew_model$region == input$pred_region &
        qcew_model$industry_clean == input$pred_industry
    ], na.rm = TRUE)

    tibble(Metric = c("Predicted weekly wage",
                      "95% confidence interval (mean wage)",
                      paste0("Benchmark: median county wage (", input$pred_industry, ", ", input$pred_region, ")"),
                      "Benchmark comparison"),
           Value = c(dollar(prediction[1]),
                     paste(dollar(prediction[2]), "to", dollar(prediction[3])),
                     if (is.na(benchmark)) "No matching data" else dollar(benchmark),
                     if (is.na(benchmark)) "No matching data"
                     else sprintf("%s the group median by %s (%+.1f%%)",
                                  if (prediction[1] > benchmark) "Above" else "Below",
                                  dollar(abs(prediction[1] - benchmark)),
                                  100 * (prediction[1] / benchmark - 1)))
    )
  }, striped = TRUE, width = "100%")
  
  
  
  
  
  
  
  output$pred_plot <- renderPlot({
    prediction <- pred_ci()
    
    qcew_model %>%
      filter(region == input$pred_region,
             industry_clean == input$pred_industry) %>%
      ggplot(aes(x = annual_avg_wkly_wage)) +
      geom_histogram(bins = 30, fill = "steelblue", color = "white") +
      geom_vline(xintercept = prediction[1, "fit"], color = "red", linetype = "dashed") +
      scale_x_continuous(labels = dollar) +
      labs(title = str_wrap(paste0("County wages: ", input$pred_industry, ", ", input$pred_region), 60),
           subtitle = "Bars = actual counties; red dashed line = model prediction",
           x = "Average weekly wage ($)", y = "Number of counties",
           caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024)") +
      theme_bls()
  }, res = 96)  
  
  
  output$lm_trend_plot <- renderPlot({
    ggplot(qcew_model, aes(x = log(workers_per_estab), y = log(annual_avg_wkly_wage))) +
      geom_point(alpha = 0.3) +
      geom_smooth(method = "lm", color = "red") +
      labs(title = "Workers per establishment vs. weekly wage",
           subtitle = "All counties and industries pooled (log-log scale)",
           x = "log(workers per establishment)", y = "log(average weekly wage)",
           caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024)") +
      theme_bls()
  }, res = 96)  
  
  
  
output$lm_resid_plot <- renderPlot({
  ggplot(my_lm_aug, aes(x = .fitted, y = .resid)) +
    geom_point(alpha = 0.3) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
    labs(title = "Residuals vs. fitted values",
         subtitle = "Points should scatter evenly around 0 with no pattern",
         x = "Fitted log(weekly wage)", y = "Residual (log points)",
         caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024)") +
    theme_bls()
}, res = 96)}

# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)