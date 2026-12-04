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

# 1b. Data audit, cleaning, and feature engineering (Task 2)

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


# ---- Task 3 benchmark: BLS published national total (US000) -------------------
# fetch_bls_data.R drops the US000 row (to avoid double counting), so we hard-code BLS's
# published 2024 national total here for verification only (no live API call in app.R).
# Source: BLS QCEW, Employment and Wages Annual Averages 2024, chart data
#   https://www.bls.gov/cew/publications/employment-and-wages-annual-averages/2024/chart-data.htm
#   Nation, Total Covered, Total all industries: employment 154,990,441; total wages $11,714,940,541,109
bls_us000_emp   <- 154990441
bls_us000_wages <- 11714940541109
bls_us000_wkly  <- bls_us000_wages / bls_us000_emp / 52                 # ~ $1,454 / week

# Same metric rebuilt from our county rows (all-industry total rows, all ownerships)
qcew_total_rows <- qcew_step2 |> filter(str_detect(industry_label, "^Total"))
our_us_wkly     <- sum(qcew_total_rows$total_annual_wages) / sum(qcew_total_rows$annual_avg_emplvl) / 52
our_us_emp      <- sum(qcew_total_rows$annual_avg_emplvl)
us000_check <- sprintf(
  "BLS US000 check (all industries, 2024): our county-summed employment-weighted wage is %s/week vs. BLS published %s/week (%+.1f%%), covering %.1f%% of national jobs. The small gap comes from rows we drop (unknown-county 999 codes, territories, BLS-suppressed counties).",
  dollar(our_us_wkly, accuracy = 1), dollar(bls_us000_wkly, accuracy = 1),
  100 * (our_us_wkly / bls_us000_wkly - 1), 100 * our_us_emp / bls_us000_emp)

# ---- Modeling sample for Q2/Q3 tests and lm() ------------------------------------
# Employment floor of 50 jobs: very small county-industry cells have noisy averages.
model_floor <- 50
qcew_model <- qcew_clean |>
  filter(annual_avg_emplvl >= model_floor) |>
  mutate(region         = factor(region, levels = c("Midwest", "Northeast", "South", "West")),
         industry_clean = factor(industry_clean),
         log_wage       = log(annual_avg_wkly_wage),
         log_wpe        = log(workers_per_estab))

# --- END STEP 1b -------------------------------------------------------------

filter_choices <- sort(unique(qcew_clean$industry_clean))
region_choices <- c("Midwest", "Northeast", "South", "West")

# ==============================================================================
# STEP 2: STATISTICAL HYPOTHESIS TESTS (Task 5A)
# ==============================================================================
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

q1_n <- q1_test_df |>
  summarise(growth = sum(!is.na(real_yoy)), level = sum(!is.na(real_wage)), .by = period) |>
  arrange(period)

# ---- Q2 (Place): two-way ANOVA, log weekly wage ~ region * industry ------------
# log() because county wages are right-skewed; the interaction term tests
# "does the regional gap depend on industry?"
q2_anova <- aov(log_wage ~ region * industry_clean, data = qcew_model)
q2_tidy  <- tidy(q2_anova)

# ---- Q3 (Business size): within-group correlation test ------------------------
# Compare counties inside the SAME region x industry: subtract each group's mean
# so region/industry pay differences don't drive the correlation.
q3_df <- qcew_model |>
  group_by(region, industry_clean) |>
  mutate(wage_dev = log_wage - mean(log_wage),
         size_dev = log_wpe  - mean(log_wpe)) |>
  ungroup()
q3_cor <- cor.test(q3_df$size_dev, q3_df$wage_dev)

# --- END STEP 2 --------------------------------------------------------------


# ==============================================================================
# 3. USER INTERFACE (UI) - 3-TAB LAYOUT WITH ALL CSS PRE-BUILT
# ==============================================================================
ui <- dashboardPage(
  skin = "blue",

  dashboardHeader(title = "U.S. Wages Data Story", titleWidth = 260),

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
    conditionalPanel(
      condition = "input.tabs == 'charts'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("sliders-h"), " Chart Filters"),
        dateRangeInput("date_range", "Time Window (Q1 Time charts 2, 3, 6)",
                       start = min(ts_wide$date), end = max(ts_wide$date),
                       min   = min(ts_wide$date), max = max(ts_wide$date),
                       format = "yyyy-mm", startview = "year"),
        selectInput("selected_industry", "Industry (Q2/Q3 charts 1, 4, 5)", choices = filter_choices),
        sliderInput("min_emp", "Minimum County Employment (charts 1, 4, 5)",
                    min = 0, max = 5000, value = 50, step = 50)
      )
    ),

    # --- Sidebar Note for Tab 3 (Model) ---
    conditionalPanel(
      condition = "input.tabs == 'model'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("chart-line"), " Task 5 Model Summary"),
        p("Top: hypothesis tests for Q1 (time), Q2 (place) and Q3 (business size). Bottom: lm() of county weekly wages with diagnostics and a live predictor.",
          style = "font-size: 12px; color: #475569; margin-bottom: 0;")
      )
    ),

    div(
      class = "sidebar-footer-note",
      "Source: U.S. Bureau of Labor Statistics (BLS): CES, CPI-U, JOLTS, LAUS time series (2015–2025) and QCEW county data (2024)."
    )
  ),

  dashboardBody(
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
      # =======================================================================
      tabItem(
        tabName = "overview",
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("WAGES — what shapes how much U.S. workers earn?", style = "margin-top: 0; font-weight: 600;"),
            p("Focus Area: Wages. Using two BLS datasets — monthly national time series (bls_timeseries.csv, 2015–2025) ",
              "and 2024 county-level wages (bls_qcew_county.csv) — we examine how U.S. wages changed over time and how ",
              "they differ across places and business sizes.",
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
      # TAB 2: INTERACTIVE DATA STORY & CHARTS (Task 3 + Task 4: 6 Chart Types)
      # =======================================================================
      tabItem(
        tabName = "charts",
        # Task 3 Weighted vs. Unweighted KPIs (react to industry + min employment)
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_total_emp", width = NULL),
          valueBoxOutput("kpi_weighted_avg", width = NULL),
          valueBoxOutput("kpi_unweighted_med", width = NULL)
        ),

        # Chart 1 + Task 3 Summary Table
        fluidRow(
          box(
            title = "Chart 1 (Q2 Place, Task 3): Typical County vs. Typical Worker by Region",
            status = "primary", solidHeader = TRUE, width = 7,
            plotOutput("chart_1", height = 340),
            p(tags$b("Insight: "),
              "In every industry the typical worker earns more than the typical county, because big, high-paying counties hold most of the jobs. ",
              "The gap is modest in Healthcare and Retail (about 8–26%) but enormous in Information (Tech & Media): in the West the median county ",
              "pays about $1,494/week while the typical Tech & Media worker earns about $4,872 (+226%), as jobs cluster in a few metro counties.",
              style = "margin-top: 8px; color: #4a5568;"),
            p(tags$b("Verification: "), textOutput("us000_note", inline = TRUE),
              style = "margin-top: 4px; color: #4a5568; font-size: 13px;")
          ),
          box(
            title = "Task 3 Summary Table (Typical County vs. Typical Worker)",
            status = "info", solidHeader = TRUE, width = 5,
            p("Selected industry, counties at or above the minimum-employment slider.", style = "color: #4a5568;"),
            tableOutput("task3_table")
          )
        ),

        # Charts 2 & 3 (Q1 Time)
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

        # Charts 4 & 5 (Q2 Place, Q3 Business size)
        fluidRow(
          box(
            title = "Chart 4 (Q2 Place): Does the Regional Gap Depend on Industry?",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_4", height = 330),
            p(tags$b("Insight: "),
              "Each bar runs from the typical county (median) to the typical worker (employment-weighted average). ",
              "Healthcare and Retail look similar in every region, but Tech & Media pay jumps from about $2,050/week (Midwest) ",
              "to about $4,870 (West). The selected industry is highlighted. The two-way ANOVA on Tab 3 confirms the regional gap depends on industry.",
              style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 5 (Q3 Business Size): Bigger Workplaces, Higher Pay?",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_5", height = 330),
            p(tags$b("Insight: "),
              "Within the same region, counties whose businesses are larger (more workers per establishment) tend to pay more. ",
              "The link is strongest in Retail (r ≈ 0.55 after removing region/industry averages) and Healthcare (r ≈ 0.36), ",
              "and weak in Tech & Media (r ≈ 0.10), where location matters far more than workplace size.",
              style = "margin-top: 8px; color: #4a5568;")
          )
        ),

        # Chart 6 (Q1 Time: why did pay move?)
        fluidRow(
          box(
            title = "Chart 6 (Q1 Time): Worker Bargaining Power — Quits per Layoff by Year",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 340),
            p(tags$b("Insight: "),
              "Before COVID, workers quit about 1.6–1.9 times as often as they were laid off. In 2020 layoffs spiked (April 2020: only 0.22 quits per layoff). ",
              "In 2021–2022 the ratio peaked near 2.9 (the 'Great Resignation'), yet real pay still fell (Chart 3): even strong bargaining power ",
              "could not keep raises ahead of inflation. The ratio has since cooled back toward its pre-COVID level.",
              style = "margin-top: 8px; color: #4a5568;")
          )
        )
      ),

      # =======================================================================
      # TAB 3: HYPOTHESIS TESTS, LINEAR MODEL (lm) & LIVE PREDICTOR (Task 5)
      # =======================================================================
      tabItem(
        tabName = "model",
        # Task 5A: Statistical Hypothesis Tests
        fluidRow(
          box(
            title = "Task 5A: Hypothesis Tests for Q1 (Time), Q2 (Place), and Q3 (Business Size)",
            status = "warning", solidHeader = TRUE, width = 12,
            p("Q1 compares months before (2015–2019) and after (2021–2025) COVID with Welch two-sample t-tests (2020 excluded as the shock year). ",
              "Caveat: monthly values are autocorrelated (and YoY windows overlap), so Q1 p-values are somewhat optimistic; a Wilcoxon rank-sum test ",
              "is reported as a robustness check. Q2 and Q3 use 2024 county-industry cells with at least ", model_floor, " jobs."),
            tableOutput("hypothesis_test_table")
          )
        ),

        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Linear Regression Model (lm) & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            p("Why lm(): weekly wage is continuous, and on a log scale it is roughly linear in log workplace size, with ",
              "industry and region shifting the level. Logging both sides makes the slope an elasticity (% change in pay for a 1% larger ",
              "workplace) and tames the right skew of county wages.", style = "color: #4a5568;"),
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
            selectInput("pred_industry", "Industry", choices = filter_choices),
            selectInput("pred_region", "Census Region", choices = region_choices),
            sliderInput("pred_wpe", "Workers per Establishment", min = 2, max = 60, value = 11, step = 1),
            p("Typical county value is about 11 workers per establishment (middle 90% of counties: about 4 to 23).",
              style = "font-size: 12px; color: #64748b;")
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
            p(tags$b("Insight: "),
              "Healthcare and Retail lines slope clearly upward (larger workplaces, higher pay), while Tech & Media is nearly flat. Overall the slope is a modest ",
              "elasticity (about 0.15: a 10% larger workplace goes with roughly 1.4% higher weekly pay); industry sets most of the pay level.",
              style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 330),
            p(tags$b("Diagnostics & Limitations: "),
              "Residuals are centered on zero with no strong curve, so the log-log form fits reasonably. Spread is wider for Tech & Media ",
              "(a few very high-paying metro counties are outliers). The model omits education, occupation mix, cost of living and urban vs. rural ",
              "status, so it shows association, not cause; county cells hidden by BLS (suppressed) are missing.",
              style = "margin-top: 8px; color: #4a5568;")
          )
        )
      )
    )
  )
)

# ==============================================================================
# STEP 6: SERVER LOGIC (REACTIVES, CHARTS, TABLES, PREDICT)
# ==============================================================================
server <- function(input, output, session) {

  # Shared colors (colorblind-safe Okabe-Ito)
  region_colors   <- c(Midwest = "#E69F00", Northeast = "#56B4E9", South = "#009E73", West = "#CC79A7")
  industry_colors <- c("Healthcare Social Assistance" = "#0072B2",
                       "Information Tech Media"       = "#D55E00",
                       "Retail Trade"                 = "#009E73")

  # ===========================================================================
  # TAB 1 OUTPUTS (Overview & Data Audit)
  # ===========================================================================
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
    model_audit <- tibble(
      `Audit Check` = "QCEW modeling floor (Q2/Q3 tests, lm)",
      Result = paste0("County-industry cells with at least ", model_floor, " jobs: ",
                      comma(nrow(qcew_model)), " of ", comma(nrow(qcew_clean)), " rows")
    )
    bind_rows(ts_audit, qcew_audit, model_audit)
  }, striped = TRUE, width = "100%")

  output$features_table <- renderTable({
    tibble(
      Feature = c("real_wage", "yoy_pct / real_yoy", "index (index_window())", "era",
                  "quits_to_layoffs", "month_lbl", "imputed",
                  "workers_per_estab", "region", "industry_clean", "log_wage / log_wpe"),
      Meaning = c("Hourly pay in Dec 2025 dollars (wage × CPI_base / CPI)",
                  "% change vs. the same month one year earlier",
                  "Each series = 100 at the start of the chart window",
                  "Period label: 2015–19 / 2020 / 2021–23 / 2024–25",
                  "JOLTS quits ÷ layoffs; > 1 means workers quit faster than they are laid off",
                  "Ordered month label (Jan–Dec) so heatmaps stay in calendar order",
                  "TRUE for the filled-in Oct 2025 month",
                  "Avg workplace size: county jobs ÷ number of establishments",
                  "U.S. Census region (Northeast / Midwest / South / West) via state FIPS",
                  "Readable industry label (underscores removed)",
                  "Natural logs of weekly wage and workplace size (used in ANOVA and lm)")
    )
  }, striped = TRUE, width = "100%")

  # ===========================================================================
  # TAB 2 OUTPUTS (Task 3 + 6 charts)
  # ===========================================================================
  # County rows for the selected industry above the employment slider
  filtered_data <- reactive({
    req(input$selected_industry)
    qcew_clean |>
      filter(industry_clean == input$selected_industry,
             annual_avg_emplvl >= input$min_emp) |>
      mutate(region = factor(region, levels = region_choices))
  })

  # Unweighted median vs. employment-weighted average, by region + all regions
  task3_summary <- reactive({
    df <- filtered_data()
    by_region <- df |>
      group_by(Region = as.character(region)) |>
      summarise(Counties = n(),
                unweighted = median(annual_avg_wkly_wage),
                weighted   = sum(annual_avg_wkly_wage * annual_avg_emplvl) / sum(annual_avg_emplvl),
                .groups = "drop")
    all_row <- df |>
      summarise(Region = "All regions", Counties = n(),
                unweighted = median(annual_avg_wkly_wage),
                weighted   = sum(annual_avg_wkly_wage * annual_avg_emplvl) / sum(annual_avg_emplvl))
    bind_rows(by_region, all_row) |>
      mutate(gap_pct = 100 * (weighted / unweighted - 1))
  })

  output$kpi_total_emp <- renderValueBox({
    df <- filtered_data()
    valueBox(comma(sum(df$annual_avg_emplvl)),
             paste0("Jobs in ", input$selected_industry, " (", comma(nrow(df)), " counties)"),
             color = "light-blue", width = NULL)
  })
  output$kpi_weighted_avg <- renderValueBox({
    all_row <- task3_summary() |> filter(Region == "All regions")
    valueBox(dollar(all_row$weighted, accuracy = 1),
             "Typical WORKER: employment-weighted avg weekly wage",
             color = "teal", width = NULL)
  })
  output$kpi_unweighted_med <- renderValueBox({
    all_row <- task3_summary() |> filter(Region == "All regions")
    valueBox(dollar(all_row$unweighted, accuracy = 1),
             paste0("Typical COUNTY: unweighted median (gap ", sprintf("%+.0f%%", all_row$gap_pct), ")"),
             color = "purple", width = NULL)
  })

  output$task3_table <- renderTable({
    task3_summary() |>
      transmute(Region, Counties = comma(Counties),
                `Unweighted Median` = dollar(unweighted, accuracy = 1),
                `Weighted Average`  = dollar(weighted, accuracy = 1),
                `Gap (%)`           = sprintf("%+.1f%%", gap_pct))
  }, striped = TRUE, width = "100%")

  output$us000_note <- renderText(us000_check)

  # ---- Chart 1 (Q2 / Task 3): violin + boxplot by region, weighted mean diamond ----
  output$chart_1 <- renderPlot({
    df <- filtered_data()
    validate(need(nrow(df) >= 10, "Too few counties: lower the minimum-employment slider."))
    pts <- task3_summary() |> filter(Region != "All regions") |>
      mutate(region = factor(Region, levels = region_choices))

    ggplot(df, aes(region, annual_avg_wkly_wage)) +
      geom_violin(aes(fill = region), alpha = 0.35, color = NA, scale = "width") +
      geom_boxplot(width = 0.18, outlier.shape = NA, fill = "white") +
      geom_point(data = pts, aes(region, weighted), shape = 23, size = 3.6,
                 fill = "#B2182B", color = "black") +
      scale_fill_manual(values = region_colors, guide = "none") +
      scale_y_log10(labels = dollar_format(accuracy = 1)) +
      labs(title    = paste0(input$selected_industry, ": county weekly wages by region"),
           subtitle = "Box line = typical county (median)\nRed diamond = typical worker (employment-weighted avg)",
           x = NULL, y = "Avg weekly wage (log scale)",
           caption = paste0("BLS QCEW 2024. Counties with at least ", input$min_emp, " jobs.")) +
      theme_bls()
  }, res = 96)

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
           subtitle = paste0("Index = 100 at ", format(min(df$date), "%b %Y"), "\n",
                             "grey band = 2020 COVID shock\n",
                             "open circle = Oct 2025 (interpolated CPI)"),
           x = NULL, y = "Index (start of window = 100)", color = NULL,
           caption = "Source: BLS CES & CPI-U. Real pay in Dec 2025 dollars.") +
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
           caption = "2015 omitted: no 2014 baseline for YoY.") +
      theme_bls() +
      theme(panel.grid = element_blank(),
            legend.position = "right")
  }, res = 96)

  # ---- Chart 4 (Q2): dumbbell, typical county -> typical worker, region x industry --
  output$chart_4 <- renderPlot({
    df <- qcew_clean |>
      filter(annual_avg_emplvl >= input$min_emp) |>
      group_by(industry_clean, region) |>
      summarise(unweighted = median(annual_avg_wkly_wage),
                weighted   = sum(annual_avg_wkly_wage * annual_avg_emplvl) / sum(annual_avg_emplvl),
                .groups = "drop") |>
      mutate(region    = factor(region, levels = rev(region_choices)),
             selected  = industry_clean == input$selected_industry,
             industry_lbl = str_wrap(industry_clean, 12))
    validate(need(nrow(df) > 0, "No counties above this minimum employment."))

    ggplot(df, aes(y = region)) +
      geom_segment(aes(x = unweighted, xend = weighted, yend = region, alpha = selected),
                   linewidth = 1.6, color = "grey55") +
      geom_point(aes(x = unweighted, alpha = selected), shape = 21, size = 3, fill = "white", color = "black") +
      geom_point(aes(x = weighted, alpha = selected), shape = 23, size = 3.2, fill = "#B2182B", color = "black") +
      facet_grid(industry_lbl ~ ., switch = "y") +
      scale_alpha_manual(values = c(`TRUE` = 1, `FALSE` = 0.3), guide = "none") +
      scale_x_log10(labels = dollar_format(accuracy = 1)) +
      labs(title    = "County vs. worker pay gap",
           subtitle = "White = typical county | red = typical worker\nLonger bar = pay more concentrated in big counties",
           x = "Avg weekly wage (log scale)", y = NULL,
           caption = paste0("BLS QCEW 2024. Counties with at least ", input$min_emp, " jobs.")) +
      theme_bls() +
      theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 0, hjust = 1))
  }, res = 96)

  # ---- Chart 5 (Q3): scatter, workplace size vs weekly wage, by region ------------
  output$chart_5 <- renderPlot({
    df <- filtered_data()
    validate(need(nrow(df) >= 10, "Too few counties: lower the minimum-employment slider."))

    ggplot(df, aes(workers_per_estab, annual_avg_wkly_wage, color = region)) +
      geom_point(alpha = 0.35, size = 1.3) +
      geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linewidth = 1.1) +
      scale_x_log10() +
      scale_y_log10(labels = dollar_format(accuracy = 1)) +
      scale_color_manual(values = region_colors) +
      labs(title    = paste0(input$selected_industry, ": workplace size vs. pay"),
           subtitle = "One dot per county; lines = linear fit within each region",
           x = "Workers per establishment (log scale)", y = "Avg weekly wage (log scale)", color = NULL,
           caption = paste0("BLS QCEW 2024. Counties with at least ", input$min_emp, " jobs.")) +
      theme_bls()
  }, res = 96)

  # ---- Chart 6 (Q1): bar chart, quits per layoff by year --------------------------
  output$chart_6 <- renderPlot({
    req(input$date_range)
    df <- ts_wide |>
      filter(date >= input$date_range[1], date <= input$date_range[2]) |>
      group_by(year = year(date), era) |>
      summarise(ratio = mean(quits_to_layoffs), months = n(), .groups = "drop")
    validate(need(nrow(df) > 0, "No months in this window."))

    ggplot(df, aes(factor(year), ratio, fill = era)) +
      geom_col(width = 0.7) +
      geom_hline(yintercept = 1, linetype = "dashed", color = "grey40") +
      geom_text(aes(label = sprintf("%.2f", ratio)), vjust = -0.4, size = 3.4) +
      scale_fill_manual(values = c("2015-2019" = "#56B4E9", "2020" = "#999999",
                                   "2021-2023" = "#D55E00", "2024-2025" = "#009E73")) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
      labs(title    = "Quits per layoff (JOLTS), yearly average",
           subtitle = "Above the dashed line (1) = more voluntary quits than layoffs",
           x = NULL, y = "Quits ÷ layoffs", fill = "Era",
           caption = "Source: BLS JOLTS. Partial years average only the months in the window.") +
      theme_bls()
  }, res = 96)

  # ===========================================================================
  # TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TESTS (Task 5A)
  # ===========================================================================
  output$hypothesis_test_table <- renderTable({
    fmt_p  <- function(p) if (p < 0.001) "< 0.001" else sprintf("= %.3f", p)
    decide <- function(p) if (p < 0.05) "Reject H0" else "Fail to reject H0"
    g  <- tidy(q1_growth_test)     # estimate1 = Pre mean, estimate2 = Post mean
    l  <- tidy(q1_level_test)
    wx <- tidy(q1_growth_wilcox)
    a_reg <- q2_tidy |> filter(term == "region")
    a_int <- q2_tidy |> filter(term == "region:industry_clean")
    a_res <- q2_tidy |> filter(term == "Residuals")
    ct <- tidy(q3_cor)

    tibble(
      Test = c("Q1a: Welch two-sample t-test (real wage growth, YoY %)",
               "Q1b: Welch two-sample t-test (real hourly pay, Dec 2025 $)",
               "Q2: Two-way ANOVA (log weekly wage ~ region × industry)",
               "Q3: Pearson correlation test (within region × industry)"),
      `H0 vs. H1` = c(
        "H0: average real-wage growth was the same before (2016–19) and after (2021–25) COVID. H1: it was different.",
        "H0: average real hourly pay was the same before (2015–19) and after (2021–25) COVID. H1: it was different.",
        "H0: mean county weekly wage is the same in all four regions, and the regional gap is the same in every industry. H1: regions differ, and the gap depends on industry.",
        "H0: within the same region and industry, workplace size is unrelated to county pay (r = 0). H1: they are related."),
      `Statistic & p-value` = c(
        sprintf("Pre %+.2f%% (n = %d) vs. Post %+.2f%% (n = %d); t = %.2f, df = %.1f, p %s; 95%% CI of change [%+.2f, %+.2f] pp; Wilcoxon p %s",
                g$estimate1, q1_n$growth[1], g$estimate2, q1_n$growth[2],
                g$statistic, g$parameter, fmt_p(g$p.value), -g$conf.high, -g$conf.low, fmt_p(wx$p.value)),
        sprintf("Pre $%.2f (n = %d) vs. Post $%.2f (n = %d); t = %.2f, df = %.1f, p %s; 95%% CI of change [$%.2f, $%.2f]",
                l$estimate1, q1_n$level[1], l$estimate2, q1_n$level[2],
                l$statistic, l$parameter, fmt_p(l$p.value), -l$conf.high, -l$conf.low),
        sprintf("n = %s county-industry cells. Region: F(%d, %d) = %.1f, p %s. Region × industry: F(%d, %d) = %.1f, p %s",
                comma(nrow(qcew_model)), a_reg$df, a_res$df, a_reg$statistic, fmt_p(a_reg$p.value),
                a_int$df, a_res$df, a_int$statistic, fmt_p(a_int$p.value)),
        sprintf("n = %s; r = %.2f, t = %.1f, df = %d, p %s; 95%% CI [%.2f, %.2f]",
                comma(nrow(q3_df)), ct$estimate, ct$statistic, ct$parameter, fmt_p(ct$p.value),
                ct$conf.low, ct$conf.high)),
      `Decision (α = 0.05)` = c(decide(g$p.value), decide(l$p.value),
                                decide(max(a_reg$p.value, a_int$p.value)), decide(ct$p.value)),
      `Plain-English Conclusion` = c(
        sprintf("Before COVID, real pay grew about %.2f%% a year; in 2021–2025 it averaged %+.2f%%, roughly %.1f percentage points slower each year. A gap this large is very unlikely to be random chance: post-COVID inflation measurably slowed real wage growth.",
                g$estimate1, g$estimate2, g$estimate1 - g$estimate2),
        sprintf("Even after removing inflation, average hourly pay was $%.2f higher in 2021–2025 than in 2015–2019 ($%.2f vs. $%.2f, Dec 2025 dollars). Part of this gap is the 2020 composition effect (low-wage jobs disappeared), and growth itself slowed (Q1a).",
                l$estimate2 - l$estimate1, l$estimate2, l$estimate1),
        "County pay differs by region, and the regional gap is not the same in every industry: it is small in Healthcare and Retail but very large in Tech & Media (see Charts 1 and 4).",
        sprintf("Yes: comparing counties inside the same region and industry, larger workplaces go with higher pay (r = %.2f). The link is moderate, so workplace size explains only part of the pay gap.",
                ct$estimate))
    )
  }, striped = TRUE, width = "100%")

  # ===========================================================================
  # STEP 7 (LAST, AFTER EDA): MODEL BUILDING (lm()), DIAGNOSTICS & PREDICT
  # ===========================================================================
  # Fit ONCE per session (outside any reactive); only predict() is reactive.
  # Baselines: industry = Healthcare Social Assistance, region = Midwest.
  wage_lm        <- lm(log_wage ~ log_wpe + industry_clean + region, data = qcew_model)
  wage_lm_glance <- glance(wage_lm)
  wage_lm_tidy   <- tidy(wage_lm, conf.int = TRUE)
  wage_lm_aug    <- augment(wage_lm, data = qcew_model)

  output$lm_equation <- renderUI({
    b <- setNames(wage_lm_tidy$estimate, wage_lm_tidy$term)
    p(tags$b("Fitted equation: "),
      sprintf("log(weekly wage) = %.2f + %.3f·log(workers per establishment) %+.2f·Tech&Media %+.2f·Retail %+.2f·Northeast %+.2f·South %+.2f·West",
              b["(Intercept)"], b["log_wpe"],
              b["industry_cleanInformation Tech Media"], b["industry_cleanRetail Trade"],
              b["regionNortheast"], b["regionSouth"], b["regionWest"]),
      " (baseline: Healthcare, Midwest).",
      style = "color: #1e293b; font-family: monospace; font-size: 12.5px;")
  })

  output$kpi_r2    <- renderValueBox({
    valueBox(sprintf("%.3f", wage_lm_glance$adj.r.squared),
             "Adjusted R² (share of log-wage variation explained)", color = "light-blue", width = NULL)
  })
  output$kpi_n     <- renderValueBox({
    valueBox(comma(wage_lm_glance$nobs),
             paste0("Model sample: county-industry cells (≥ ", model_floor, " jobs)"), color = "teal", width = NULL)
  })
  output$kpi_fstat <- renderValueBox({
    valueBox(sprintf("F = %s", comma(round(wage_lm_glance$statistic))),
             paste0("Overall F-test, p ", if (wage_lm_glance$p.value < 0.001) "< 0.001" else sprintf("= %.3f", wage_lm_glance$p.value)),
             color = "green", width = NULL)
  })

  output$lm_coef_table <- renderTable({
    wage_lm_tidy |>
      mutate(
        Term = recode(term,
                      "(Intercept)"                          = "Intercept (Healthcare, Midwest)",
                      "log_wpe"                              = "log(workers per establishment)",
                      "industry_cleanInformation Tech Media" = "Industry: Information (Tech & Media)",
                      "industry_cleanRetail Trade"           = "Industry: Retail Trade",
                      "regionNortheast"                      = "Region: Northeast",
                      "regionSouth"                          = "Region: South",
                      "regionWest"                           = "Region: West"),
        Meaning = case_when(
          term == "(Intercept)" ~ sprintf("Baseline log wage; exp() gives about %s/week at 1 worker per establishment",
                                          dollar(exp(estimate), accuracy = 1)),
          term == "log_wpe" ~ sprintf("10%% larger workplaces go with about %+.1f%% higher weekly pay (elasticity %.3f)",
                                      100 * (1.1^estimate - 1), estimate),
          TRUE ~ sprintf("Pays about %+.0f%% vs. the baseline, holding the other variables fixed",
                         100 * (exp(estimate) - 1))),
        Estimate  = sprintf("%.3f", estimate),
        `Std. Error` = sprintf("%.3f", std.error),
        `p-value` = if_else(p.value < 0.001, "< 0.001", sprintf("%.3f", p.value))
      ) |>
      select(Term, Estimate, `Std. Error`, `p-value`, `Plain-English Meaning` = Meaning)
  }, striped = TRUE, width = "100%")

  # ---- Live prediction ----------------------------------------------------------
  pred_ci <- reactive({
    req(input$pred_industry, input$pred_region, input$pred_wpe)
    user_row <- tibble(log_wpe        = log(input$pred_wpe),
                       industry_clean = factor(input$pred_industry, levels = levels(qcew_model$industry_clean)),
                       region         = factor(input$pred_region,   levels = levels(qcew_model$region)))
    exp(predict(wage_lm, newdata = user_row, interval = "confidence"))   # back-transform from log scale
  })

  benchmark_df <- reactive({
    qcew_model |> filter(industry_clean == input$pred_industry, region == input$pred_region)
  })

  output$pred_table <- renderTable({
    p  <- pred_ci()
    bm <- benchmark_df()
    med <- median(bm$annual_avg_wkly_wage)
    tibble(Metric = c("Predicted weekly wage (typical county)",
                      "95% confidence interval",
                      "Benchmark: median county, same industry & region",
                      "Prediction vs. benchmark"),
           Value  = c(dollar(p[1, "fit"], accuracy = 1),
                      paste0(dollar(p[1, "lwr"], accuracy = 1), " – ", dollar(p[1, "upr"], accuracy = 1)),
                      paste0(dollar(med, accuracy = 1), " (", comma(nrow(bm)), " counties)"),
                      sprintf("%+.1f%%", 100 * (p[1, "fit"] / med - 1))))
  }, striped = TRUE, width = "100%")

  output$pred_plot <- renderPlot({
    bm <- benchmark_df()
    validate(need(nrow(bm) >= 5, "Too few counties for this industry and region."))
    fit <- pred_ci()[1, "fit"]
    ggplot(bm, aes(annual_avg_wkly_wage)) +
      geom_histogram(bins = 30, fill = "#56B4E9", color = "white") +
      geom_vline(xintercept = fit, color = "#B2182B", linewidth = 1.2) +
      annotate("label", x = fit, y = Inf, vjust = 1.3, size = 3.4,
               label = paste0("Predicted: ", dollar(fit, accuracy = 1))) +
      scale_x_log10(labels = dollar_format(accuracy = 1)) +
      labs(title    = paste0(input$pred_industry, ", ", input$pred_region, ": county weekly wages"),
           subtitle = paste0("Red line = model prediction at ", input$pred_wpe, " workers per establishment"),
           x = "Avg weekly wage (log scale)", y = "Number of counties") +
      theme_bls()
  }, res = 96)

  output$lm_trend_plot <- renderPlot({
    ggplot(qcew_model, aes(workers_per_estab, annual_avg_wkly_wage, color = industry_clean)) +
      geom_point(alpha = 0.15, size = 0.9) +
      geom_smooth(method = "lm", formula = y ~ x, se = TRUE, linewidth = 1.1) +
      scale_x_log10() +
      scale_y_log10(labels = dollar_format(accuracy = 1)) +
      scale_color_manual(values = industry_colors, labels = function(x) str_wrap(x, 18)) +
      labs(title = "Workplace size vs. weekly wage, by industry",
           x = "Workers per establishment (log scale)", y = "Weekly wage (log scale)", color = NULL) +
      theme_bls()
  }, res = 96)

  output$lm_resid_plot <- renderPlot({
    ggplot(wage_lm_aug, aes(.fitted, .resid)) +
      geom_point(aes(color = industry_clean), alpha = 0.25, size = 0.9) +
      geom_hline(yintercept = 0, linetype = "dashed") +
      geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = "black", linewidth = 0.9) +
      scale_color_manual(values = industry_colors, labels = function(x) str_wrap(x, 18)) +
      guides(color = guide_legend(override.aes = list(alpha = 1, size = 2.5))) +
      labs(title = "Residuals vs. fitted (log scale)",
           subtitle = "Black curve = loess smoother; flat near 0 means no strong pattern left",
           x = "Fitted log(weekly wage)", y = "Residual", color = NULL) +
      theme_bls()
  }, res = 96)
}

# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)