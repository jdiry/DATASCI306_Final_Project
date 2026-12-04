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
# (A: QCEW cleaning goes here)
# --- END STEP 1b -------------------------------------------------------------

# TODO: Replace with real dropdown choices from your cleaned dataset (e.g., sort(unique(qcew_clean$industry_clean)))
filter_choices <- c("TODO: Load your data in STEP 1")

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
            title = "Chart 1 (Task 3 - Weighted vs. Unweighted): e.g., Violin + Boxplot + Weighted Mean",
            status = "primary", solidHeader = TRUE, width = 7,
            plotOutput("chart_1", height = 340),
            p(tags$b("Insight: "), "TODO: Explain what Chart 1 reveals and note your BLS US000 verification check.", style = "margin-top: 8px; color: #4a5568;")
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
            title = "Chart 3: TODO (e.g., Calendar Heatmap or Faceted Small Multiples)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_3", height = 330),
            p(tags$b("Insight: "), "TODO: Write your plain-English insight for Chart 3.", style = "margin-top: 8px; color: #4a5568;")
          )
        ),

        # Charts 4 & 5
        fluidRow(
          box(
            title = "Chart 4: TODO (e.g., Dumbbell Range Plot or Horizontal Bar Chart)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_4", height = 330),
            p(tags$b("Insight: "), "TODO: Write your plain-English insight for Chart 4.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 5: TODO (e.g., Scatter / Bubble Plot or State Density)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_5", height = 330),
            p(tags$b("Insight: "), "TODO: Write your plain-English insight for Chart 5.", style = "margin-top: 8px; color: #4a5568;")
          )
        ),

        # Chart 6
        fluidRow(
          box(
            title = "Chart 6: TODO (e.g., Choropleth Map, Treemap, or Beeswarm Plot)",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 340),
            p(tags$b("Insight: "), "TODO: Write your plain-English insight for Chart 6.", style = "margin-top: 8px; color: #4a5568;")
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
            p("TODO: State your H0 and H1 in plain English, show your test result, and explain what it means in everyday terms."),
            tableOutput("hypothesis_test_table")
          )
        ),

        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Linear Regression Model (lm) & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            p("TODO: Explain why lm() is appropriate for your chosen variables and write your fitted equation here.", style = "color: #4a5568;")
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
            # TODO: Replace these controls with the exact predictors in your lm()
            selectInput("pred_industry", "Category / Sector", choices = filter_choices),
            numericInput("pred_estabs", "Number of Establishments", value = 200, min = 1, max = 50000),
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
            p(tags$b("Insight: "), "TODO: Interpret the direction and strength of your linear relationship.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 330),
            p(tags$b("Diagnostics & Limitations: "), "TODO: Comment on linearity, spread, outliers, and omitted variables.", style = "margin-top: 8px; color: #4a5568;")
          )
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
    # TODO: Replace with a real dataset count (e.g., comma(nrow(qcew_clean)))
    valueBox("TODO", "Dataset 1 Clean Rows", color = "light-blue", width = NULL)
  })
  output$kpi_overview_2 <- renderValueBox({
    # TODO: Replace with a second dataset count (e.g., comma(nrow(ts_wide)))
    valueBox("TODO", "Dataset 2 Clean Rows", color = "teal", width = NULL)
  })
  output$kpi_overview_3 <- renderValueBox({
    # TODO: Replace with a third high-level KPI (e.g., number of industries, metros, or years)
    valueBox("TODO", "Groups / Time Span", color = "purple", width = NULL)
  })

  # ---- Tab 1: Data Cleaning & Audit Summary (Task 2) ---------------------------
  output$audit_table <- renderTable({
    tibble(
      `Audit Check` = c("Time series: missing values",
                        "Time series: mixed units in value"),
      # TODO (A): add QCEW rows here, e.g. "QCEW: non-county / territory rows"
      Result = c(
        paste0(sum(is.na(ts_raw$value)), " NAs, all on 2025-10-01 (2025 shutdown, per BLS footnote); ",
               "filled with Sep/Nov average (CPI moved only +0.25%), flagged imputed"),
        paste0(n_distinct(ts_long$unit), " unit types (", paste(sort(unique(ts_long$unit)), collapse = "; "),
               "). Never plotted on one raw axis: shown as Index = 100, YoY %, or free-y facets")
      )
    )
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
                  "imputed"),
      # TODO (A): add QCEW features here, e.g. "region", "workers_per_estab"
      Meaning = c("Hourly pay in Dec 2025 dollars (wage × CPI_base / CPI)",
                  "% change vs. the same month one year earlier",
                  "Each series = 100 at the start of the chart window",
                  "Period label: 2015–19 / 2020 / 2021–23 / 2024–25",
                  "JOLTS quits ÷ layoffs; > 1 means workers quit faster than they are laid off",
                  "Ordered month label (Jan–Dec) so heatmaps stay in calendar order",
                  "TRUE for the filled-in Oct 2025 month")
    )
  }, striped = TRUE, width = "100%")

  # --- TAB 2 OUTPUTS (Interactive Explorer, Task 3 & 6+ Charts) --------------
  # TODO: Create a reactive() that filters your cleaned dataset using input$selected_industry / input$min_emp
  # filtered_data <- reactive({ ... })

  output$kpi_total_emp <- renderValueBox({
    # TODO: Compute a dynamic summary KPI from your reactive filtered dataset
    valueBox("TODO", "Active Selection KPI 1", color = "light-blue", width = NULL)
  })
  output$kpi_weighted_avg <- renderValueBox({
    # TODO (Task 3): Compute your weighted average here (e.g., employment-weighted wage or workplace size)
    valueBox("TODO", "Weighted Average (Task 3)", color = "teal", width = NULL)
  })
  output$kpi_unweighted_med <- renderValueBox({
    # TODO (Task 3): Compute your unweighted geographic median here
    valueBox("TODO", "Unweighted Median (Task 3)", color = "purple", width = NULL)
  })

  output$task3_table <- renderTable({
    # TODO (Task 3): Group by industry/category and compute unweighted median, weighted average, and % gap
    tibble(
      Group = "TODO: Group by industry or category",
      `Unweighted Median` = "TODO",
      `Weighted Average`  = "TODO",
      `Gap (%)`           = "TODO"
    )
  }, striped = TRUE, width = "100%")

  # TODO: Replace each placeholder_plot(...) below with your real ggplot2 charts!
  output$chart_1 <- renderPlot({ placeholder_plot("TODO: Add Chart 1 (e.g., Violin + Boxplot + Weighted Mean)") }, res = 96)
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
           caption = "Source: BLS CES & CPI-U. Real pay in Dec 2025 dollars.") +
      theme_bls()
  }, res = 96)
  output$chart_3 <- renderPlot({ placeholder_plot("TODO: Add Chart 3 (e.g., Calendar Heatmap or Faceted Small Multiples)") }, res = 96)
  output$chart_4 <- renderPlot({ placeholder_plot("TODO: Add Chart 4 (e.g., Dumbbell Range or Horizontal Bar Chart)") }, res = 96)
  output$chart_5 <- renderPlot({ placeholder_plot("TODO: Add Chart 5 (e.g., Scatter / Bubble Plot or State Density)") }, res = 96)
  output$chart_6 <- renderPlot({ placeholder_plot("TODO: Add Chart 6 (e.g., Choropleth Map, Treemap, or Beeswarm Plot)") }, res = 96)

  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
  output$hypothesis_test_table <- renderTable({
    # TODO: Replace with your real t.test(), aov(), chisq.test(), or cor.test() results
    tibble(
      Test = "TODO: Your Module 18 Test",
      `H0 vs. H1` = "TODO: State H0 and H1 in plain English",
      `Statistic & p-value` = "TODO",
      `Plain-English Conclusion` = "TODO: Explain what the p-value means in everyday terms"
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


  # --- END STEP 7 -------------------------------------------------------------

  output$kpi_r2    <- renderValueBox({ valueBox("TODO", "Adjusted R² (from broom::glance)", color = "light-blue", width = NULL) })
  output$kpi_n     <- renderValueBox({ valueBox("TODO", "Model Sample Size (N)", color = "teal", width = NULL) })
  output$kpi_fstat <- renderValueBox({ valueBox("TODO", "F-Statistic & p-value", color = "green", width = NULL) })

  output$lm_coef_table <- renderTable({
    # TODO: Return broom::tidy(my_lm) with plain-English slope interpretations
    tibble(Term = "TODO", Estimate = "-", `p-value` = "-", `Plain-English Meaning` = "Run broom::tidy(my_lm) here")
  }, striped = TRUE, width = "100%")

  output$pred_table <- renderTable({
    # TODO: Build a 1-row newdata tibble from input$pred_* and call predict(my_lm, newdata, interval = "confidence")
    tibble(Metric = c("Predicted Wage", "95% Confidence Interval", "Benchmark Comparison"),
           Value  = c("TODO: call predict(my_lm, newdata)", "TODO", "TODO"))
  }, striped = TRUE, width = "100%")

  output$pred_plot     <- renderPlot({ placeholder_plot("TODO: Plot industry distribution with vertical line at predicted wage") }, res = 96)
  output$lm_trend_plot <- renderPlot({ placeholder_plot("TODO: Add scatter + geom_smooth(method = 'lm')") }, res = 96)
  output$lm_resid_plot <- renderPlot({ placeholder_plot("TODO: Add Residuals vs. Fitted diagnostic plot (broom::augment)") }, res = 96)
}

# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)
