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
#   4. Fill in your R code at each clearly marked `#  (STEP 1..7)` section.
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
library(plotly) # for chart 6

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
# done (STEP 1): LOAD & CLEAN YOUR BLS DATASETS (AT THE TOP OF app.R)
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

qcew_raw <- read_csv("data/bls_qcew_county.csv",
                     col_types = cols(area_fips = col_character(), .default = col_guess()),
                     show_col_types = FALSE)
ts_raw   <- read_csv("data/bls_timeseries.csv", show_col_types = FALSE)
oews_nat_raw <- read_csv("data/bls_oews_national.csv",
                         col_types = cols(area = col_character(), occ_code = col_character(),
                                          .default = col_guess()),
                         show_col_types = FALSE)
oews_msa_raw <- read_csv("data/bls_oews_msa.csv",
                         col_types = cols(area = col_character(), occ_code = col_character(),
                                          .default = col_guess()),
                         show_col_types = FALSE)

# --- END STEP 1a -------------------------------------------------------------

# 1b. done (Task 2): Write your data audit, cleaning, and feature-engineering code here!
#   - Audit missing values (e.g., 2025-10-01 time-series gaps, OEWS hourly/top-coded NAs)
#   - Filter non-county rows ending in 000/999 and territories (> "56") in QCEW
#   - Filter to ONE o_group level in OEWS (e.g., "detailed" or "major") because OEWS
#     stacks nested summary levels (total/major/minor/broad/detailed) in one table,
#     so summing without filtering o_group double-counts the same workers up to 5x!
#   - Guard against zero/non-positive values and apply employment floors where needed
#   - Engineer derived features for your chosen focus area (e.g., Real_Wage,
#     quits_to_layoffs, workers_per_estab, spread_ratio, pay_skew, Metro Pay Premium)


# --- YOUR CODE HERE (STEP 1b: Clean, Audit & Engineer Features) --------------
# QCEW: drop non-county, Total, territories, non-positive
qcew_clean <- qcew_raw |>
  filter(!str_detect(area_fips, "(000|999)$"),
         industry_label != "Total_All_Industries",
         str_sub(area_fips, 1, 2) <= "56",
         annual_avg_wkly_wage > 0,
         annual_avg_emplvl > 0,
         annual_avg_estabs > 0) |>
  mutate(workers_per_estab = annual_avg_emplvl / annual_avg_estabs,
         state_fips = str_sub(area_fips, 1, 2),
         industry_clean = str_replace_all(industry_label, "_", " ")) |>
  left_join(state_lookup, by = "state_fips")

# OEWS: coerce suppression markers, engineer features
clean_oews <- function(df) {
  num_cols <- c("a_mean","a_median","a_pct10","a_pct25","a_pct75","a_pct90",
                "h_mean","h_median","h_pct10","h_pct90","tot_emp","loc_quotient")
  df |>
    mutate(across(any_of(num_cols), ~suppressWarnings(as.numeric(.)))) |>
    mutate(spread_ratio = a_pct90 / a_pct10,
           pay_skew     = (a_mean - a_median) / a_median)
}
oews_nat <- clean_oews(oews_nat_raw)
oews_msa <- clean_oews(oews_msa_raw)

# Timeseries: keep 2025-10 NA row BEFORE lag, pivot wide, engineer
ts_wide <- ts_raw |>
  filter(!str_detect(series_id, "M13")) |>
  select(date, metric, value) |> 
  pivot_wider(names_from = metric, values_from = value) |>
  arrange(date)

cpi_base <- ts_wide |> filter(date == as.Date("2025-12-01")) |> pull(CPI_All_Items)
if (length(cpi_base) == 0 || is.na(cpi_base)) {
  cpi_base <- ts_wide |> filter(!is.na(CPI_All_Items)) |> slice_max(date) |> pull(CPI_All_Items)
}

ts_wide <- ts_wide |>
  mutate(Real_Wage        = Avg_Hourly_Earnings_Private * (cpi_base / CPI_All_Items),
         quits_to_layoffs = JOLTS_Quits_k / JOLTS_Layoffs_Discharges_k)

# Era dataset for hypothesis test
era_df <- ts_wide |>
  filter(!is.na(Real_Wage)) |>
  mutate(era = case_when(
    date >= as.Date("2015-01-01") & date <= as.Date("2019-12-01") ~ "2015-2019",
    date >= as.Date("2021-01-01") & date <= as.Date("2025-12-01") ~ "2021-2025",
    TRUE ~ NA_character_)) |>
  filter(!is.na(era))

# --- END STEP 1b -------------------------------------------------------------

# done: Replace with real dropdown choices from your cleaned dataset (e.g., sort(unique(qcew_clean$industry_clean)))
filter_choices <- sort(unique(qcew_clean$industry_clean))

# ==============================================================================
# done (STEP 2): RUN YOUR STATISTICAL HYPOTHESIS TEST (Task 5A)
# ==============================================================================
# Run your Module 18 statistical hypothesis test here (t.test, aov, chisq.test,
# or cor.test). Note: Linear regression model building (lm()) goes LAST in
# STEP 7 at the bottom of server(), after your EDA charts!
#
# Pattern:
#   my_test <- aov(your_outcome ~ your_group, data = your_clean_df)  # or t.test / chisq.test / cor.test
#   my_test_summary <- broom::tidy(my_test)
# --- YOUR CODE HERE (STEP 2: Statistical Hypothesis Test) --------------------
wage_ttest      <- t.test(Real_Wage ~ era, data = era_df)
wage_ttest_tidy <- broom::tidy(wage_ttest)

# --- END STEP 2 --------------------------------------------------------------


# ==============================================================================
# 3. USER INTERFACE (UI) - 3-TAB LAYOUT WITH ALL CSS PRE-BUILT
# ==============================================================================
ui <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(title = "Where Work Pays — U.S. Labor Market"),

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
    # DONE ANIQ (STEP 4A): Customize these inputs to match your chosen focus area & charts
    conditionalPanel(
      condition = "input.tabs == 'charts'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("sliders-h"), " Chart Filters"),
        selectInput("selected_industry", "Category / Sector Filter", choices = filter_choices),
        sliderInput("min_emp", "Minimum Jobs per County", min = 0, max = 5000, value = 1000, step = 50),
        hr(),
        # DONE ANIQ: the sliders
        # slider for chart 2,3,4 with 3 buttons with CSS grid layout for precise control
        tags$label("Economic Period"),
        
        tags$div(
          #creates two equally sized columns
          style = "
            display: grid;
            grid-template-columns: repeat(2, minmax(0, 1fr)); 
            gap: 4px;
            margin-bottom: 10px;
          ",
          actionButton(
            "era_pre", "Pre-COVID",
            width = "100%",
            class = "btn-sm"
          ),
          
          actionButton(
            "era_pandemic", "COVID",
            width = "100%",
            class = "btn-sm"
          ),
          
          actionButton(
            "era_recovery", "Recovery",
            width = "100%",
            class = "btn-sm"
          ),
          
          actionButton(
            "era_recent", "Recent",
            width = "100%",
            class = "btn-sm"
          ),
          
          actionButton(
            "era_all", "All Years",
            width = "100%",
            class = "btn-sm",
            style = "grid-column: span 2;"
          )
        ),
        # additional slider for chart 2, 3, 4
        sliderInput( 
          "year_range",
          "Time Period (Years)",
          min = 2015, max = 2025, value = c(2015, 2025), step = 1, sep = ""),
        # for Chart 5 slider
        hr(),
        sliderInput(
          "start_rank",
          "Starting Rank",
          min = 1,
          max = 774,
          value = 1,
          step = 1,
          sep = ""
        ),
        hr(), # we use selectize so that user can search it up
        selectizeInput(
          inputId = "selected_occupation",
          label = "Metropolitan Occupation",
          choices = sort(unique(
            oews_msa$occ_title[oews_msa$o_group == "detailed"]
          )),
          selected = "Software Developers" # by default
        )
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
        /* Header title -- improved arrangement version */
        .main-header .logo {
          position: absolute;
          left: 50px;
          width: auto !important;
          max-width: calc(100% - 60px);
          background: transparent !important;
          text-align: left;
          white-space: nowrap;
          font-size: 18px;
          font-weight: bold;
          z-index: 1001;
        }
        
        /* Navigation bar */
        .main-header .navbar {
          margin-left: 0 !important;
        }
        
        /* Sidebar toggle */
        .main-header .navbar .sidebar-toggle {
          float: left;
          margin-left: 0 !important;
        }
        
        /* Header title -- improved arrangement version */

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
      # done (STEP 3): Replace the title, lens, and research questions below
      # =======================================================================
      tabItem(
        tabName = "overview",
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Where Work Pays: U.S. Wages, Inflation & Geography (2015–2025)",
               style = "margin-top: 0; font-weight: 600;"),
            p("Focus lens: Wages, Inflation & Geography. Datasets: BLS Time Series (CPI, CES, JOLTS, LAUS) + QCEW county wages + OEWS occupation percentiles across 300+ MSAs.",
              style = "color: #4a5568;"),
            tags$ol(
              tags$li("Are private-sector wages keeping pace with inflation between 2015 and 2025?"),
              tags$li("How did the quits-to-layoffs ratio shift across the 2015–2019, 2020, 2021–2023, and 2024–2025 eras?"),
              tags$li("How unequal are county weekly wages within each industry, and which sectors concentrate in high-wage counties?"),
              tags$li("Do metros with higher occupational concentration (location quotient) pay a premium for the same job?"),
              tags$li("Which occupations have the widest annual wage gap between the 10th and 90th percentiles?")
            ),
            p(tags$b("Where to find the answers: "), 
              "Q1 and Q2 are addressed in Charts 2 and 4, with Chart 3 providing additional macroeconomic context. Q3 and Q4 are addressed in Charts 1 and 6, respectively, while Q5 is addressed in Chart 5. All six charts are presented in Tab 2. Changes in real wages are further examined through formal hypothesis testing in Tab 3.", 
              style = "color: #4a5568; font-size: 13px; margin-top: 10px;")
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
            title = "Data Cleaning & Audit Summary",
            status = "warning", solidHeader = TRUE, width = 6,
            p("October 2025: CPI and unemployment are NA due to the 2025 appropriations lapse
              — kept as NA to preserve monthly lag alignment. 
              OEWS: '*', '#', '**' suppression markers coerced to NA; 
              top-coded roles (CEOs, surgeons) lack a_pct90. QCEW: dropped area_fips ending 000/999,
              dropped Total_All_Industries, kept FIPS <= 56, dropped non-positive wages. 
              County sums differ slightly from BLS US000 because disclosure-suppressed 
              counties (code 'N') are excluded."),
            tableOutput("audit_table")
          ),
          box(
            title = "Engineered Features Summary",
            status = "success", solidHeader = TRUE, width = 6,
            p("Real_Wage (inflation-adjusted hourly pay), 
              quits_to_layoffs (worker bargaining power), 
              workers_per_estab (average workplace size), 
              spread_ratio (p90 / p10 career upside), 
              and pay_skew ((mean − median) / median top-heaviness)."),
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
        
        # ANIQ DONE: Chart 1 + Task 3 Summary Table - Weighted vs. Unweighted): e.g., Violin + Boxplot + Weighted Mean
        fluidRow(
          box( 
            title = "Chart 1: Typical County vs. Typical Worker",
            status = "primary", solidHeader = TRUE, width = 6,
            p(
              "This violin plot illustrates the distribution of average weekly 
              wages across counties within the selected industry. Wider sections 
              indicate a higher concentration of counties at a particular wage 
              level, while the boxplot summarizes the distribution. The weighted 
              mean accounts for differences in county employment."
            ),
            plotOutput("chart_1", height = 340)
            
          ),
          box(
            title = "Summary Table (Typical County vs. Typical Worker)",
            status = "info", solidHeader = TRUE, width = 6,
            tableOutput("task3_table"),
            # County employment = 0, there is no minimum employment restriction -
            # allows us to account for all available county employment
            
            p(tags$b("Overall Insight : "), 
              "Across the five industries, before applying the minimum employment 
              filter, the Information industry has the largest gap (174.18%) 
              between the unweighted median and employment-weighted weekly wage. 
              This suggests that employment may be concentrated in higher-paying 
              counties, although wage distribution skew may also contribute.", 
              style = "margin-top: 8px; color: #4a5568;"),
            
            p(tags$b("BLS Verification: "),
              "Using unfiltered county-level data, our weighted weekly wage for 
              the Information industry is $3,394.41, compared to the official 2024 
              BLS US000 value of $3,355, resulting in a discrepancy of 1.17%. 
              This difference may be due to disclosure suppression and 
              geographical exclusions during data cleaning.",
              style = "margin-top: 8px; color: #4a5568;"
            )
          )
        ),
        
        # ANIQ DONE: Charts 2 (e.g., Indexed Line or Histogram + Density) & 3 (e.g., Calendar Heatmap or Faceted Small Multiples)
        fluidRow(
          box( 
            title = "Chart 2: Wage Growth vs. Inflation",
            status = "primary", solidHeader = TRUE, width = 6,
            p(
              "This line chart compares changes in wages and consumer prices over 
              time using a common base index. It allows users to examine whether 
              wage growth has kept pace with inflation and explore changes in 
              purchasing power over the selected period."
            ),
            plotOutput("chart_2", height = 350),
            p(tags$b("Overall Insight: "), 
            "Between January 2015 and December 2025, average private-sector hourly 
            earnings increased by 49.6%, while consumer prices increased by 38.9%. 
            This resulted in real wage growth of 7.74%, suggesting an overall improvement 
            in average purchasing power. The sudden wage spike in 2020 may reflect 
            pandemic-related changes in workforce composition, while rising inflation 
            between 2021 and 2023 temporarily narrowed the gap between wage and price growth.", 
            style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 3: Unemployment Patterns",
            status = "primary", solidHeader = TRUE, width = 6,
            p(
              "This heatmap displays monthly U.S. unemployment rates across different years. 
              Each cell represents a month, with blue indicating lower unemployment rates 
              and red indicating higher rates. Users can adjust the time period to explore 
              unemployment patterns and economic changes."
            ),
            plotOutput("chart_3", height = 350),
            p(tags$b("Overall Insight: "), 
            "Between 2015 and 2025, unemployment reached its
              highest rate of 14.8% in April 2020 during the
              COVID-19 pandemic. The labor market gradually
              recovered, with unemployment reaching its lowest
              rate of 3.4% in April 2023. Although average
              unemployment increased slightly from 3.62% in
              2023 to 4.26% in 2025, it remained considerably
              below pandemic levels. October 2025 is excluded
              due to missing data.",
            style = "margin-top: 8px; color: #4a5568;")
          )
        ),
        
        # ANIQ DONE: Chart 4 (e.g., Choropleth Map, Treemap, or Beeswarm Plot)
        fluidRow(
          box(
            title = "Chart 4: Labor Market Dynamics",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            p(
              "This bar chart compares the average monthly quits-to-layoffs
              ratio across four economic periods. The vertical lines
              represent the minimum and maximum monthly ratios observed
              within each period, while the dashed line at 1 indicates
              an equal number of quits and layoffs. Users can adjust
              the time period to highlight relevant economic periods
              while maintaining the full-period values for comparison."
            ),
            plotOutput("chart_4", height = 450),
            
            p(
              tags$b("Overall Insight: "),
              "The average monthly quits-to-layoffs ratio declined from
              1.76 before the pandemic to 1.44 in 2020, reflecting
              increased labor market instability. During the pandemic,
              the ratio reached a monthly low of approximately 0.22,
              indicating that layoffs substantially exceeded voluntary
              quits. The average ratio then increased to 2.65 during
              the recovery period (2021-2023), suggesting greater
              willingness among workers to leave their jobs voluntarily.
              In 2024-2025, the ratio declined to 1.88, suggesting
              that labor market conditions were moderating toward
              pre-pandemic levels.",
              style = "margin-top: 8px; color: #4a5568;"
            )
          )
        ),
        # ANIQ DONE: Charts 5 (e.g., Dumbbell Range Plot or Horizontal Bar Chart) & 6 (e.g., Scatter / Bubble Plot or State Density)
        fluidRow(
          box(
            title = "Chart 5: Occupational Wage Dispersion",
            status = "primary", solidHeader = TRUE, width = 6,
            p(
              "This dumbbell chart compares the 10th and 90th percentile annual 
              wages within each occupation. Longer connecting lines indicate 
              greater wage dispersion. Occupations are ranked by their wage gaps, 
              and users can adjust the starting rank to explore eight occupations 
              at a time."
            ),
            plotOutput("chart_5", height = "550px"),
            p(tags$b("Overall Insight: "), 
              "Across the 781 occupations analyzed, Animal Scientists
              have the largest annual wage gap ($187,310), while
              Graders and Sorters of Agricultural Products have the
              smallest gap ($12,790). The largest gap is approximately
              14.6 times as large as the smallest. This shows that
              annual earnings can vary significantly among workers
              within the same occupation, while occupations such as
              Cashiers and Fast Food Workers tend to have narrower
              wage distributions.", 
              style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 6: Metropolitan Wage and Employment",
            status = "primary",
            solidHeader = TRUE, # added
            width = 6,
            p(
              "This bubble chart examines the relationship between
              occupational concentration and annual mean wages across
              U.S. metropolitan areas. Bubble size represents total
              employment, while the dashed line at LQ = 1 represents
              the national concentration benchmark. Users can select
              an occupation and hover over each bubble for detailed
              information."
            ),
            plotlyOutput("chart_6", height = "550px"),
            # for dynamic insight
            uiOutput("chart_6_insight")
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
            title = "Statistical Hypothesis Test (t.test, aov, chisq.test, or cor.test)",
            status = "warning", solidHeader = TRUE, width = 12,
            p(tags$b("H₀:"), " Mean real hourly wage is equal across 2015–2019 and 2021–2025 (no difference)."),
            p(tags$b("H₁:"), " Mean real hourly wage differs between the two eras."),
            tableOutput("hypothesis_test_table")
          )
        ),
        
        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Linear Regression Model & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            p("We model log(annual_avg_wkly_wage) as a function of workers_per_estab and industry_clean. 
              The log transform handles the right-skewed wage distribution.                      
              
              The lm() is appropriate for this scenario because it is a continuous target with one numeric and one categorical predictor.
              
              Fitted equation: log(weekly_wage) = β₀ + β₁ × workers_per_estab + industry effects.",
              style = "color: #4a5568;")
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
            title = "Enter Values for Live Prediction",
            status = "primary", solidHeader = TRUE, width = 4,
            # done?: Replace these controls with the exact predictors in your lm()
            selectInput("pred_industry", "Category / Sector", choices = filter_choices),
            sliderInput("pred_wpe", "Workers per Establishment", min = 2, max = 100, value = 25)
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
            title = "OLS Coefficient Table",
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
              "When controlling for industry, the trend lines slope upward. However, when pooling all industries together (as seen in the raw data), the overall trend can appear downward due to the composition of industries (Simpson's paradox).", 
              style="margin-top:8px;color:#4a5568;")
          )
          
          ),
          box(
            title = "Residual Diagnostic Plot",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 330),
            p(tags$b("Diagnostics & Limitations: "), 
              "Because we modeled log wages, exponentiating the fitted values estimates a conditional geometric mean (or median under suitable error assumptions), not the arithmetic mean. The plot uses a log scale to improve readability.", 
              style="margin-top:8px;color:#4a5568;")
          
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
    valueBox(comma(nrow(qcew_clean)), "Cleaned County-Level Records", color = "light-blue", width = NULL)
  })
  output$kpi_overview_2 <- renderValueBox({
    valueBox(comma(nrow(ts_wide)), "Monthly Observations", color = "teal", width = NULL)
  })
  output$kpi_overview_3 <- renderValueBox({
    valueBox(length(unique(qcew_clean$industry_clean)), "Private Industry Sectors",
             icon = icon("industry"), color = "purple", width = NULL)
  })
  
  output$audit_table <- renderTable({
    tibble(
      `Audit Check` = c(
        "2025-10-01 NA gap (appropriations lapse)",
        "OEWS suppression markers → NA",
        "QCEW raw → clean rows",
        "QCEW territories excluded (FIPS > 56)",
        "QCEW industries kept (Total dropped)"
      ),
      Result = c(
        paste0(sum(is.na(ts_raw$value)), " NA values in raw timeseries"),
        paste0(sum(is.na(oews_nat$a_pct90)), " NA a_pct90 in OEWS national"),
        paste0(nrow(qcew_raw), " → ", nrow(qcew_clean), " rows"),
        "PR (72) and VI (78) excluded",
        paste0(length(unique(qcew_clean$industry_clean)), " private sectors")
      )
    )
  }, striped = TRUE, width = "100%")
  
  output$features_table <- renderTable({
    tibble(
      Feature = c("Real_Wage", "quits_to_layoffs", "workers_per_estab",
                  "spread_ratio", "pay_skew"),
      Formula = c(
        "Avg_Hourly_Earnings × (CPI_base / CPI_All_Items)",
        "JOLTS_Quits_k / JOLTS_Layoffs_Discharges_k",
        "annual_avg_emplvl / annual_avg_estabs",
        "a_pct90 / a_pct10",
        "(a_mean − a_median) / a_median"
      ),
      Meaning = c(
        "Inflation-adjusted hourly pay",
        "Worker bargaining power",
        "Average workplace size",
        "Career earnings upside",
        "Top-heaviness of pay"
      )
    )
  }, striped = TRUE, width = "100%")
  
  # --- TAB 2 OUTPUTS (Interactive Explorer, Task 3 & 6+ Charts) --------------
  # TODO: Create a reactive() that filters your cleaned dataset using input$selected_industry / input$min_emp
  # ANIQ: Filter county data based on sidebar selections
  filtered_data <- reactive({
    qcew_clean |>
      filter(
        industry_clean == input$selected_industry,
        annual_avg_emplvl >= input$min_emp
      )
  })
  
  output$kpi_total_emp <- renderValueBox({
    # ANIQ DONE: Compute a dynamic summary KPI from your reactive filtered dataset
    total_emp <- sum(
      filtered_data()$annual_avg_emplvl,
      na.rm = TRUE
    )
    
    valueBox(
      comma(total_emp), # in XX,XXX
      "Total Employment",
      color = "light-blue",
      width = NULL
    )
  })
  output$kpi_weighted_avg <- renderValueBox({
    # ANIQ DONE (Task 3): Compute your weighted average here (e.g., employment-weighted wage or workplace size)
    df <- filtered_data()
    
    total_wages <- sum(df$total_annual_wages, na.rm = TRUE)
    total_emp <- sum(df$annual_avg_emplvl, na.rm = TRUE)
    
    weighted_avg <- total_wages / (52 * total_emp) # 52 for the weekly wages
    # since the original measurement provided by QCEW is in the weekly measurement
    
    valueBox(
      if (total_emp > 0) dollar(weighted_avg) else "N/A",
      "Weighted Average Weekly Wage",
      color = "teal",
      width = NULL
    )
  })
  output$kpi_unweighted_med <- renderValueBox({
    # ANIQ DONE (Task 3): Compute your unweighted geographic median here
    df <- filtered_data()
    
    unweighted_med <- median(
      df$annual_avg_wkly_wage,
      na.rm = TRUE
    )
    
    valueBox(
      if (is.na(unweighted_med)) "N/A" else dollar(unweighted_med),
      "Unweighted Median Weekly Wage",
      color = "purple",
      width = NULL
    )
  })
  
  output$task3_table <- renderTable({
    # ANIQ DONE (Task 3): Group by industry/category and compute unweighted median, weighted average, and % gap
    qcew_clean |>
      filter(annual_avg_emplvl >= input$min_emp) |>
      group_by(industry_clean) |>
      summarise(
        unweighted_med = median(
          annual_avg_wkly_wage, na.rm = TRUE
        ),
        weighted_avg = sum(total_annual_wages, na.rm = TRUE) /
          (52 * sum(annual_avg_emplvl, na.rm = TRUE)),
        .groups = "drop"
      ) |>
      mutate( # by sub 1, we rem the original baseline and keep only the difference (just like tha same percetage formula)
        gap = (weighted_avg / unweighted_med - 1) * 100
      ) |>
      arrange(desc(gap)) |>
      transmute( # returns only the columns we specify
        Group = industry_clean,
        `Unweighted Median` = scales::dollar(unweighted_med),
        `Weighted Average` = scales::dollar(weighted_avg),
        `Gap (%)` = paste0(round(gap, 2), "%")
      )
  }, striped = TRUE, width = "100%")
  
  # ANIQ DONE: Replace each placeholder_plot(...) below with your real ggplot2 charts!
  output$chart_1 <- renderPlot({
    df <- filtered_data()
    
    # Handle selections with insufficient data
    validate(
      need(nrow(df) >= 2, "Not enough counties for this selection.")
    )
    # Calculate employment-weighted weekly wage
    weighted_data <- df |>
      group_by(industry_clean) |>
      summarise(
        weighted_avg = sum(total_annual_wages, na.rm = TRUE) /
          (52 * sum(annual_avg_emplvl, na.rm = TRUE)),
        .groups = "drop"
      )
    
    ggplot(df, aes(
      x = industry_clean,
      y = annual_avg_wkly_wage
    )) +
      # County wage distribution
      geom_violin(
        fill = "skyblue",
        alpha = 0.6
      ) +
      # Unweighted median and quartiles
      geom_boxplot( 
        width = 0.12,
        fill = "white"
      ) +
      # Employment-weighted average
      geom_point( 
        data = weighted_data,
        aes(
          x = industry_clean,
          y = weighted_avg,
          color = "Weighted Average"
        ),
        inherit.aes = FALSE,
        shape = 18,
        size = 5
      ) + # for explanation part
      scale_color_manual(
        values = c("Weighted Average" = "darkorange")
      ) +
      scale_y_continuous(labels = scales::dollar) +
      labs(
        title = "Typical County vs. Typical Worker",
        subtitle = "County wage distribution and employment-weighted average",
        x = "Industry",
        y = "Average Weekly Wage (USD)",
        color = NULL,
        caption = "Source: U.S. Bureau of Labor Statistics (QCEW)"
      ) +
      theme_bls()
  }, res = 96)
  
  # buttons Event for chart 2,3,4
  # Economic period shortcut buttons
  observeEvent(input$era_pre, {
    updateSliderInput(
      session, "year_range",
      value = c(2015, 2019)
    )
  })
  
  observeEvent(input$era_pandemic, {
    updateSliderInput(
      session, "year_range",
      value = c(2020, 2020)
    )
  })
  
  observeEvent(input$era_recovery, {
    updateSliderInput(
      session, "year_range",
      value = c(2021, 2023)
    )
  })
  
  observeEvent(input$era_recent, {
    updateSliderInput(
      session, "year_range",
      value = c(2024, 2025)
    )
  })
  
  observeEvent(input$era_all, {
    updateSliderInput(
      session, "year_range",
      value = c(2015, 2025)
    )
  })
  
  output$chart_2 <- renderPlot({
    # Select relevant time-series columns
    df <- ts_wide |>
      select(
        date,
        Avg_Hourly_Earnings_Private,
        CPI_All_Items
      ) |>
      arrange(date)
    
    # Identify the first valid common base period
    base <- df |>
      filter(
        !is.na(Avg_Hourly_Earnings_Private),
        !is.na(CPI_All_Items)
      ) |>
      slice(1)
    
    # Normalize both measurements to base 100
    df <- df |>
      mutate(
        wage_index = Avg_Hourly_Earnings_Private /
          base$Avg_Hourly_Earnings_Private * 100,
        
        cpi_index = CPI_All_Items /
          base$CPI_All_Items * 100
      )
    
    # Convert wide format into long format
    df_long <- df |>
      select(date, wage_index, cpi_index) |>
      pivot_longer(
        cols = c(wage_index, cpi_index),
        names_to = "metric",
        values_to = "index_value"
      ) |>
      filter( # reactive input
        year(date) >= input$year_range[1],
        year(date) <= input$year_range[2]
      )
    
    # Create indexed line chart and apperance
    ggplot(df_long, aes(
      x = date,
      y = index_value,
      color = metric
    )) +
      geom_line(linewidth = 1) +
      
      scale_color_manual(
        values = c(
          wage_index = "#0072B2",
          cpi_index = "#D55E00"
        ),
        labels = c(
          wage_index = "Hourly Earnings",
          cpi_index = "Consumer Price Index"
        )
      ) +
      
      scale_x_date(
        date_breaks = "1 year",
        date_labels = "%Y",
        expand = expansion(mult = 0.005)
      ) +
      
      labs(
        title = "Has Wage Growth Kept Up with Inflation?",
        subtitle = "Monthly private-sector earnings vs. CPI (2015 = 100)",
        x = "Year",
        y = "Index (2015 = 100)",
        color = NULL,
        caption = "Source: U.S. Bureau of Labor Statistics (CES & CPI)"
      ) +
      
      theme_bls() +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1)
      )
    
  }, res = 96)
  
  output$chart_3 <- renderPlot({
    
    # Prepare monthly unemployment data
    df <- ts_wide |>
      select(date, Unemployment_Rate_Pct) |>
      mutate(
        year = year(date),
        month = month(date, label = TRUE, abbr = TRUE)
      ) |>
      filter(
        year >= input$year_range[1],
        year <= input$year_range[2]
      )
    
    # Create calendar heatmap
    ggplot(df, aes(
      x = month,
      y = factor(year),
      fill = Unemployment_Rate_Pct
    )) +
      geom_tile(color = "#E2E8F0", linewidth = 0.3) + 
      # NA text on the heatmap
      geom_text(
        data = df |> filter(is.na(Unemployment_Rate_Pct)),
        label = "NA",
        color = "white",
        size = 3
      ) +
      
      scale_fill_gradientn(
        colors = c(
          "#2166AC",
          "#67A9CF",
          "#B8D9E8",
          "#F4B183",
          "#D6604D",
          "#B2182B"
        ),
        na.value = "#374151",
        limits = range(
          ts_wide$Unemployment_Rate_Pct,
          na.rm = TRUE
        ),
        labels = scales::label_number(suffix = "%")
      ) +
      
      scale_y_discrete(limits = rev) +
      
      labs(
        title = "Monthly Unemployment Patterns",
        subtitle = "U.S. unemployment rates by month and year",
        x = "Month",
        y = "Year",
        fill = "Unemployment Rate",
        caption = "Source: U.S. Bureau of Labor Statistics (CPS). (NA = Missing data)"
      ) +
      
      theme_bls() +
      theme(
        panel.grid = element_blank(),
        legend.position = "bottom"
      )
  }, res = 96)
  
  output$chart_4 <- renderPlot({
    
    req(input$year_range)
    
    start_year <- input$year_range[1]
    end_year <- input$year_range[2]
    
    df <- ts_wide |>
      mutate(
        year = lubridate::year(date),
        # 4 eras
        era = case_when(
          year >= 2015 & year <= 2019 ~ "2015-2019",
          year == 2020 ~ "2020",
          year >= 2021 & year <= 2023 ~ "2021-2023",
          year >= 2024 & year <= 2025 ~ "2024-2025"
        )
      ) |>
      filter(
        !is.na(era),
        is.finite(quits_to_layoffs),
        JOLTS_Layoffs_Discharges_k > 0
      ) |>
      group_by(era) |>
      summarise(
        avg_ratio = mean(quits_to_layoffs),
        min_ratio = min(quits_to_layoffs),
        max_ratio = max(quits_to_layoffs),
        .groups = "drop"
      ) |>
      # for the era slider
      mutate(
        era = factor(
          era,
          levels = c(
            "2015-2019", "2020",
            "2021-2023", "2024-2025"
          )
        ),
        era_start = case_when(
          era == "2015-2019" ~ 2015,
          era == "2020" ~ 2020,
          era == "2021-2023" ~ 2021,
          era == "2024-2025" ~ 2024
        ),
        era_end = case_when(
          era == "2015-2019" ~ 2019,
          era == "2020" ~ 2020,
          era == "2021-2023" ~ 2023,
          era == "2024-2025" ~ 2025
        ),
        selected = era_start <= end_year &
          era_end >= start_year
      )
    # bar chart visualization
    ggplot(df, aes(x = era, y = avg_ratio)) +
      # geom bar will change its color based on the selected year range
      geom_col(
        aes(fill = selected),
        width = 0.55
      ) +
      scale_fill_manual(
        values = c(
          "TRUE" = "#3989B2",
          "FALSE" = "#D1D5DB"
        ),
        guide = "none"
      ) +
      geom_errorbar( # displays the minimum and maximum monthly ratios.
        aes(ymin = min_ratio, ymax = max_ratio),
        width = 0.15,
        linewidth = 0.8,
        color = "#4A5568"
      ) +
      geom_hline( # add the benchmark at line 1
        yintercept = 1,
        linetype = "dashed",
        color = "gray50",
        linewidth = 0.8
      ) +
      geom_text(
        aes(
          y = max_ratio + 0.12,
          label = sprintf("%.2f", avg_ratio)
        ),
        fontface = "bold",
        size = 5
      ) +
      scale_x_discrete(
        labels = c(
          "2015-2019" = "Pre-COVID\n(2015-2019)",
          "2020" = "COVID\n(2020)",
          "2021-2023" = "Recovery\n(2021-2023)",
          "2024-2025" = "Recent\n(2024-2025)"
        )
      ) +
      scale_y_continuous(
        breaks = seq(0, 4, 1),
        limits = c(0, 4)
      ) +
      labs(
        title = "Quits-to-Layoffs Ratio by Economic Period",
        subtitle = "Average monthly ratio and observed minimum-maximum range",
        x = "Economic Period",
        y = "Quits-to-Layoffs Ratio",
        caption = "Source: U.S. Bureau of Labor Statistics (JOLTS)"
      ) +
      theme_bls() +
      theme(
        plot.title.position = "plot",
        plot.title = element_text(
          hjust = 0.5,
          face = "bold"
        ),
        plot.subtitle = element_text(hjust = 0.5),
        plot.caption = element_text(hjust = 0.5),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank()
      )
    
  }, res = 96)
  
  # DONE ANIQ for chart 5: Prepare occupational wage rankings for slide
  occupation_ranked <- oews_nat |>
    filter(
      o_group == "detailed",
      !is.na(a_pct10),
      !is.na(a_pct90),
      a_pct10 > 0,
      a_pct90 >= a_pct10
    ) |>
    mutate(
      wage_gap = a_pct90 - a_pct10
    ) |>
    arrange(desc(wage_gap), occ_title) |>
    mutate(
      rank = row_number()
    )
  
  # Update maximum starting rank
  updateSliderInput(
    session,
    "start_rank",
    max = nrow(occupation_ranked) - 8 + 1
  )
  output$chart_5 <- renderPlot({
  
    # Prepare and rank occupations by wage gap
    n <- 8
    
    df <- occupation_ranked |>
      filter(
        rank >= input$start_rank,
        rank < input$start_rank + n
      )
    
    # Create dumbbell chart
    ggplot(df, aes(
      y = reorder(occ_title, wage_gap)
    )) +
      geom_segment(
        aes(
          x = a_pct10,
          xend = a_pct90,
          yend = reorder(occ_title, wage_gap)
        ),
        color = "gray60",
        linewidth = 1.2
      ) +
      
      geom_point(
        aes(x = a_pct10, color = "10th Percentile"),
        size = 3
      ) +
      
      geom_point(
        aes(x = a_pct90, color = "90th Percentile"),
        size = 3
      ) +
      
      scale_color_manual(
        values = c(
          "10th Percentile" = "#0072B2",
          "90th Percentile" = "#D55E00"
        )
      ) +
      
      scale_y_discrete(
        labels = function(x) stringr::str_wrap(x, width = 30)
      ) +
      
      scale_x_continuous(
        # to ensure the difference of the x-aixs and it doesnt change whew change the slider
        limits = c(0, max(occupation_ranked$a_pct90)),
        labels = scales::label_dollar(
          scale = 0.001,
          suffix = "k"
        )
      ) +
      
      labs(
        title = "Annual Wage Dispersion by Occupation",
        subtitle = paste0("10th and 90th percentile annual wages\n",
          "Ranks ", min(df$rank),"–", max(df$rank),
          " of ", nrow(occupation_ranked),
          " occupations"
        ),
        x = "Annual Wage (USD)",
        y = NULL,
        color = NULL,
        caption = "Source: U.S. Bureau of Labor Statistics (OEWS)"
      ) +
      
      theme_bls() +
      theme(
        axis.text.y = element_text(size = 9),
        axis.text.x = element_text(size = 10),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        legend.position = "top",
        legend.justification = "center",
        plot.caption.position = "plot",
        plot.caption = element_text(
          hjust = 0.5
        ),
        plot.title.position = "plot", # aligns the title relative to the entire plot
        plot.title = element_text(
          hjust = 0.5,
          face = "bold"
        ),
        plot.subtitle = element_text(
          hjust = 0.5
        ),
      )
  }, res = 96)
  # DONE ANIQ - for chart_6 insight
  metro_filtered <- reactive({
    req(input$selected_occupation)
    
    oews_msa |>
      filter(
        o_group == "detailed",
        occ_title == input$selected_occupation
      ) |>
      drop_na(loc_quotient, a_mean, tot_emp)
  })
  
  # DONE ANIQ - for hovering interaction
  output$chart_6 <- renderPlotly({ # change the renderin to Plotly
    
    df <- metro_filtered() # using the reactive we made
    # assigning to p
    p <- ggplot(df, aes(
      x = loc_quotient,
      y = a_mean,
      size = tot_emp
    )) +
      geom_point( # for hovering interaction
        aes(
          size = tot_emp,
          text = paste0(
            "<b>", area_title, "</b>",
            "<br>Annual Mean Wage: ", dollar(a_mean),
            "<br>Employment: ", comma(tot_emp),
            "<br>Location Quotient: ", round(loc_quotient, 2)
          )
        ),
        color = "#0072B2",
        alpha = 0.5
      ) +
      geom_vline(
        xintercept = 1,
        linetype = "dashed",
        color = "gray50"
      ) +
      scale_size_area(
        max_size = 15,
        labels = scales::comma
      ) +
      scale_x_continuous(
        expand = expansion(mult = c(0.05, 0.12))
      ) + # for expansion of the chart space to incorporate the bubble size
      scale_y_continuous(
        labels = dollar,
        expand = expansion(mult = c(0.05, 0.12))
      ) +
      labs(
        title = paste(
          input$selected_occupation,
          "Wages and Concentration"
        ),
        subtitle = "Employment and annual wages across metropolitan areas",
        x = "Location Quotient (LQ)",
        y = "Annual Mean Wage (USD)",
        size = "Employment",
        caption = "Source: U.S. Bureau of Labor Statistics (OEWS)"
      ) +
      theme_minimal() +
      theme(
        plot.title.position = "plot",
        plot.title = element_text(
          face = "bold",
          hjust = 0.5
        ),
        plot.subtitle = element_text(hjust = 0.5),
        legend.position = "bottom"
      ) 

    # extra code for the format of plotly to be similar with the rest of the charts
    ggplotly(p, tooltip = "text") |>
      layout(
        title = list(
          text = paste0(
            "<b>", input$selected_occupation,
            " Wages and Concentration</b>",
            "<br><span style='font-size:14px;color:#475569;'>",
            "Employment and annual wages across metropolitan areas",
            "</span>"
          ),
          font = list(
            family = "Arial",
            size = 20,
            color = "black"
          ),
          x = 0.5,
          xanchor = "center"
        ),
        
        annotations = list(
          list(
            text = "Source: U.S. Bureau of Labor Statistics (OEWS)",
            x = 0.2,
            y = -0.3,
            xref = "paper",
            yref = "paper",
            xanchor = "left",
            showarrow = FALSE,
            font = list(
              family = "Arial",
              size = 12,
              color = "#718096"
            )
          )
        ),
        
        margin = list(
          t = 85,
          b = 110
        )
      ) |>
      config(displayModeBar = FALSE)
    
  })
  # statistic computed for chart 6 insight
  output$chart_6_insight <- renderUI({
    
    df <- metro_filtered()
    validate(
      need(nrow(df) > 1, "Insufficient data for analysis.")
    )
    
    # Total metropolitan areas
    total_areas <- nrow(df)
    
    # Correlation between LQ and wages
    correlation <- if (
      sd(df$loc_quotient) > 0 &&
      sd(df$a_mean) > 0
    ) {
      cor(df$loc_quotient, df$a_mean)
    } else {
      NA_real_
    }
    
    # Separate areas by national concentration benchmark
    high_lq <- df |>
      filter(loc_quotient >= 1)
    
    low_lq <- df |>
      filter(loc_quotient < 1)
    
    # Average metropolitan wages
    high_wage <- mean(high_lq$a_mean)
    low_wage <- mean(low_lq$a_mean)
    
    # Percentage wage difference
    wage_diff <- (high_wage / low_wage - 1) * 100
    
    # Share of metropolitan areas
    area_share <- nrow(high_lq) / total_areas * 100
    
    # Share of employment
    emp_share <- sum(high_lq$tot_emp) /
      sum(df$tot_emp) * 100
    
    # Standout metropolitan areas
    top_lq <- df |>
      slice_max(loc_quotient, n = 1, with_ties = FALSE)
    
    top_wage <- df |>
      slice_max(a_mean, n = 1, with_ties = FALSE)
    
    top_emp <- df |>
      slice_max(tot_emp, n = 1, with_ties = FALSE)
    
    # interpret the correlation
    relationship <- case_when(
      is.na(correlation)       ~ "undefined",
      abs(correlation) < 0.1  ~ "negligible",
      abs(correlation) < 0.3  ~ "weak",
      abs(correlation) < 0.5  ~ "moderate",
      abs(correlation) < 0.7  ~ "strong",
      TRUE                    ~ "very strong"
    )
    
    direction <- case_when(
      is.na(correlation) ~ "",
      correlation > 0    ~ "positive",
      correlation < 0    ~ "negative",
      TRUE               ~ ""
    )
    
    correlation_text <- if (is.na(correlation)) {
      "The correlation could not be calculated."
    } else {
      paste0(
        "Occupational concentration and annual mean wages show a ",
        relationship, " ", direction,
        " correlation (r = ",
        round(correlation, 3), ")."
      )
    }
    # for wage comparison insight
    wage_text <- if (
      nrow(high_lq) > 0 &&
      nrow(low_lq) > 0 &&
      is.finite(wage_diff)
    ) {
      paste0(
        "Areas with an LQ of at least 1 have an average ",
        "metropolitan wage of ", dollar(high_wage),
        ", approximately ", round(abs(wage_diff), 1), "% ",
        ifelse(wage_diff >= 0, "higher", "lower"),
        " than areas below the national concentration benchmark."
      )
    } else {
      "A wage comparison between the two concentration groups is unavailable."
    }
    # final insight paragraph
    employment_text <- if (is.finite(emp_share)) {
      paste0(
        "Areas with an LQ of at least 1 represent ",
        round(area_share, 1), "% of the metropolitan areas ",
        "analyzed and account for ",
        round(emp_share, 1), "% of the analyzed employment."
      )
    } else {
      "Employment shares could not be calculated."
    }
    
    p(
      tags$strong(
        paste0("Insight (", input$selected_occupation, "): ")
      ),
      
      paste0(
        "Across ", comma(total_areas),
        " metropolitan areas, ",
        
        correlation_text, " ",
        wage_text, " ",
        employment_text, " ",
        
        top_lq$area_title,
        " has the highest occupational concentration (LQ = ",
        round(top_lq$loc_quotient, 2), "), while ",
        
        top_wage$area_title,
        " has the highest annual mean wage (",
        dollar(top_wage$a_mean), "). ",
        
        top_emp$area_title,
        " has the largest employment count (",
        comma(top_emp$tot_emp), "). ",
        
        "These relationships do not necessarily imply causation."
      )
    )
    
  })
  
  # --- done TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
  output$hypothesis_test_table <- renderTable({
    d <- wage_ttest$estimate[["mean in group 2021-2025"]] - wage_ttest$estimate[["mean in group 2015-2019"]]
    tibble(
      Test = "Welch t-test (time-series independence assumed)",
      Groups = paste0("2015–2019 (n=", sum(era_df$era == "2015-2019"),
                      ") vs 2021–2025 (n=", sum(era_df$era == "2021-2025"), ")"),
      `t-statistic` = round(wage_ttest$statistic, 3),
      df = round(wage_ttest$parameter, 1),
      `p-value` = format.pval(wage_ttest$p.value, digits = 4),
      Decision = if (wage_ttest$p.value < 0.05) "REJECT H₀ (p < 0.05)" else "FAIL TO REJECT H₀",
      `Plain-English Conclusion` = paste0(
        "After adjusting for inflation into Dec 2025 dollars, average real hourly wages were ",
        dollar(round(abs(d), 2)),
        ifelse(d > 0, " higher", " lower"),
        " in 2021–2025 than in 2015–2019. 
        The Welch t-test provides statistically significant evidence of a difference 
        between the two periods, assuming independent observations. 
        However, potential autocorrelation in monthly wage data should be considered when interpreting the results.")
    )
  }, striped = TRUE, width = "100%")
  
  # ============================================================================
  # done (STEP 7 - LAST, AFTER EDA): MODEL BUILDING (lm()), DIAGNOSTICS & PREDICT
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
  # --- done: YOUR CODE HERE (STEP 7: Fit lm() Model) --------------------------------
  # --- Fit lm() ONCE per session (outside any reactive) -----------------------
  wage_lm <- lm(log(annual_avg_wkly_wage) ~ workers_per_estab + industry_clean,
                data = qcew_clean |> filter(!is.na(annual_avg_wkly_wage),
                                            !is.na(workers_per_estab)))
  wage_lm_glance <- broom::glance(wage_lm)
  wage_lm_tidy   <- broom::tidy(wage_lm)
  wage_lm_aug    <- broom::augment(wage_lm)
  
  # --- END STEP 7 -------------------------------------------------------------
  
  output$kpi_r2 <- renderValueBox({
    val <- paste0(round(wage_lm_glance$r.squared, 3), " / ", round(wage_lm_glance$adj.r.squared, 3))
    valueBox(val, "R² / Adj. R²", color = "light-blue", width = NULL)
  })
  output$kpi_n <- renderValueBox({
    valueBox(comma(wage_lm_glance$nobs), "Model sample size (N)",
             color = "teal", width = NULL)
  })
  output$kpi_fstat <- renderValueBox({
    valueBox(paste0(round(wage_lm_glance$statistic, 1),
                    " (p=", format.pval(wage_lm_glance$p.value, digits = 2), ")"),
             "F-statistic", color = "green", width = NULL)
  })
  
  output$lm_coef_table <- renderTable({
    df <- wage_lm_tidy
    
    df$Meaning <- ifelse(
      df$term == "(Intercept)", "Baseline log weekly wage at zero workers per establishment",
      ifelse(
        df$term == "workers_per_estab", 
        paste0("Each additional worker per establishment is associated with approximately ", 
               round((exp(df$estimate) - 1) * 100, 2), "% higher predicted wages, holding industry constant"),
        paste0("Wage difference relative to Accommodation Food Services, holding workplace size constant")
      )
    )
    
    df$p.value <- format.pval(df$p.value, digits = 3, eps = 0.001)
    colnames(df) <- c("Term", "Estimate", "Std. Error", "t-statistic", "p-value", "Plain-English Meaning")
    
    # Format to 4 decimal places as requested by the AI
    df$Estimate <- round(df$Estimate, 4)
    df$`Std. Error` <- round(df$`Std. Error`, 4)
    
    df[, c("Term", "Estimate", "Std. Error", "t-statistic", "p-value", "Plain-English Meaning")]
  }, striped = TRUE, width = "100%")
  
  
  
  output$pred_table <- renderTable({
    new_df <- tibble(workers_per_estab = input$pred_wpe,
                     industry_clean = input$pred_industry)
    p <- predict(wage_lm, newdata = new_df, interval = "confidence")
    tibble(
      Metric = c("Predicted weekly wage", "95% CI lower", "95% CI upper"),
      Value  = c(dollar(round(exp(p[1]))),
                 dollar(round(exp(p[2]))),
                 dollar(round(exp(p[3]))))
    )
  }, striped = TRUE, width = "100%")
  
  output$pred_plot <- renderPlot({
    d <- qcew_clean |> filter(industry_clean == input$pred_industry)
    new_df <- tibble(workers_per_estab = input$pred_wpe,
                     industry_clean = input$pred_industry)
    pred <- predict(wage_lm, newdata = new_df, interval = "confidence")
    pred_wage <- exp(pred[1])
    
    ggplot(d, aes(workers_per_estab, annual_avg_wkly_wage)) +
      geom_point(alpha = 0.15, size = 0.5) +
      geom_vline(xintercept = input$pred_wpe, color = "red", linetype = "dashed") +
      geom_hline(yintercept = pred_wage, color = "red", linetype = "dashed") +
      geom_point(aes(x = input$pred_wpe, y = pred_wage), color = "red", size = 4, shape = 18) + # Added dot
      scale_y_log10(labels = dollar) + # Added log scale to fix outlier stretching
      labs(title = paste("Predicted:", dollar(round(pred_wage)), "—", input$pred_industry),
           x = "Workers per establishment", y = "Weekly wage (USD, Log Scale)",
           caption = "Source: U.S. Bureau of Labor Statistics") +
      theme_bls()
  }, res = 96)
  
  output$lm_trend_plot <- renderPlot({
    ggplot(qcew_clean, aes(x = workers_per_estab, y = log(annual_avg_wkly_wage), color = industry_clean)) +
      geom_point(alpha = 0.15, size = 0.5) +
      geom_smooth(method = "lm", se = FALSE) +
      labs(title = "Log Weekly Wage vs Workplace Size (by Industry)",
           x = "Workers per establishment", y = "Log Weekly Wage (USD)",
           color = "Industry",
           caption = "Source: U.S. Bureau of Labor Statistics") +
      theme_bls() +
      theme(legend.position = "bottom")
  }, res = 96)
  
  output$lm_resid_plot <- renderPlot({
    ggplot(wage_lm_aug, aes(.fitted, .resid)) +
      geom_point(alpha = 0.2, size = 0.5) +
      geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
      labs(title = "Residuals vs fitted",
           x = "Fitted log(wage)", y = "Residual",
           caption = "Source: U.S. Bureau of Labor Statistics") +
      theme_bls()
  }, res = 96)
  
}

# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)