# =============================================================================
# RWANDA HEALTH METRICS DASHBOARD — Operation Smile Rwanda (OSR)
# Professional Shiny Dashboard for Health Operations Monitoring
#
# This application provides an interactive dashboard for visualizing patient
# health data across Rwanda. Features include:
#   - Sample data generation for testing
#   - Excel file upload for real data
#   - Summary cards and KPI metrics
#   - Age group analysis (detailed and 5-year intervals)
#   - Geographic mapping of patient distribution by province/district
#   - Interactive data table with export capabilities
#
# Dependencies (managed via renv):
#   shiny, shinydashboard, readxl, dplyr, ggplot2, plotly, DT, leaflet,
#   lubridate, tidyr
# =============================================================================

# -----------------------------------------------------------------------------
# PACKAGE LOADING
# -----------------------------------------------------------------------------
library(shiny)
library(shinydashboard)
library(readxl)
library(dplyr)
library(ggplot2)
library(plotly)
library(DT)
library(leaflet)
library(lubridate)
library(tidyr)

# NOTE: 'raster' removed — deprecated, unused, replaced by leaflet only.
# NOTE: 'rsconnect' removed from runtime — only needed for deployment.

# -----------------------------------------------------------------------------
# CONFIGURATION: LOGO URL
# -----------------------------------------------------------------------------
logo_url <- Sys.getenv("OPERATION_SMILE_LOGO_URL", unset = "")
if (!nzchar(logo_url)) {
  logo_url <- "https://drive.google.com/uc?export=view&id=1_xgNsUBwvk-S3ibef7yedpsC7s43SAzM"
}

# -----------------------------------------------------------------------------
# SEMANTIC COLOR PALETTE
# -----------------------------------------------------------------------------
dashboard_palette <- list(
  primary   = "#2E5E4E",
  secondary = "#6C757D",
  success   = "#28A745",
  warning   = "#FFC107",
  danger    = "#DC3545",
  info      = "#17A2B8",
  light     = "#F8F9FA",
  dark      = "#343A40"
)

# -----------------------------------------------------------------------------
# HELPER FUNCTIONS — AGE CALCULATION & CATEGORIZATION
# -----------------------------------------------------------------------------

#' Calculate Age in Years from Date of Birth
#' Formula: age_years = difftime(reference_date, dob, units="days") / 365.25
#' 365.25 accounts for leap years.
calculate_age <- function(dob, reference_date = Sys.Date()) {
  age <- as.numeric(difftime(reference_date, dob, units = "days")) / 365.25
  return(age)
}

#' Calculate Age in Months for Infants
#' Formula: age_months = difftime(reference_date, dob, units="days") / 30.44
#' 30.44 = average days per month (365.25 / 12).
calculate_age_months <- function(dob, reference_date = Sys.Date()) {
  months <- as.numeric(difftime(reference_date, dob, units = "days")) / 30.44
  return(months)
}

#' Categorize Age into Detailed Groups
categorize_age_detailed <- function(dob) {
  age_years <- calculate_age(dob)
  age_months <- calculate_age_months(dob)
  case_when(
    age_months < 2 ~ "0-2 months",
    age_months >= 2 & age_months < 12 ~ "3-11 months",
    age_years >= 1 & age_years < 2 ~ "1 year",
    age_years >= 2 & age_years < 5 ~ "2-4 years",
    age_years >= 5 & age_years < 12 ~ "5-11 years",
    age_years >= 12 & age_years < 19 ~ "12-18 years",
    age_years >= 19 & age_years < 27 ~ "19-26 years",
    age_years >= 27 ~ ">26 years",
    TRUE ~ "Unknown"
  )
}

#' Categorize Age into 5-Year Intervals
categorize_age_5year <- function(dob) {
  age_years <- calculate_age(dob)
  case_when(
    age_years < 5 ~ "0-4 years",
    age_years >= 5 & age_years < 10 ~ "5-9 years",
    age_years >= 10 & age_years < 15 ~ "10-14 years",
    age_years >= 15 & age_years < 20 ~ "15-19 years",
    age_years >= 20 & age_years < 25 ~ "20-24 years",
    age_years >= 25 & age_years < 30 ~ "25-29 years",
    age_years >= 30 & age_years < 35 ~ "30-34 years",
    age_years >= 35 & age_years < 40 ~ "35-39 years",
    age_years >= 40 ~ "40+ years",
    TRUE ~ "Unknown"
  )
}

# -----------------------------------------------------------------------------
# SAMPLE DATA GENERATION
# -----------------------------------------------------------------------------
generate_sample_data <- function(n = 150) {
  set.seed(123)
  provinces   <- c("Kigali", "Northern", "Southern", "Eastern", "Western")
  hospitals   <- c("BUSHENGE", "KIBUYE", "RWINKWAVU", "BUTARO", "KIREHE")
  conditions  <- c("Contracture", "Cleft", "Mass Excision", "Keloids", "Other")
  procedures  <- c("Cleft Lip Repair", "Contracture Release", "Mass Excision",
                   "Keloid Excision", "Scar Revision")
  districts_map <- list(
    "Kigali"    = c("Gasabo", "Kicukiro", "Nyarugenge"),
    "Northern"  = c("Gicumbi", "Musanze", "Burera"),
    "Southern"  = c("Huye", "Nyanza", "Muhanga"),
    "Eastern"   = c("Kayonza", "Kirehe", "Ngoma"),
    "Western"   = c("Karongi", "Rubavu", "Rusizi")
  )

  data <- data.frame(
    `Program Hospital`   = sample(hospitals, n, replace = TRUE),
    `REDCAP NUMBER`      = paste0("RDC", sprintf("%05d", 1:n)),
    `FIRST NAME`         = paste0("Patient_", 1:n),
    `LAST NAME`          = paste0("LastName_", 1:n),
    GENDER               = sample(c("F", "M"), n, replace = TRUE, prob = c(0.42, 0.58)),
    `CLEARED FOR SURGERY` = sample(c("Yes", "No", "Postponed"), n, replace = TRUE,
                                   prob = c(0.60, 0.25, 0.15)),
    `DATE OF BIRTH`      = sample(seq(as.Date("1960-01-01"), as.Date("2024-12-31"), by = "day"),
                                  n, replace = TRUE),
    PROVINCE             = sample(provinces, n, replace = TRUE),
    WEIGHT               = round(runif(n, 45, 95), 1),
    HEIGHT               = round(runif(n, 150, 185), 1),
    `CONDITIONS(MEDICAL)` = sample(conditions, n, replace = TRUE,
                                   prob = c(0.35, 0.25, 0.20, 0.10, 0.10)),
    PROCEDURE            = sample(procedures, n, replace = TRUE),
    `PROCEDURE DATE/SURGERY DATE` = sample(seq(as.Date("2023-01-01"),
                                               as.Date("2025-01-15"), by = "day"),
                                           n, replace = TRUE),
    `TRAVEL DURATION HOURS` = round(runif(n, 0.5, 12), 1),
    check.names = FALSE
  )

  # Operated: cleared AND has procedure date
  data$OPERATED <- ifelse(
    data$`CLEARED FOR SURGERY` == "Yes" &
      !is.na(data$`PROCEDURE DATE/SURGERY DATE`),
    "Yes", "No"
  )

  data$AGE_YEARS          <- calculate_age(data$`DATE OF BIRTH`)
  data$AGE_GROUP_DETAILED <- categorize_age_detailed(data$`DATE OF BIRTH`)
  data$AGE_GROUP_5YEAR    <- categorize_age_5year(data$`DATE OF BIRTH`)
  data$DISTRICT <- sapply(data$PROVINCE, function(p) sample(districts_map[[p]], 1))
  data$SECTOR   <- paste0("Sector_", sample(1:3, n, replace = TRUE))

  return(data)
}

# -----------------------------------------------------------------------------
# UI DEFINITION — DASHBOARD LAYOUT
# -----------------------------------------------------------------------------
ui <- dashboardPage(
  skin = "purple",
  dashboardHeader(
    title = tags$a(href = '#',
      tags$div(style = "display:flex; align-items:center;",
               tags$img(src = ifelse(nzchar(logo_url), logo_url, "logo.svg"),
                        height = "64", style = "margin-right:12px;"),
               tags$div(
                 tags$div("Operation Smile Rwanda",
                          style = "font-size:20px; font-weight:700; color: #FFFFFF;"),
                 tags$div("Health Operations Metrics Dashboard",
                          style = "font-size:12px; color: #F5F5F5;")
               )
      )
    ),
    titleWidth = 420
  ),
  dashboardSidebar(
    width = 300,
    sidebarMenu(
      id = "sidebar_menu",
      menuItem("?? Data Source",    tabName = "upload",    icon = icon("database")),
      menuItem("?? Summary Overview", tabName = "Summary", icon = icon("dashboard")),
      menuItem("?? Dashboard",       tabName = "dashboard", icon = icon("chart-line")),
      menuItem("?? Age Analysis",    tabName = "age_analysis", icon = icon("birthday-cake")),
      menuItem("??? Geographic Map", tabName = "map",       icon = icon("map-marked-alt")),
      menuItem("?? Data View",       tabName = "data",     icon = icon("table")),
      hr(),
      h2("Filters", style = "padding-left: 15px; color: white;"),
      selectInput("filter_hospital", "Program Hospital:",
                  choices = c("Select all" = "all"), selected = "all", multiple = TRUE),
      selectInput("filter_gender", "Gender:",
                  choices = c("Select all" = "all"), selected = "all", multiple = TRUE),
      selectInput("filter_condition", "Condition:",
                  choices = c("Select all" = "all"), selected = "all", multiple = TRUE),
      selectInput("filter_surgery", "Surgery Status:",
                  choices = c("Select all" = "all"), selected = "all", multiple = TRUE),
      actionButton("reset_filters", "Reset Filters (All)",
                   icon = icon("refresh"),
                   style = "width: 90%; margin: 10px 5%;")
    )
  ),
  dashboardBody(
    tags$head(
      tags$style(HTML(sprintf("
        .bg-primary   { background-color: %s !important; }
        .bg-success   { background-color: %s !important; }
        .bg-warning   { background-color: %s !important; }
        .bg-danger    { background-color: %s !important; }
        .bg-info      { background-color: %s !important; }
        .small-box { border-radius: 8px; box-shadow: 0 3px 6px rgba(0,0,0,0.15); }
        .small-box h3 { font-size: 42px; font-weight: bold; margin: 10px 0; }
        .small-box p  { font-size: 16px; font-weight: 500; }
        .small-box .icon { font-size: 70px; top: 15px; right: 15px; }
        .info-box { min-height: 90px; border-radius: 8px; box-shadow: 0 2px 4px rgba(0,0,0,0.1); margin-bottom: 15px; }
        .info-box-icon { border-radius: 8px 0 0 8px; }
        .info-box-content { padding: 10px; }
        .info-box-text { font-size: 14px; font-weight: 500; }
        .info-box-number { font-size: 28px; font-weight: bold; }
        .box { border-radius: 8px; box-shadow: 0 2px 4px rgba(0,0,0,0.1); }
        .box-header { border-radius: 8px 8px 0 0; }
        .btn-sample {
          background-color: %s; color: white; width: 100%%; margin: 10px 0;
          padding: 12px; font-size: 16px; font-weight: 500; border: none; border-radius: 6px;
        }
        .btn-sample:hover { background-color: #1E3F33; color: white; }
        .dataTables_wrapper { padding: 10px; }
      ",
      dashboard_palette$primary,
      dashboard_palette$success,
      dashboard_palette$warning,
      dashboard_palette$danger,
      dashboard_palette$info,
      dashboard_palette$primary
      )))
    ),
    tabItems(
      # TAB 1: DATA SOURCE
      tabItem(
        tabName = "upload",
        fluidRow(
          box(
            title = "Choose Data Source",
            status = "primary", solidHeader = TRUE, width = 6,
            h4("Option 1: Use Sample Data (For Testing)"),
            p("Click below to load sample patient records resembling original Operation Smile Rwanda data."),
            actionButton("load_sample", "Load Sample Data", icon = icon("play-circle"), class = "btn-sample"),
            hr(),
            h4("?? Option 2: Upload Your Excel File"),
            p("Upload an Excel file (.xlsx or .xls). Required columns: Program Hospital, DATE OF BIRTH, CLEARED FOR SURGERY, PROVINCE."),
            fileInput("file_upload", "Choose Excel File (.xlsx or .xls)",
                      accept = c(".xlsx", ".xls"), buttonLabel = "Browse...", placeholder = "No file selected")
          ),
          box(
            title = "Data Status",
            status = "info", solidHeader = TRUE, width = 6,
            verbatimTextOutput("data_status")
          ),
          box(
            title = "Basic Notes (Upload Help)",
            status = "info", solidHeader = TRUE, width = 6,
            verbatimTextOutput("upload_notes")
          )
        )
      ),
      # TAB 2: SUMMARY OVERVIEW
      tabItem(
        tabName = "Summary",
        h2("Program Overview", style = "margin: 0 0 20px 15px; font-weight: 600;"),
        fluidRow(
          valueBoxOutput("card_screened", width = 3),
          valueBoxOutput("card_operated", width = 3),
          valueBoxOutput("card_waiting", width = 3),
          valueBoxOutput("card_postponed", width = 3)
        ),
        br(),
        fluidRow(
          box(title = "Gender Distribution", status = "primary", solidHeader = TRUE, width = 4,
              plotlyOutput("summary_gender_chart", height = "300px")),
          box(title = "Surgery Clearance Status", status = "primary", solidHeader = TRUE, width = 4,
              plotlyOutput("summary_surgery_chart", height = "300px")),
          box(title = "Top Conditions Treated", status = "info", solidHeader = TRUE, width = 4,
              plotlyOutput("summary_conditions_chart", height = "300px"))
        ),
        fluidRow(
          box(title = "Insights", status = "warning", solidHeader = TRUE, width = 12,
              verbatimTextOutput("insights_summary"))
        )
      ),
      # TAB 3: DASHBOARD
      tabItem(
        tabName = "dashboard",
        h3("Detailed Analytics", style = "margin: 0 0 20px 15px; font-weight: 600;"),
        h4("Travel Duration Statistics", style = "margin: 0 0 15px 15px; font-weight: 600;"),
        fluidRow(
          infoBoxOutput("travel_mean", width = 3),
          infoBoxOutput("travel_median", width = 3),
          infoBoxOutput("travel_max", width = 3),
          infoBoxOutput("travel_min", width = 3)
        ),
        br(),
        fluidRow(
          box(title = "Patients by Gender", status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("dash_gender_pie", height = "350px")),
          box(title = "Surgery Clearance by Gender", status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("dash_surgery_gender", height = "350px"))
        ),
        fluidRow(
          box(title = "Conditions Distribution", status = "info", solidHeader = TRUE, width = 6,
              plotlyOutput("dash_conditions_bar", height = "350px")),
          box(title = "Conditions by Surgery Clearance", status = "info", solidHeader = TRUE, width = 6,
              plotlyOutput("dash_conditions_surgery", height = "350px"))
        ),
        fluidRow(
          box(title = "Insights", status = "warning", solidHeader = TRUE, width = 12,
              verbatimTextOutput("insights_dashboard"))
        ),
        fluidRow(
          box(title = "Patients by Hospital Program", status = "warning", solidHeader = TRUE, width = 6,
              plotlyOutput("dash_hospital_bar", height = "350px")),
          box(title = "Patients by Province", status = "success", solidHeader = TRUE, width = 6,
              plotlyOutput("dash_province_bar", height = "350px"))
        )
      ),
      # TAB 4: AGE ANALYSIS
      tabItem(
        tabName = "age_analysis",
        h3("Age Group Analysis", style = "margin: 0 0 20px 15px; font-weight: 600;"),
        fluidRow(
          box(title = "Age Distribution — All Screened (Detailed Groups)", status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("age_screened_detailed", height = "350px")),
          box(title = "Age Distribution — All Screened (5-Year Intervals)", status = "info", solidHeader = TRUE, width = 6,
              plotlyOutput("age_screened_5year", height = "350px"))
        ),
        fluidRow(
          box(title = "Age Distribution — Operated Patients (Detailed Groups)", status = "success", solidHeader = TRUE, width = 6,
              plotlyOutput("age_operated_detailed", height = "350px")),
          box(title = "Age Distribution — Operated Patients (5-Year Intervals)", status = "warning", solidHeader = TRUE, width = 6,
              plotlyOutput("age_operated_5year", height = "350px"))
        ),
        fluidRow(
          box(title = "Age Distribution Comparison: Screened vs Operated", status = "primary", solidHeader = TRUE, width = 12,
              plotlyOutput("age_comparison_chart", height = "400px"))
        ),
        fluidRow(
          box(title = "Insights", status = "warning", solidHeader = TRUE, width = 12,
              verbatimTextOutput("insights_age"))
        )
      ),
      # TAB 5: GEOGRAPHIC MAP
      tabItem(
        tabName = "map",
        h3("Geographic Distribution — Rwanda", style = "margin: 0 0 20px 15px; font-weight: 600;"),
        fluidRow(
          box(title = "Map Settings", status = "primary", solidHeader = TRUE, width = 12,
              fluidRow(
                column(4, selectInput("map_metric", "Select Metric to Display:",
                                      choices = c("Total Patients" = "total",
                                                  "Operated Patients" = "operated",
                                                  "Waiting Patients" = "waiting",
                                                  "Postponed Patients" = "postponed",
                                                  "Surgery Clearance Rate (%)" = "clearance_rate"),
                                      selected = "total")),
                column(4, selectInput("map_level", "Geographic Level:",
                                      choices = c("Province" = "province", "District" = "district"),
                                      selected = "province")),
                column(4, br(),
                       actionButton("refresh_map", "Refresh Map", icon = icon("sync"),
                                    style = "margin-top: 5px;"))
              )
          )
        ),
        fluidRow(
          box(title = "Interactive Rwanda Map", status = "info", solidHeader = TRUE, width = 8,
              leafletOutput("rwanda_map", height = "600px")),
          box(title = "Map Statistics", status = "success", solidHeader = TRUE, width = 4,
              h4("Top Regions by Patient Count", style = "margin-top: 0;"),
              tableOutput("top_regions_table"),
              hr(),
              h4("Distribution Summary"),
              verbatimTextOutput("map_summary"),
              hr(),
              verbatimTextOutput("insights_map")
          )
        ),
        fluidRow(
          box(title = "Patients by Province", status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("map_province_chart", height = "350px")),
          box(title = "Top 10 Districts", status = "warning", solidHeader = TRUE, width = 6,
              plotlyOutput("map_district_chart", height = "350px"))
        )
      ),
      # TAB 6: DATA VIEW
      tabItem(
        tabName = "data",
        h3("Patient Data Table", style = "margin: 0 0 20px 15px; font-weight: 600;"),
        fluidRow(
          box(title = "Interactive Data Table", status = "primary", solidHeader = TRUE, width = 12,
              box(title = "Insights", status = "warning", solidHeader = TRUE, width = 12,
                  verbatimTextOutput("insights_data")),
              downloadButton("download_data", "Download Filtered Data",
                             style = "margin-bottom: 15px;"),
              DTOutput("data_table")
          )
        )
      )
    )
  )
)

# -----------------------------------------------------------------------------
# SERVER LOGIC
# -----------------------------------------------------------------------------
server <- function(input, output, session) {
  patient_data <- reactiveVal(NULL)

  generate_insights <- function(data, context = "general") {
    if (is.null(data) || nrow(data) == 0) {
      return("No data available. Load sample data or upload an Excel file to see insights.")
    }
    total        <- nrow(data)
    operated     <- sum(data$OPERATED == "Yes", na.rm = TRUE)
    operated_pct <- round(operated / total * 100, 1)
    top_condition <- tryCatch({
      tbl <- data %>% group_by(`CONDITIONS(MEDICAL)`) %>% summarise(n = n()) %>% arrange(desc(n))
      paste0(tbl$`CONDITIONS(MEDICAL)`[1], " (", tbl$n[1], " cases)")
    }, error = function(e) NA)
    top_hospital <- tryCatch({
      tbl <- data %>% group_by(`Program Hospital`) %>% summarise(n = n()) %>% arrange(desc(n))
      paste0(tbl$`Program Hospital`[1], " (", tbl$n[1], " records)")
    }, error = function(e) NA)
    median_travel <- if ("TRAVEL DURATION HOURS" %in% colnames(data)) {
      round(median(data$`TRAVEL DURATION HOURS`, na.rm = TRUE), 1)
    } else { NA }
    insights <- c()
    insights <- c(insights, paste0("Total records: ", total))
    insights <- c(insights, paste0("Operated: ", operated, " (", operated_pct, "%)"))
    if (!is.na(top_condition))  insights <- c(insights, paste0("Top condition: ", top_condition))
    if (!is.na(top_hospital))   insights <- c(insights, paste0("Top hospital: ", top_hospital))
    if (!is.na(median_travel))  insights <- c(insights, paste0("Median travel time: ", median_travel, " hours"))
    if (context == "summary") {
      if (operated_pct < 50) {
        insights <- c(insights, "Recommendation: Consider reviewing barriers to surgery clearance and patient follow-up.")
      } else {
        insights <- c(insights, "Recommendation: Operative throughput looks healthy; monitor waiting list trends.")
      }
    } else if (context == "age") {
      avg_age <- tryCatch({ round(mean(data$AGE_YEARS, na.rm = TRUE), 1) }, error = function(e) NA)
      if (!is.na(avg_age)) insights <- c(insights, paste0("Average age: ", avg_age, " years"))
    } else if (context == "map") {
      most <- tryCatch({ data %>% group_by(PROVINCE) %>% summarise(n = n()) %>% arrange(desc(n)) %>% slice(1) }, error = function(e) NULL)
      if (!is.null(most)) insights <- c(insights, paste0("Highest patient concentration: ", most$PROVINCE[1], " (", most$n[1], ")"))
    }
    return(paste(insights, collapse = "\n"))
  }

  filtered_data <- reactive({
    req(patient_data())
    data <- patient_data()
    if (!"all" %in% input$filter_hospital && length(input$filter_hospital) > 0) {
      data <- data %>% filter(`Program Hospital` %in% input$filter_hospital)
    }
    if (!"all" %in% input$filter_gender && length(input$filter_gender) > 0) {
      data <- data %>% filter(GENDER %in% input$filter_gender)
    }
    if (!"all" %in% input$filter_condition && length(input$filter_condition) > 0) {
      data <- data %>% filter(`CONDITIONS(MEDICAL)` %in% input$filter_condition)
    }
    if (!"all" %in% input$filter_surgery && length(input$filter_surgery) > 0) {
      data <- data %>% filter(`CLEARED FOR SURGERY` %in% input$filter_surgery)
    }
    return(data)
  })

  observeEvent(input$load_sample, {
    withProgress(message = 'Loading sample data...', value = 0, {
      incProgress(0.5, detail = "Generating records...")
      data <- generate_sample_data(150)
      incProgress(0.3, detail = "Updating filters...")
      patient_data(data)
      updateSelectInput(session, "filter_hospital", choices = c("Select all" = "all", sort(unique(data$`Program Hospital`))))
      updateSelectInput(session, "filter_gender", choices = c("Select all" = "all", sort(unique(data$GENDER))))
      updateSelectInput(session, "filter_condition", choices = c("Select all" = "all", sort(unique(data$`CONDITIONS(MEDICAL)`))))
      updateSelectInput(session, "filter_surgery", choices = c("Select all" = "all", sort(unique(data$`CLEARED FOR SURGERY`))))
      incProgress(0.2, detail = "Complete!")
    })
    showNotification("? Sample data loaded successfully!", type = "message", duration = 3)
  })

  observeEvent(input$file_upload, {
    req(input$file_upload)
    withProgress(message = 'Loading Excel file...', value = 0, {
      tryCatch({
        incProgress(0.5, detail = "Reading file...")
        data <- read_excel(input$file_upload$datapath)
        if (!"OPERATED" %in% colnames(data)) {
          data$OPERATED <- ifelse(data$`CLEARED FOR SURGERY` == "Yes", "Yes", "No")
        }
        if (!"AGE_YEARS" %in% colnames(data)) {
          data$AGE_YEARS <- calculate_age(data$`DATE OF BIRTH`)
        }
        if (!"AGE_GROUP_DETAILED" %in% colnames(data)) {
          data$AGE_GROUP_DETAILED <- categorize_age_detailed(data$`DATE OF BIRTH`)
        }
        if (!"AGE_GROUP_5YEAR" %in% colnames(data)) {
          data$AGE_GROUP_5YEAR <- categorize_age_5year(data$`DATE OF BIRTH`)
        }
        incProgress(0.3, detail = "Processing data...")
        patient_data(data)
        updateSelectInput(session, "filter_hospital", choices = c("Select all" = "all", sort(unique(data$`Program Hospital`))))
        updateSelectInput(session, "filter_gender", choices = c("Select all" = "all", sort(unique(data$GENDER))))
        updateSelectInput(session, "filter_condition", choices = c("Select all" = "all", sort(unique(data$`CONDITIONS(MEDICAL)`))))
        updateSelectInput(session, "filter_surgery", choices = c("Select all" = "all", sort(unique(data$`CLEARED FOR SURGERY`))))
        incProgress(0.2, detail = "Complete!")
        showNotification("? Excel file loaded successfully!", type = "message", duration = 3)
      }, error = function(e) {
        showNotification(paste("? Error:", e$message), type = "error", duration = 10)
      })
    })
  })

  output$data_status <- renderText({
    if (is.null(patient_data())) {
      "? No data loaded yet\n\nPlease load sample data or upload an Excel file."
    } else {
      data <- patient_data()
      paste0("? DATA LOADED!\n\nTotal Records: ", nrow(data), "\n",
             "Hospitals: ", length(unique(data$`Program Hospital`)), "\n",
             "Age Range: ", round(min(data$AGE_YEARS, na.rm = TRUE), 1), " - ",
             round(max(data$AGE_YEARS, na.rm = TRUE), 1), " years")
    }
  })

  output$card_screened <- renderValueBox({
    data <- filtered_data(); req(data)
    valueBox(value = nrow(data), subtitle = "Total Screened Patients", icon = icon("users"), color = "blue")
  })
  output$card_operated <- renderValueBox({
    data <- filtered_data(); req(data)
    operated <- sum(data$OPERATED == "Yes", na.rm = TRUE)
    valueBox(value = operated, subtitle = "Operated Patients", icon = icon("check-circle"), color = "green")
  })
  output$card_waiting <- renderValueBox({
    data <- filtered_data(); req(data)
    waiting <- sum(data$`CLEARED FOR SURGERY` == "Yes" & data$OPERATED == "No", na.rm = TRUE)
    valueBox(value = waiting, subtitle = "Waiting for Surgery", icon = icon("clock"), color = "orange")
  })
  output$card_postponed <- renderValueBox({
    data <- filtered_data(); req(data)
    postponed <- sum(data$`CLEARED FOR SURGERY` == "Postponed", na.rm = TRUE)
    valueBox(value = postponed, subtitle = "Postponed", icon = icon("pause-circle"), color = "red")
  })

  output$travel_mean <- renderInfoBox({
    data <- filtered_data(); req(data)
    if ("TRAVEL DURATION HOURS" %in% colnames(data)) {
      mean_hours <- round(mean(data$`TRAVEL DURATION HOURS`, na.rm = TRUE), 1)
      infoBox("Mean Travel Time", paste(mean_hours, "hours"), icon = icon("route"), color = "blue", fill = TRUE)
    } else { infoBox("Mean Travel Time", "N/A", icon = icon("route"), color = "blue") }
  })
  output$travel_median <- renderInfoBox({
    data <- filtered_data(); req(data)
    if ("TRAVEL DURATION HOURS" %in% colnames(data)) {
      median_hours <- round(median(data$`TRAVEL DURATION HOURS`, na.rm = TRUE), 1)
      infoBox("Median Travel Time", paste(median_hours, "hours"), icon = icon("clock"), color = "purple", fill = TRUE)
    } else { infoBox("Median Travel Time", "N/A", icon = icon("clock"), color = "purple") }
  })
  output$travel_max <- renderInfoBox({
    data <- filtered_data(); req(data)
    if ("TRAVEL DURATION HOURS" %in% colnames(data)) {
      max_hours <- round(max(data$`TRAVEL DURATION HOURS`, na.rm = TRUE), 1)
      infoBox("Max Travel Time", paste(max_hours, "hours"), icon = icon("arrow-up"), color = "red", fill = TRUE)
    } else { infoBox("Max Travel Time", "N/A", icon = icon("arrow-up"), color = "red") }
  })
  output$travel_min <- renderInfoBox({
    data <- filtered_data(); req(data)
    if ("TRAVEL DURATION HOURS" %in% colnames(data)) {
      min_hours <- round(min(data$`TRAVEL DURATION HOURS`, na.rm = TRUE), 1)
      infoBox("Min Travel Time", paste(min_hours, "hours"), icon = icon("arrow-down"), color = "green", fill = TRUE)
    } else { infoBox("Min Travel Time", "N/A", icon = icon("arrow-down"), color = "green") }
  })

  output$summary_gender_chart <- renderPlotly({
    data <- filtered_data(); req(data)
    gender_summary <- data %>% group_by(GENDER) %>% summarise(count = n())
    plot_ly(gender_summary, labels = ~GENDER, values = ~count, type = 'pie', hole = 0.4,
            marker = list(colors = c('#E67E22', '#4A90E2')),
            textposition = 'inside', textinfo = 'label+percent') %>%
      layout(showlegend = TRUE, margin = list(l = 20, r = 20, t = 20, b = 40))
  })
  output$summary_surgery_chart <- renderPlotly({
    data <- filtered_data(); req(data)
    surgery_summary <- data %>% group_by(`CLEARED FOR SURGERY`) %>% summarise(count = n())
    plot_ly(surgery_summary, labels = ~`CLEARED FOR SURGERY`, values = ~count,
            type = 'pie', hole = 0.4,
            marker = list(colors = c('#4A90E2', '#9B4C6F', '#95A5A6')),
            textposition = 'inside', textinfo = 'label+percent') %>%
      layout(showlegend = TRUE, margin = list(l = 20, r = 20, t = 20, b = 40))
  })
  output$summary_conditions_chart <- renderPlotly({
    data <- filtered_data(); req(data)
    conditions_summary <- data %>% group_by(`CONDITIONS(MEDICAL)`) %>% summarise(count = n()) %>% arrange(desc(count))
    plot_ly(conditions_summary, x = ~`CONDITIONS(MEDICAL)`, y = ~count, type = 'bar',
            marker = list(color = '#9B4C6F')) %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "Number of Patients"))
  })
  output$dash_gender_pie <- renderPlotly({
    data <- filtered_data(); req(data)
    gender_data <- data %>% group_by(GENDER) %>% summarise(count = n())
    plot_ly(gender_data, labels = ~GENDER, values = ~count, type = 'pie',
            marker = list(colors = c('#9B4C6F', '#4A90E2')),
            textposition = 'inside', textinfo = 'label+percent') %>%
      layout(showlegend = TRUE, margin = list(l = 20, r = 100, t = 20, b = 20))
  })
  output$dash_surgery_gender <- renderPlotly({
    data <- filtered_data(); req(data)
    surgery_gender <- data %>% group_by(GENDER, `CLEARED FOR SURGERY`) %>% summarise(count = n(), .groups = 'drop')
    plot_ly(surgery_gender, x = ~`CLEARED FOR SURGERY`, y = ~count, color = ~GENDER,
            colors = c('#9B4C6F', '#4A90E2'), type = 'bar') %>%
      layout(barmode = 'stack', xaxis = list(title = ""), yaxis = list(title = "Number of Patients"))
  })
  output$dash_conditions_bar <- renderPlotly({
    data <- filtered_data(); req(data)
    conditions_data <- data %>% group_by(`CONDITIONS(MEDICAL)`) %>% summarise(count = n()) %>% arrange(desc(count))
    plot_ly(conditions_data, x = ~count, y = ~reorder(`CONDITIONS(MEDICAL)`, count),
            type = 'bar', orientation = 'h', marker = list(color = '#4A90E2')) %>%
      layout(xaxis = list(title = "Number of Patients"), yaxis = list(title = ""))
  })
  output$dash_conditions_surgery <- renderPlotly({
    data <- filtered_data(); req(data)
    cond_surgery <- data %>% group_by(`CONDITIONS(MEDICAL)`, `CLEARED FOR SURGERY`) %>% summarise(count = n(), .groups = 'drop')
    plot_ly(cond_surgery, x = ~`CONDITIONS(MEDICAL)`, y = ~count,
            color = ~`CLEARED FOR SURGERY`,
            colors = c('#4A90E2', '#9B4C6F', '#95A5A6'), type = 'bar') %>%
      layout(barmode = 'stack', xaxis = list(title = ""), yaxis = list(title = "Number of Patients"))
  })
  output$dash_hospital_bar <- renderPlotly({
    data <- filtered_data(); req(data)
    hospital_data <- data %>% group_by(`Program Hospital`) %>% summarise(count = n())
    plot_ly(hospital_data, x = ~`Program Hospital`, y = ~count, type = 'bar',
            marker = list(color = '#E67E22')) %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "Number of Patients"))
  })
  output$dash_province_bar <- renderPlotly({
    data <- filtered_data(); req(data)
    province_data <- data %>% group_by(PROVINCE) %>% summarise(count = n())
    plot_ly(province_data, x = ~PROVINCE, y = ~count, type = 'bar',
            marker = list(color = '#27AE60')) %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "Number of Patients"))
  })

  output$age_screened_detailed <- renderPlotly({
    data <- filtered_data(); req(data)
    age_order <- c("0-2 months", "3-11 months", "1 year", "2-4 years", "5-11 years", "12-18 years", "19-26 years", ">26 years")
    age_data <- data %>% group_by(AGE_GROUP_DETAILED) %>% summarise(count = n()) %>%
      mutate(AGE_GROUP_DETAILED = factor(AGE_GROUP_DETAILED, levels = age_order)) %>% arrange(AGE_GROUP_DETAILED)
    plot_ly(age_data, x = ~AGE_GROUP_DETAILED, y = ~count, type = 'bar',
            marker = list(color = '#9B4C6F', line = list(color = '#FFFFFF', width = 1)),
            text = ~count, textposition = 'outside',
            hovertemplate = paste('<b>%{x}</b><br>Patients: %{y}<extra></extra>')) %>%
      layout(xaxis = list(title = "Age Group"), yaxis = list(title = "Number of Patients"), margin = list(l = 60, r = 20, t = 20, b = 100))
  })
  output$age_screened_5year <- renderPlotly({
    data <- filtered_data(); req(data)
    age_order_5y <- c("0-4 years", "5-9 years", "10-14 years", "15-19 years", "20-24 years", "25-29 years", "30-34 years", "35-39 years", "40+ years")
    age_data <- data %>% group_by(AGE_GROUP_5YEAR) %>% summarise(count = n()) %>%
      mutate(AGE_GROUP_5YEAR = factor(AGE_GROUP_5YEAR, levels = age_order_5y)) %>% arrange(AGE_GROUP_5YEAR)
    plot_ly(age_data, x = ~AGE_GROUP_5YEAR, y = ~count, type = 'bar',
            marker = list(color = '#4A90E2', line = list(color = '#FFFFFF', width = 1)),
            text = ~count, textposition = 'outside',
            hovertemplate = paste('<b>%{x}</b><br>Patients: %{y}<extra></extra>')) %>%
      layout(xaxis = list(title = "Age Group (5-Year Intervals)"), yaxis = list(title = "Number of Patients"), margin = list(l = 60, r = 20, t = 20, b = 100))
  })
  output$age_operated_detailed <- renderPlotly({
    data <- filtered_data(); req(data)
    operated_data <- data %>% filter(OPERATED == "Yes")
    age_order <- c("0-2 months", "3-11 months", "1 year", "2-4 years", "5-11 years", "12-18 years", "19-26 years", ">26 years")
    age_data <- operated_data %>% group_by(AGE_GROUP_DETAILED) %>% summarise(count = n()) %>%
      mutate(AGE_GROUP_DETAILED = factor(AGE_GROUP_DETAILED, levels = age_order)) %>% arrange(AGE_GROUP_DETAILED)
    plot_ly(age_data, x = ~AGE_GROUP_DETAILED, y = ~count, type = 'bar',
            marker = list(color = '#27AE60', line = list(color = '#FFFFFF', width = 1)),
            text = ~count, textposition = 'outside',
            hovertemplate = paste('<b>%{x}</b><br>Operated: %{y}<extra></extra>')) %>%
      layout(xaxis = list(title = "Age Group"), yaxis = list(title = "Number of Operated Patients"), margin = list(l = 60, r = 20, t = 20, b = 100))
  })
  output$age_operated_5year <- renderPlotly({
    data <- filtered_data(); req(data)
    operated_data <- data %>% filter(OPERATED == "Yes")
    age_order_5y <- c("0-4 years", "5-9 years", "10-14 years", "15-19 years", "20-24 years", "25-29 years", "30-34 years", "35-39 years", "40+ years")
    age_data <- operated_data %>% group_by(AGE_GROUP_5YEAR) %>% summarise(count = n()) %>%
      mutate(AGE_GROUP_5YEAR = factor(AGE_GROUP_5YEAR, levels = age_order_5y)) %>% arrange(AGE_GROUP_5YEAR)
    plot_ly(age_data, x = ~AGE_GROUP_5YEAR, y = ~count, type = 'bar',
            marker = list(color = '#E67E22', line = list(color = '#FFFFFF', width = 1)),
            text = ~count, textposition = 'outside',
            hovertemplate = paste('<b>%{x}</b><br>Operated: %{y}<extra></extra>')) %>%
      layout(xaxis = list(title = "Age Group (5-Year Intervals)"), yaxis = list(title = "Number of Operated Patients"), margin = list(l = 60, r = 20, t = 20, b = 100))
  })
  output$age_comparison_chart <- renderPlotly({
    data <- filtered_data(); req(data)
    age_order <- c("0-2 months", "3-11 months", "1 year", "2-4 years", "5-11 years", "12-18 years", "19-26 years", ">26 years")
    all_screened <- data %>% group_by(AGE_GROUP_DETAILED) %>% summarise(Screened = n())
    operated <- data %>% filter(OPERATED == "Yes") %>% group_by(AGE_GROUP_DETAILED) %>% summarise(Operated = n())
    comparison <- full_join(all_screened, operated, by = "AGE_GROUP_DETAILED") %>%
      replace(is.na(.), 0) %>%
      mutate(AGE_GROUP_DETAILED = factor(AGE_GROUP_DETAILED, levels = age_order)) %>% arrange(AGE_GROUP_DETAILED)
    plot_ly(comparison) %>%
      add_trace(x = ~AGE_GROUP_DETAILED, y = ~Screened, type = 'bar', name = 'All Screened', marker = list(color = '#9B4C6F')) %>%
      add_trace(x = ~AGE_GROUP_DETAILED, y = ~Operated, type = 'bar', name = 'Operated', marker = list(color = '#27AE60')) %>%
      layout(barmode = 'group', xaxis = list(title = "Age Group"), yaxis = list(title = "Number of Patients"),
             legend = list(x = 0.7, y = 1), margin = list(l = 60, r = 20, t = 20, b = 100))
  })

  output$data_table <- DT::renderDT({
    data <- filtered_data(); req(data)
    display_data <- data %>%
      dplyr::select(`REDCAP NUMBER`, `Program Hospital`, GENDER,
                    `AGE (Years)` = AGE_YEARS, `Age Group` = AGE_GROUP_DETAILED,
                    `CONDITIONS(MEDICAL)`, PROCEDURE, `CLEARED FOR SURGERY`,
                    OPERATED, PROVINCE, DISTRICT, `Travel Hours` = `TRAVEL DURATION HOURS`) %>%
      dplyr::mutate(`AGE (Years)` = round(`AGE (Years)`, 1)) %>% as.data.frame()
    DT::datatable(display_data,
      options = list(pageLength = 25, scrollX = TRUE, dom = 'Bfrtip',
                     buttons = c('copy', 'csv', 'excel'), searchHighlight = TRUE,
                     autoWidth = TRUE, responsive = TRUE),
      filter = 'top', rownames = FALSE, class = 'cell-border stripe hover',
      extensions = 'Buttons', escape = TRUE)
  }, server = TRUE)

  output$download_data <- downloadHandler(
    filename = function() { paste("health_data_", Sys.Date(), ".csv", sep = "") },
    content = function(file) { write.csv(filtered_data(), file, row.names = FALSE) }
  )

  output$upload_notes <- renderText({
    paste0("Instructions:\n",
           "- Click 'Load Sample Data' to populate demo records.\n",
           "- Or upload an Excel file in the 'Data Source' tab.\n",
           "- Use filters in the sidebar to narrow data.\n",
           "- If the table doesn't show data, ensure the file has columns: Program Hospital, DATE OF BIRTH, CLEARED FOR SURGERY, etc.")
  })

  output$insights_summary <- renderText({ generate_insights(filtered_data(), "summary") })
  output$insights_dashboard <- renderText({ generate_insights(filtered_data(), "general") })
  output$insights_age <- renderText({ generate_insights(filtered_data(), "age") })
  output$insights_map <- renderText({ generate_insights(filtered_data(), "map") })
  output$insights_data <- renderText({ generate_insights(filtered_data(), "general") })

  observeEvent(input$reset_filters, {
    updateSelectInput(session, "filter_hospital", selected = "all")
    updateSelectInput(session, "filter_gender", selected = "all")
    updateSelectInput(session, "filter_condition", selected = "all")
    updateSelectInput(session, "filter_surgery", selected = "all")
    showNotification("Filters reset!", type = "message", duration = 2)
  })

  province_coords <- data.frame(
    PROVINCE = c("Kigali", "Northern", "Southern", "Eastern", "Western"),
    lat      = c(-1.9536, -1.5000, -2.5969, -1.9500, -2.3500),
    lng      = c(30.0606, 29.9167, 29.7500, 30.5000, 29.2500)
  )

  map_data <- reactive({
    data <- filtered_data(); req(data)
    data$PROVINCE <- tools::toTitleCase(tolower(data$PROVINCE))
    if (input$map_level == "province") {
      map_summary <- data %>% group_by(PROVINCE) %>% summarise(
        total = n(),
        operated = sum(OPERATED == "Yes", na.rm = TRUE),
        waiting = sum(`CLEARED FOR SURGERY` == "Yes" & OPERATED == "No", na.rm = TRUE),
        postponed = sum(`CLEARED FOR SURGERY` == "Postponed", na.rm = TRUE),
        clearance_rate = if (n() == 0) 0 else round(sum(`CLEARED FOR SURGERY` == "Yes", na.rm = TRUE) / n() * 100, 1),
        .groups = 'drop'
      ) %>% left_join(province_coords, by = "PROVINCE")
    } else {
      map_summary <- data %>% group_by(PROVINCE, DISTRICT) %>% summarise(
        total = n(),
        operated = sum(OPERATED == "Yes", na.rm = TRUE),
        waiting = sum(`CLEARED FOR SURGERY` == "Yes" & OPERATED == "No", na.rm = TRUE),
        postponed = sum(`CLEARED FOR SURGERY` == "Postponed", na.rm = TRUE),
        clearance_rate = if (n() == 0) 0 else round(sum(`CLEARED FOR SURGERY` == "Yes", na.rm = TRUE) / n() * 100, 1),
        .groups = 'drop'
      ) %>% left_join(province_coords, by = "PROVINCE") %>%
        mutate(lat = lat + runif(n(), -0.15, 0.15), lng = lng + runif(n(), -0.15, 0.15))
    }
    return(map_summary)
  })

  output$rwanda_map <- renderLeaflet({
    leaflet() %>%
      addTiles(urlTemplate = "https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png",
               attribution = '&copy; OpenStreetMap contributors') %>%
      setView(lng = 29.8739, lat = -1.9403, zoom = 8)
  })

  observe({
    req(map_data())
    data <- map_data()
    if (nrow(data) == 0) { leafletProxy("rwanda_map") %>% clearShapes() %>% clearControls(); return() }
    metric <- input$map_metric
    if (!(metric %in% names(data))) metric <- "total"
    values <- data[[metric]]
    if (is.null(values) || length(values) == 0 || all(is.na(values))) {
      leafletProxy("rwanda_map") %>% clearShapes() %>% clearControls(); return()
    }
    values[is.na(values)] <- 0
    if (metric == "clearance_rate") {
      pal <- colorNumeric(palette = c("#E74C3C", "#F39C12", "#F1C40F", "#2ECC71", "#27AE60"), domain = c(0, 100))
      metric_label <- "Clearance Rate"; metric_suffix <- "%"
    } else {
      max_val <- suppressWarnings(max(values, na.rm = TRUE))
      if (!is.finite(max_val) || max_val <= 0) max_val <- 1
      pal <- colorNumeric(palette = c("#FEF5E7", "#F8C471", "#E67E22", "#CA6F1E", "#9B4C6F"), domain = c(0, max_val))
      metric_label <- switch(metric, "total" = "Total Patients", "operated" = "Operated",
                             "waiting" = "Waiting", "postponed" = "Postponed", "Metric")
      metric_suffix <- ""
    }
    safe_col <- function(df, col) { if (col %in% names(df)) df[[col]] else rep(NA, nrow(df)) }
    if (input$map_level == "province") {
      labels <- sprintf("<strong>%s Province</strong><br/>Total Patients: %s<br/>Operated: %s<br/>Waiting: %s<br/>Postponed: %s<br/>Clearance Rate: %s%%",
                        safe_col(data, "PROVINCE"), safe_col(data, "total"), safe_col(data, "operated"),
                        safe_col(data, "waiting"), safe_col(data, "postponed"), safe_col(data, "clearance_rate")) %>% lapply(htmltools::HTML)
    } else {
      labels <- sprintf("<strong>%s District</strong><br/><em>(%s Province)</em><br/>Total Patients: %s<br/>Operated: %s<br/>Waiting: %s<br/>Postponed: %s<br/>Clearance Rate: %s%%",
                        safe_col(data, "DISTRICT"), safe_col(data, "PROVINCE"), safe_col(data, "total"),
                        safe_col(data, "operated"), safe_col(data, "waiting"), safe_col(data, "postponed"), safe_col(data, "clearance_rate")) %>% lapply(htmltools::HTML)
    }
    radius_values <- sqrt(pmax(values, 1)) * 8
    tryCatch({
      leafletProxy("rwanda_map", data = data) %>%
        clearShapes() %>% clearControls() %>%
        addCircleMarkers(lng = ~lng, lat = ~lat, radius = radius_values, color = "#FFFFFF",
                         fillColor = ~pal(values), weight = 2, opacity = 1, fillOpacity = 0.7,
                         label = labels,
                         labelOptions = labelOptions(style = list("font-weight" = "normal", padding = "3px 8px"),
                                                     textsize = "13px", direction = "auto")) %>%
        addLegend(position = "bottomright", pal = pal, values = values, title = metric_label,
                  opacity = 0.7, labFormat = labelFormat(suffix = metric_suffix))
    }, error = function(e) {
      showNotification(paste("Map update error:", e$message), type = "warning", duration = 5)
    })
  })

  observeEvent(input$refresh_map, {
    showNotification("Map refreshed!", type = "message", duration = 2)
  })

  output$top_regions_table <- renderTable({
    data <- map_data(); req(data)
    if (input$map_level == "province") {
      data %>% arrange(desc(total)) %>% select(Province = PROVINCE, Patients = total) %>% head(5)
    } else {
      data %>% arrange(desc(total)) %>% select(District = DISTRICT, Patients = total) %>% head(10)
    }
  }, striped = TRUE, hover = TRUE, bordered = TRUE)

  output$map_summary <- renderText({
    data <- map_data(); req(data)
    total_locations <- nrow(data)
    total_patients <- sum(data$total, na.rm = TRUE)
    avg_per_location <- if (total_locations > 0) round(total_patients / total_locations, 1) else 0
    max_location <- data %>% filter(total == max(total, na.rm = TRUE)) %>% head(1)
    location_name <- if (input$map_level == "province") max_location$PROVINCE else paste0(max_location$DISTRICT, " (", max_location$PROVINCE, ")")
    paste0("Total Locations: ", total_locations, "\nTotal Patients: ", total_patients, "\n",
           "Avg per Location: ", avg_per_location, "\n\nHighest Count:\n", location_name, "\n(", max_location$total, " patients)")
  })

  output$map_province_chart <- renderPlotly({
    data <- filtered_data(); req(data)
    province_data <- data %>% group_by(PROVINCE) %>% summarise(
      Total = n(), Operated = sum(OPERATED == "Yes", na.rm = TRUE),
      Waiting = sum(`CLEARED FOR SURGERY` == "Yes" & OPERATED == "No", na.rm = TRUE)) %>% arrange(desc(Total))
    plot_ly(province_data) %>%
      add_trace(x = ~PROVINCE, y = ~Total, type = 'bar', name = 'Total', marker = list(color = '#9B4C6F')) %>%
      add_trace(x = ~PROVINCE, y = ~Operated, type = 'bar', name = 'Operated', marker = list(color = '#27AE60')) %>%
      add_trace(x = ~PROVINCE, y = ~Waiting, type = 'bar', name = 'Waiting', marker = list(color = '#4A90E2')) %>%
      layout(barmode = 'group', xaxis = list(title = ""), yaxis = list(title = "Number of Patients"),
             legend = list(x = 0.7, y = 1), margin = list(l = 60, r = 20, t = 20, b = 80))
  })
  output$map_district_chart <- renderPlotly({
    data <- filtered_data(); req(data)
    district_data <- data %>% group_by(DISTRICT) %>% summarise(count = n()) %>% arrange(desc(count)) %>% head(10)
    plot_ly(district_data, x = ~count, y = ~reorder(DISTRICT, count), type = 'bar', orientation = 'h',
            marker = list(color = '#E67E22', line = list(color = '#FFFFFF', width = 1)),
            hovertemplate = paste('<b>%{y}</b><br>Patients: %{x}<extra></extra>')) %>%
      layout(xaxis = list(title = "Number of Patients"), yaxis = list(title = ""), margin = list(l = 120, r = 20, t = 20, b = 60))
  })
}

# -----------------------------------------------------------------------------
# RUN APPLICATION
# -----------------------------------------------------------------------------
shinyApp(ui = ui, server = server)
