# ==========================================
# RWANDA HEALTH METRICS DASHBOARD
# Step 3: Age Groups, Travel Duration & Data Table
# ==========================================

library(shiny)
library(shinydashboard)
library(readxl)
library(dplyr)
library(ggplot2)
library(plotly)
library(DT)
library(leaflet)
library(lubridate)
library(rsconnect)
library(leaflet)
library(raster)

# Optional: set remote logo URL via environment variable `OPERATION_SMILE_LOGO_URL`
# e.g. Sys.setenv(OPERATION_SMILE_LOGO_URL = 'https://example.org/logo.png')
# If no env var is provided, default to the public Operation Smile logo URL
logo_url <- Sys.getenv("OPERATION_SMILE_LOGO_URL", unset = "")
if (!nzchar(logo_url)) {
  # User-provided Google Drive file (shared view) converted to direct view URL
  logo_url <- "https://drive.google.com/uc?export=view&id=1_xgNsUBwvk-S3ibef7yedpsC7s43SAzM"
}
#install.packages(c("raster","leaflet"))
#install.packages('rsconnect')

# ==========================================
# HELPER FUNCTIONS
# ==========================================

# Calculate age in years from date of birth
calculate_age <- function(dob, reference_date = Sys.Date()) {
  age <- as.numeric(difftime(reference_date, dob, units = "days")) / 365.25
  return(age)
}

# Calculate age in months for infants
calculate_age_months <- function(dob, reference_date = Sys.Date()) {
  months <- as.numeric(difftime(reference_date, dob, units = "days")) / 30.44
  return(months)
}

# Categorize age into detailed groups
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

# Categorize age into 5-year intervals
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

# ==========================================
# GENERATE SAMPLE DATA FUNCTION
# ==========================================

generate_sample_data <- function(n = 150) {
  set.seed(123)

  provinces <- c("Kigali", "Northern", "Southern", "Eastern", "Western")
  hospitals <- c("BUSHENGE", "KIBUYE", "RWINKWAVU", "BUTARO", "KIREHE")
  conditions <- c("Contracture", "Cleft", "Mass Excision", "Keloids", "Other")
  procedures <- c("Cleft Lip Repair", "Contracture Release", "Mass Excision",
                  "Keloid Excision", "Scar Revision")

  districts_map <- list(
    "Kigali" = c("Gasabo", "Kicukiro", "Nyarugenge"),
    "Northern" = c("Gicumbi", "Musanze", "Burera"),
    "Southern" = c("Huye", "Nyanza", "Muhanga"),
    "Eastern" = c("Kayonza", "Kirehe", "Ngoma"),
    "Western" = c("Karongi", "Rubavu", "Rusizi")
  )

  data <- data.frame(
    `Program Hospital` = sample(hospitals, n, replace = TRUE),
    `REDCAP NUMBER` = paste0("RDC", sprintf("%05d", 1:n)),
    `FIRST NAME` = paste0("Patient_", 1:n),
    `LAST NAME` = paste0("LastName_", 1:n),
    GENDER = sample(c("F", "M"), n, replace = TRUE, prob = c(0.42, 0.58)),
    `CLEARED FOR SURGERY` = sample(c("Yes", "No", "Postponed"), n, replace = TRUE,
                                   prob = c(0.60, 0.25, 0.15)),
    `DATE OF BIRTH` = sample(seq(as.Date("1960-01-01"), as.Date("2024-12-31"), by = "day"),
                             n, replace = TRUE),
    PROVINCE = sample(provinces, n, replace = TRUE),
    WEIGHT = round(runif(n, 45, 95), 1),
    HEIGHT = round(runif(n, 150, 185), 1),
    `CONDITIONS(MEDICAL)` = sample(conditions, n, replace = TRUE,
                                   prob = c(0.35, 0.25, 0.20, 0.10, 0.10)),
    PROCEDURE = sample(procedures, n, replace = TRUE),
    `PROCEDURE DATE/SURGERY DATE` = sample(seq(as.Date("2023-01-01"),
                                               as.Date("2025-01-15"), by = "day"),
                                           n, replace = TRUE),
    `TRAVEL DURATION HOURS` = round(runif(n, 0.5, 12), 1),  # Travel time in hours
    check.names = FALSE
  )

  # Add operated status
  data$OPERATED <- ifelse(data$`CLEARED FOR SURGERY` == "Yes" &
                            !is.na(data$`PROCEDURE DATE/SURGERY DATE`),
                          "Yes", "No")

  # Calculate ages
  data$AGE_YEARS <- calculate_age(data$`DATE OF BIRTH`)
  data$AGE_GROUP_DETAILED <- categorize_age_detailed(data$`DATE OF BIRTH`)
  data$AGE_GROUP_5YEAR <- categorize_age_5year(data$`DATE OF BIRTH`)

  data$DISTRICT <- sapply(data$PROVINCE, function(p) sample(districts_map[[p]], 1))
  data$SECTOR <- paste0("Sector_", sample(1:3, n, replace = TRUE))

  return(data)
}

# ==========================================
# UI DEFINITION
# ==========================================

ui <- dashboardPage(
  skin = "purple",

  dashboardHeader(
    title = tags$a(href = '#',
      tags$div(style = "display:flex; align-items:center;",
               tags$img(src = ifelse(nzchar(logo_url), logo_url, "logo.svg"), height = "64", style = "margin-right:12px;"),
               tags$div(
                 tags$div("Operation Smile Rwanda", style = "font-size:20px; font-weight:700; color: #FFFFFF;"),
                 tags$div("Health operations metrics dashboard", style = "font-size:12px; color: #F5F5F5;")
               )
      )
    ),
    titleWidth = 420
  ),

  dashboardSidebar(
    width = 300,
    sidebarMenu(
      id = "sidebar_menu",

      menuItem("📁 Data Source", tabName = "upload", icon = icon("database")),
      menuItem("📊 Summary overview", tabName = "Summary", icon = icon("dashboard")),
      menuItem("📈 Dashboard", tabName = "dashboard", icon = icon("chart-line")),
      menuItem("👥 Age Analysis", tabName = "age_analysis", icon = icon("birthday-cake")),
      menuItem("🗺️ Geographic Map", tabName = "map", icon = icon("map-marked-alt")),
      menuItem("📋 Data View", tabName = "data", icon = icon("table")),

      hr(),

      h2("Filters", style = "padding-left: 15px; color: white;"),
      #selectInput("filter_age_group","Gender:",
       #           choices = c("Select all"="all"),selected = "all",multiple = TRUE),
      #This shows that it is possible to add other filters depending on conditions set.

      selectInput("filter_hospital", "Program Hospital:",
                  choices = c("Select all" = "all"), selected = "all", multiple = TRUE),

      selectInput("filter_gender", "Gender:",
                  choices = c("Select all" = "all"), selected = "all", multiple = TRUE),

      selectInput("filter_condition", "Condition:",
                  choices = c("Select all" = "all"), selected = "all", multiple = TRUE),

      selectInput("filter_surgery", "Surgery Status:",
                  choices = c("Select all" = "all"), selected = "all", multiple = TRUE),

      actionButton("reset_filters", "Reset Filters(all)",
                   icon = icon("refresh"),
                   style = "width: 90%; margin: 10px 5%;")
    )
  ),

  dashboardBody(
    tags$head(
      tags$style(HTML("
        /* Custom color palette */
        .bg-maroon { background-color: #9B4C6F !important; }
        .bg-blue { background-color: #4A90E2 !important; }
        .bg-teal { background-color: #5DADE2 !important; }
        .bg-orange { background-color: #E67E22 !important; }

        /* Value boxes */
        .small-box { border-radius: 8px; box-shadow: 0 3px 6px rgba(0,0,0,0.15); }
        .small-box h3 { font-size: 42px; font-weight: bold; margin: 10px 0; }
        .small-box p { font-size: 16px; font-weight: 500; }
        .small-box .icon { font-size: 70px; top: 15px; right: 15px; }

        /* Info boxes for stats */
        .info-box {
          min-height: 90px;
          border-radius: 8px;
          box-shadow: 0 2px 4px rgba(0,0,0,0.1);
          margin-bottom: 15px;
        }
        .info-box-icon { border-radius: 8px 0 0 8px; }
        .info-box-content { padding: 10px 10px 10px 10px; }
        .info-box-text { font-size: 14px; font-weight: 500; }
        .info-box-number { font-size: 28px; font-weight: bold; }

        /* Box styling */
        .box { border-radius: 8px; box-shadow: 0 2px 4px rgba(0,0,0,0.1); }
        .box-header { border-radius: 8px 8px 0 0; }

        /* Button styling */
        .btn-sample {
          background-color: #605ca8;
          color: white;
          width: 100%;
          margin: 10px 0;
          padding: 12px;
          font-size: 16px;
          font-weight: 500;
        }
        .btn-sample:hover { background-color: #4e4a8f; color: white; }

        /* DataTable styling */
        .dataTables_wrapper { padding: 10px; }
      "))
    ),

    tabItems(

      # ==========================================
      # DATA SOURCE TAB
      # ==========================================
      tabItem(
        tabName = "upload",
        fluidRow(
          box(
            title = "Choose Data Source",
            status = "primary",
            solidHeader = TRUE,
            width = 6,

            h4("Option 1: Use Sample Data (For Testing)"),
            p("Click below to load sample patient records with different variable which resembles original data."),
            actionButton("load_sample",
                         "Load Sample Data",
                         icon = icon("play-circle"),
                         class = "btn-sample"),

            hr(),

            h4("📂 Option 2: Upload Your Excel File"),
            fileInput("file_upload",
                      "Choose Excel File (.xlsx or .xls)",
                      accept = c(".xlsx", ".xls"),
                      buttonLabel = "Browse...",
                      placeholder = "No file selected")
          ),

          box(
            title = "Data Status",
            status = "info",
            solidHeader = TRUE,
            width = 6,
            verbatimTextOutput("data_status")
          ),
         box(
        title = "Basic notes (Upload Help)",
        status = "info",
        solidHeader = TRUE,
        width = 6,
        verbatimTextOutput("upload_notes")
      )
        )
      ),
      # ==========================================
      # SUMMARY TAB
      # ==========================================
      tabItem(
        tabName = "Summary",

        h2("Program Overview", style = "margin: 0 0 20px 15px; font-weight: 600;"),

        # Main Summary Cards
        fluidRow(
          valueBoxOutput("card_screened", width = 3),
          valueBoxOutput("card_operated", width = 3),
          valueBoxOutput("card_waiting", width = 3),
          valueBoxOutput("card_postponed", width = 3)
        ),

        br(),

        # Charts (balanced layout: three equal columns)
        fluidRow(
          box(
            title = "Gender Distribution",
            status = "primary",
            solidHeader = TRUE,
            width = 4,
            plotlyOutput("summary_gender_chart", height = "300px")
          ),

          box(
            title = "Surgery Clearance Status",
            status = "primary",
            solidHeader = TRUE,
            width = 4,
            plotlyOutput("summary_surgery_chart", height = "300px")
          ),

          box(
            title = "Top Conditions Treated",
            status = "info",
            solidHeader = TRUE,
            width = 4,
            plotlyOutput("summary_conditions_chart", height = "300px")
          )
        )
        ,
        fluidRow(
          box(
            title = "Insights (AI-driven)",
            status = "warning",
            solidHeader = TRUE,
            width = 12,
            verbatimTextOutput("insights_summary")
          )
        )
      ),

      # ==========================================
      # DASHBOARD TAB
      # ==========================================
      tabItem(
        tabName = "dashboard",

        h3("Detailed Analytics", style = "margin: 0 0 20px 15px; font-weight: 600;"),
        h4("Travel Duration Statistics", style = "margin: 0 0 15px 15px; font-weight: 600;"),

        # Travel Duration Cards
        fluidRow(
          infoBoxOutput("travel_mean", width = 3),
          infoBoxOutput("travel_median", width = 3),
          infoBoxOutput("travel_max", width = 3),
          infoBoxOutput("travel_min", width = 3)
        ),

        br(),

        fluidRow(
          box(
            title = "Patients by Gender",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("dash_gender_pie", height = "350px")
          ),

          box(
            title = "Surgery Clearance by Gender",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("dash_surgery_gender", height = "350px")
          )
        ),

        fluidRow(
          box(
            title = "Conditions Distribution",
            status = "info",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("dash_conditions_bar", height = "350px")
          ),

          box(
            title = "Conditions by Surgery Clearance",
            status = "info",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("dash_conditions_surgery", height = "350px")
          )
        ),

        fluidRow(
          box(
            title = "Insights (AI-driven)",
            status = "warning",
            solidHeader = TRUE,
            width = 12,
            verbatimTextOutput("insights_dashboard")
          )
        ),

        fluidRow(
          box(
            title = "Patients by Hospital Program",
            status = "warning",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("dash_hospital_bar", height = "350px")
          ),

          box(
            title = "Patients by Province",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("dash_province_bar", height = "350px")
          )
        )
      ),

      # ==========================================
      # AGE ANALYSIS TAB (NEW!)
      # ==========================================
      tabItem(
        tabName = "age_analysis",

        h3("Age Group Analysis", style = "margin: 0 0 20px 15px; font-weight: 600;"),

        # Age Distribution: balanced two-column layout for quick comparison
        fluidRow(
          box(
            title = "Age Distribution - All Screened (Detailed)",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("age_screened_detailed", height = "350px")
          ),

          box(
            title = "Age Distribution - All Screened (5-Year)",
            status = "info",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("age_screened_5year", height = "350px")
          )
        ),

        fluidRow(
          box(
            title = "Age Distribution - Operated (Detailed)",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("age_operated_detailed", height = "350px")
          ),

          box(
            title = "Age Distribution - Operated (5-Year)",
            status = "warning",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("age_operated_5year", height = "350px")
          )
        ),

        # Comparison Chart (full width)
        fluidRow(
          box(
            title = "Age Distribution Comparison: Screened vs Operated",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            plotlyOutput("age_comparison_chart", height = "400px")
          )
        )
        ,
        fluidRow(
          box(
            title = "Insights (AI-driven)",
            status = "warning",
            solidHeader = TRUE,
            width = 12,
            verbatimTextOutput("insights_age")
          )
        )
      ),

      # ==========================================
      # GEOGRAPHIC MAP TAB (NEW!)
      # ==========================================
      tabItem(
        tabName = "map",

        h3("Geographic Distribution - Rwanda", style = "margin: 0 0 20px 15px; font-weight: 600;"),

        # Map Controls
        fluidRow(
          box(
            title = "Map Settings",
            status = "primary",
            solidHeader = TRUE,
            width = 12,

            fluidRow(
              column(4,
                     selectInput("map_metric", "Select Metric to Display:",
                                 choices = c(
                                   "Total Patients" = "total",
                                   "Operated Patients" = "operated",
                                   "Waiting Patients" = "waiting",
                                   "Postponed Patients" = "postponed",
                                   "Surgery Clearance Rate (%)" = "clearance_rate"
                                 ),
                                 selected = "total")
              ),
              column(4,
                     selectInput("map_level", "Geographic Level:",
                                 choices = c("Province" = "province", "District" = "district"),
                                 selected = "province")
              ),
              column(4,
                     br(),
                     actionButton("refresh_map", "Refresh Map",
                                  icon = icon("sync"),
                                  style = "margin-top: 5px;")
              )
            )
          )
        ),

        # Map Display
        fluidRow(
          box(
            title = "Interactive Rwanda Map",
            status = "info",
            solidHeader = TRUE,
            width = 8,
            leafletOutput("rwanda_map", height = "600px")
          ),

          # Map Statistics Panel
          box(
            title = "Map Statistics",
            status = "success",
            solidHeader = TRUE,
            width = 4,

            h4("Top Regions by Patient Count", style = "margin-top: 0;"),
            tableOutput("top_regions_table"),

            hr(),

            h4("Distribution Summary"),
            verbatimTextOutput("map_summary")
            ,
            hr(),
            verbatimTextOutput("insights_map")
          )
        ),

        # Province/District Breakdown Charts
        fluidRow(
          box(
            title = "Patients by Province",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("map_province_chart", height = "350px")
          ),

          box(
            title = "Top 10 Districts",
            status = "warning",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("map_district_chart", height = "350px")
          )
        )
      ),

      # ==========================================
      # DATA VIEW TAB
      # ==========================================
      tabItem(
        tabName = "data",

        h3("Patient Data Table", style = "margin: 0 0 20px 15px; font-weight: 600;"),

        fluidRow(
          box(
            title = "Interactive Data Table",
            status = "primary",
            solidHeader = TRUE,
            width = 12,

            box(
              title = "Insights (AI-driven)",
              status = "warning",
              solidHeader = TRUE,
              width = 12,
              verbatimTextOutput("insights_data")
            ),

            downloadButton("download_data", "Download Filtered Data",
                           style = "margin-bottom: 15px;"),

            DTOutput("data_table")
          )
        )
      )
    )
  )
)

# ==========================================
# SERVER LOGIC
# ==========================================

server <- function(input, output, session) {

  patient_data <- reactiveVal(NULL)

  # Helper: generate simple AI-style insights based on filtered data
  generate_insights <- function(data, context = "general") {
    if (is.null(data) || nrow(data) == 0) {
      return("No data available. Load sample data or upload an Excel file to see insights.")
    }

    total <- nrow(data)
    operated <- sum(data$OPERATED == "Yes", na.rm = TRUE)
    operated_pct <- round(operated / total * 100, 1)
    top_condition <- tryCatch({
      tbl <- data %>% group_by(`CONDITIONS(MEDICAL)`) %>% summarise(n = n()) %>% arrange(desc(n))
      paste0(tbl$`CONDITIONS(MEDICAL)`[1], " (", tbl$n[1], " cases)")
    }, error = function(e) NA)
    top_hospital <- tryCatch({
      tbl <- data %>% group_by(`Program Hospital`) %>% summarise(n = n()) %>% arrange(desc(n))
      paste0(tbl$`Program Hospital`[1], " (", tbl$n[1], " records)")
    }, error = function(e) NA)
    median_travel <- if ("TRAVEL DURATION HOURS" %in% colnames(data)) round(median(data$`TRAVEL DURATION HOURS`, na.rm = TRUE),1) else NA

    insights <- c()
    insights <- c(insights, paste0("Total records: ", total))
    insights <- c(insights, paste0("Operated: ", operated, " (", operated_pct, "% )"))
    if (!is.na(top_condition)) insights <- c(insights, paste0("Top condition: ", top_condition))
    if (!is.na(top_hospital)) insights <- c(insights, paste0("Top hospital: ", top_hospital))
    if (!is.na(median_travel)) insights <- c(insights, paste0("Median travel time: ", median_travel, " hours"))

    # Context-specific add-ons
    if (context == "summary") {
      # quick recommendation
      if (operated_pct < 50) {
        insights <- c(insights, "Recommendation: Consider reviewing barriers to surgery clearance and patient follow-up.")
      } else {
        insights <- c(insights, "Recommendation: Operative throughput looks healthy; monitor waiting list trends.")
      }
    } else if (context == "age") {
      # age-specific suggestion
      avg_age <- tryCatch({ round(mean(data$AGE_YEARS, na.rm = TRUE),1) }, error = function(e) NA)
      if (!is.na(avg_age)) insights <- c(insights, paste0("Average age: ", avg_age, " years"))
    } else if (context == "map") {
      # geographic suggestion
      most <- tryCatch({ data %>% group_by(PROVINCE) %>% summarise(n = n()) %>% arrange(desc(n)) %>% slice(1) }, error = function(e) NULL)
      if (!is.null(most)) insights <- c(insights, paste0("Highest patient concentration: ", most$PROVINCE[1], " (", most$n[1], ")"))
    }

    return(paste(insights, collapse = "\n"))
  }

  # ==========================================
  # FILTERED DATA
  # ==========================================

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

  # ==========================================
  # LOAD SAMPLE DATA
  # ==========================================

  observeEvent(input$load_sample, {
    withProgress(message = 'Loading sample data...', value = 0, {
      incProgress(0.5, detail = "Generating records...")
      data <- generate_sample_data(150)

      incProgress(0.3, detail = "Updating filters...")
      patient_data(data)

      updateSelectInput(session, "filter_hospital",
                        choices = c("Select all" = "all", sort(unique(data$`Program Hospital`))))
      updateSelectInput(session, "filter_gender",
                        choices = c("Select all" = "all", sort(unique(data$GENDER))))
      updateSelectInput(session, "filter_condition",
                        choices = c("Select all" = "all", sort(unique(data$`CONDITIONS(MEDICAL)`))))
      updateSelectInput(session, "filter_surgery",
                        choices = c("Select all" = "all", sort(unique(data$`CLEARED FOR SURGERY`))))

      incProgress(0.2, detail = "Complete!")
    })
    showNotification("✅ Sample data loaded successfully!", type = "message", duration = 3)
  })

  # ==========================================
  # UPLOAD EXCEL FILE
  # ==========================================

  observeEvent(input$file_upload, {
    req(input$file_upload)
    withProgress(message = 'Loading Excel file...', value = 0, {
      tryCatch({
        incProgress(0.5, detail = "Reading file...")
        data <- read_excel(input$file_upload$datapath)

        # Add calculated columns if not present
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

        updateSelectInput(session, "filter_hospital",
                          choices = c("Select all" = "all", sort(unique(data$`Program Hospital`))))
        updateSelectInput(session, "filter_gender",
                          choices = c("Select all" = "all", sort(unique(data$GENDER))))
        updateSelectInput(session, "filter_condition",
                          choices = c("Select all" = "all", sort(unique(data$`CONDITIONS(MEDICAL)`))))
        updateSelectInput(session, "filter_surgery",
                          choices = c("Select all" = "all", sort(unique(data$`CLEARED FOR SURGERY`))))

        incProgress(0.2, detail = "Complete!")
        showNotification("✅ Excel file loaded successfully!", type = "message", duration = 3)
      }, error = function(e) {
        showNotification(paste("❌ Error:", e$message), type = "error", duration = 10)
      })
    })
  })

  # ==========================================
  # DATA STATUS
  # ==========================================

  output$data_status <- renderText({
    if (is.null(patient_data())) {
      "⏳ No data loaded yet\n\nPlease load sample data or upload an Excel file."
    } else {
      data <- patient_data()
      paste0(
        "✅ DATA LOADED!\n\n",
        "Total Records: ", nrow(data), "\n",
        "Hospitals: ", length(unique(data$`Program Hospital`)), "\n",
        "Age Range: ", round(min(data$AGE_YEARS, na.rm=TRUE), 1), " - ",
        round(max(data$AGE_YEARS, na.rm=TRUE), 1), " years"
      )
    }
  })

  # ==========================================
  # SUMMARY CARDS
  # ==========================================

  output$card_screened <- renderValueBox({
    data <- filtered_data()
    req(data)
    valueBox(value = nrow(data), subtitle = "Total Screened Patients",
             icon = icon("users"), color = "purple")
  })

  output$card_operated <- renderValueBox({
    data <- filtered_data()
    req(data)
    operated <- sum(data$OPERATED == "Yes", na.rm = TRUE)
    valueBox(value = operated, subtitle = "Operated Patients",
             icon = icon("check-circle"), color = "green")
  })

  output$card_waiting <- renderValueBox({
    data <- filtered_data()
    req(data)
    waiting <- sum(data$`CLEARED FOR SURGERY` == "Yes" & data$OPERATED == "No", na.rm = TRUE)
    valueBox(value = waiting, subtitle = "Waiting for Surgery",
             icon = icon("clock"), color = "blue")
  })

  output$card_postponed <- renderValueBox({
    data <- filtered_data()
    req(data)
    postponed <- sum(data$`CLEARED FOR SURGERY` == "Postponed", na.rm = TRUE)
    valueBox(value = postponed, subtitle = "Postponed",
             icon = icon("pause-circle"), color = "red")
  })

  # ==========================================
  # TRAVEL DURATION CARDS (NEW!)
  # ==========================================

  output$travel_mean <- renderInfoBox({
    data <- filtered_data()
    req(data)
    if ("TRAVEL DURATION HOURS" %in% colnames(data)) {
      mean_hours <- round(mean(data$`TRAVEL DURATION HOURS`, na.rm = TRUE), 1)
      infoBox("Mean Travel Time", paste(mean_hours, "hours"),
              icon = icon("route"), color = "blue", fill = TRUE)
    } else {
      infoBox("Mean Travel Time", "N/A", icon = icon("route"), color = "blue")
    }
  })

  output$travel_median <- renderInfoBox({
    data <- filtered_data()
    req(data)
    if ("TRAVEL DURATION HOURS" %in% colnames(data)) {
      median_hours <- round(median(data$`TRAVEL DURATION HOURS`, na.rm = TRUE), 1)
      infoBox("Median Travel Time", paste(median_hours, "hours"),
              icon = icon("clock"), color = "purple", fill = TRUE)
    } else {
      infoBox("Median Travel Time", "N/A", icon = icon("clock"), color = "purple")
    }
  })

  output$travel_max <- renderInfoBox({
    data <- filtered_data()
    req(data)
    if ("TRAVEL DURATION HOURS" %in% colnames(data)) {
      max_hours <- round(max(data$`TRAVEL DURATION HOURS`, na.rm = TRUE), 1)
      infoBox("Max Travel Time", paste(max_hours, "hours"),
              icon = icon("arrow-up"), color = "red", fill = TRUE)
    } else {
      infoBox("Max Travel Time", "N/A", icon = icon("arrow-up"), color = "red")
    }
  })

  output$travel_min <- renderInfoBox({
    data <- filtered_data()
    req(data)
    if ("TRAVEL DURATION HOURS" %in% colnames(data)) {
      min_hours <- round(min(data$`TRAVEL DURATION HOURS`, na.rm = TRUE), 1)
      infoBox("Min Travel Time", paste(min_hours, "hours"),
              icon = icon("arrow-down"), color = "green", fill = TRUE)
    } else {
      infoBox("Min Travel Time", "N/A", icon = icon("arrow-down"), color = "green")
    }
  })

  # ==========================================
  # SUMMARY TAB CHARTS (from Step 2)
  # ==========================================

  output$summary_gender_chart <- renderPlotly({
    data <- filtered_data()
    req(data)
    gender_summary <- data %>%
      group_by(GENDER) %>%
      summarise(count = n())

    plot_ly(gender_summary, labels = ~GENDER, values = ~count, type = 'pie', hole = 0.4,
            marker = list(colors = c('#E67E22', '#4A90E2')),
            textposition = 'inside', textinfo = 'label+percent') %>%
      layout(showlegend = TRUE, margin = list(l = 20, r = 20, t = 20, b = 40))
  })

  output$summary_surgery_chart <- renderPlotly({
    data <- filtered_data()
    req(data)
    surgery_summary <- data %>%
      group_by(`CLEARED FOR SURGERY`) %>%
      summarise(count = n())

    plot_ly(surgery_summary, labels = ~`CLEARED FOR SURGERY`, values = ~count,
            type = 'pie', hole = 0.4,
            marker = list(colors = c('#4A90E2', '#9B4C6F', '#95A5A6')),
            textposition = 'inside', textinfo = 'label+percent') %>%
      layout(showlegend = TRUE, margin = list(l = 20, r = 20, t = 20, b = 40))
  })

  output$summary_conditions_chart <- renderPlotly({
    data <- filtered_data()
    req(data)
    conditions_summary <- data %>%
      group_by(`CONDITIONS(MEDICAL)`) %>%
      summarise(count = n()) %>%
      arrange(desc(count))

    plot_ly(conditions_summary, x = ~`CONDITIONS(MEDICAL)`, y = ~count, type = 'bar',
            marker = list(color = '#9B4C6F')) %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "Number of Patients"))
  })

  # ==========================================
  # DASHBOARD TAB CHARTS (from Step 2)
  # ==========================================

  output$dash_gender_pie <- renderPlotly({
    data <- filtered_data()
    req(data)
    gender_data <- data %>% group_by(GENDER) %>% summarise(count = n())

    plot_ly(gender_data, labels = ~GENDER, values = ~count, type = 'pie',
            marker = list(colors = c('#9B4C6F', '#4A90E2')),
            textposition = 'inside', textinfo = 'label+percent') %>%
      layout(showlegend = TRUE, margin = list(l = 20, r = 100, t = 20, b = 20))
  })

  output$dash_surgery_gender <- renderPlotly({
    data <- filtered_data()
    req(data)
    surgery_gender <- data %>%
      group_by(GENDER, `CLEARED FOR SURGERY`) %>%
      summarise(count = n(), .groups = 'drop')

    plot_ly(surgery_gender, x = ~`CLEARED FOR SURGERY`, y = ~count, color = ~GENDER,
            colors = c('#9B4C6F', '#4A90E2'), type = 'bar') %>%
      layout(barmode = 'stack', xaxis = list(title = ""),
             yaxis = list(title = "Number of Patients"))
  })

  output$dash_conditions_bar <- renderPlotly({
    data <- filtered_data()
    req(data)
    conditions_data <- data %>%
      group_by(`CONDITIONS(MEDICAL)`) %>%
      summarise(count = n()) %>%
      arrange(desc(count))

    plot_ly(conditions_data, x = ~count, y = ~reorder(`CONDITIONS(MEDICAL)`, count),
            type = 'bar', orientation = 'h', marker = list(color = '#4A90E2')) %>%
      layout(xaxis = list(title = "Number of Patients"), yaxis = list(title = ""))
  })

  output$dash_conditions_surgery <- renderPlotly({
    data <- filtered_data()
    req(data)
    cond_surgery <- data %>%
      group_by(`CONDITIONS(MEDICAL)`, `CLEARED FOR SURGERY`) %>%
      summarise(count = n(), .groups = 'drop')

    plot_ly(cond_surgery, x = ~`CONDITIONS(MEDICAL)`, y = ~count,
            color = ~`CLEARED FOR SURGERY`,
            colors = c('#4A90E2', '#9B4C6F', '#95A5A6'), type = 'bar') %>%
      layout(barmode = 'stack', xaxis = list(title = ""),
             yaxis = list(title = "Number of Patients"))
  })

  output$dash_hospital_bar <- renderPlotly({
    data <- filtered_data()
    req(data)
    hospital_data <- data %>%
      group_by(`Program Hospital`) %>%
      summarise(count = n())

    plot_ly(hospital_data, x = ~`Program Hospital`, y = ~count, type = 'bar',
            marker = list(color = '#E67E22')) %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "Number of Patients"))
  })

  output$dash_province_bar <- renderPlotly({
    data <- filtered_data()
    req(data)
    province_data <- data %>%
      group_by(PROVINCE) %>%
      summarise(count = n())

    plot_ly(province_data, x = ~PROVINCE, y = ~count, type = 'bar',
            marker = list(color = '#27AE60')) %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "Number of Patients"))
  })

  # ==========================================
  # AGE ANALYSIS CHARTS (NEW!)
  # ==========================================

  # Age Distribution - All Screened (Detailed)
  output$age_screened_detailed <- renderPlotly({
    data <- filtered_data()
    req(data)

    # Define custom order for age groups
    age_order <- c("0-2 months", "3-11 months", "1 year", "2-4 years",
                   "5-11 years", "12-18 years", "19-26 years", ">26 years")

    age_data <- data %>%
      group_by(AGE_GROUP_DETAILED) %>%
      summarise(count = n()) %>%
      mutate(AGE_GROUP_DETAILED = factor(AGE_GROUP_DETAILED, levels = age_order)) %>%
      arrange(AGE_GROUP_DETAILED)

    plot_ly(age_data, x = ~AGE_GROUP_DETAILED, y = ~count, type = 'bar',
            marker = list(color = '#9B4C6F',
                          line = list(color = '#FFFFFF', width = 1)),
            text = ~count, textposition = 'outside',
            hovertemplate = paste('<b>%{x}</b><br>Patients: %{y}<extra></extra>')) %>%
      layout(xaxis = list(title = "Age Group"),
             yaxis = list(title = "Number of Patients"),
             margin = list(l = 60, r = 20, t = 20, b = 100))
  })

  # Age Distribution - All Screened (5-Year)
  output$age_screened_5year <- renderPlotly({
    data <- filtered_data()
    req(data)

    age_order_5y <- c("0-4 years", "5-9 years", "10-14 years", "15-19 years",
                      "20-24 years", "25-29 years", "30-34 years",
                      "35-39 years", "40+ years")

    age_data <- data %>%
      group_by(AGE_GROUP_5YEAR) %>%
      summarise(count = n()) %>%
      mutate(AGE_GROUP_5YEAR = factor(AGE_GROUP_5YEAR, levels = age_order_5y)) %>%
      arrange(AGE_GROUP_5YEAR)

    plot_ly(age_data, x = ~AGE_GROUP_5YEAR, y = ~count, type = 'bar',
            marker = list(color = '#4A90E2',
                          line = list(color = '#FFFFFF', width = 1)),
            text = ~count, textposition = 'outside',
            hovertemplate = paste('<b>%{x}</b><br>Patients: %{y}<extra></extra>')) %>%
      layout(xaxis = list(title = "Age Group (5-Year Intervals)"),
             yaxis = list(title = "Number of Patients"),
             margin = list(l = 60, r = 20, t = 20, b = 100))
  })

  # Age Distribution - Operated Only (Detailed)
  output$age_operated_detailed <- renderPlotly({
    data <- filtered_data()
    req(data)

    operated_data <- data %>% filter(OPERATED == "Yes")

    age_order <- c("0-2 months", "3-11 months", "1 year", "2-4 years",
                   "5-11 years", "12-18 years", "19-26 years", ">26 years")

    age_data <- operated_data %>%
      group_by(AGE_GROUP_DETAILED) %>%
      summarise(count = n()) %>%
      mutate(AGE_GROUP_DETAILED = factor(AGE_GROUP_DETAILED, levels = age_order)) %>%
      arrange(AGE_GROUP_DETAILED)

    plot_ly(age_data, x = ~AGE_GROUP_DETAILED, y = ~count, type = 'bar',
            marker = list(color = '#27AE60',
                          line = list(color = '#FFFFFF', width = 1)),
            text = ~count, textposition = 'outside',
            hovertemplate = paste('<b>%{x}</b><br>Operated: %{y}<extra></extra>')) %>%
      layout(xaxis = list(title = "Age Group"),
             yaxis = list(title = "Number of Operated Patients"),
             margin = list(l = 60, r = 20, t = 20, b = 100))
  })

  # Age Distribution - Operated Only (5-Year)
  output$age_operated_5year <- renderPlotly({
    data <- filtered_data()
    req(data)

    operated_data <- data %>% filter(OPERATED == "Yes")

    age_order_5y <- c("0-4 years", "5-9 years", "10-14 years", "15-19 years",
                      "20-24 years", "25-29 years", "30-34 years",
                      "35-39 years", "40+ years")

    age_data <- operated_data %>%
      group_by(AGE_GROUP_5YEAR) %>%
      summarise(count = n()) %>%
      mutate(AGE_GROUP_5YEAR = factor(AGE_GROUP_5YEAR, levels = age_order_5y)) %>%
      arrange(AGE_GROUP_5YEAR)

    plot_ly(age_data, x = ~AGE_GROUP_5YEAR, y = ~count, type = 'bar',
            marker = list(color = '#E67E22',
                          line = list(color = '#FFFFFF', width = 1)),
            text = ~count, textposition = 'outside',
            hovertemplate = paste('<b>%{x}</b><br>Operated: %{y}<extra></extra>')) %>%
      layout(xaxis = list(title = "Age Group (5-Year Intervals)"),
             yaxis = list(title = "Number of Operated Patients"),
             margin = list(l = 60, r = 20, t = 20, b = 100))
  })

  # Comparison Chart - Screened vs Operated
  output$age_comparison_chart <- renderPlotly({
    data <- filtered_data()
    req(data)

    age_order <- c("0-2 months", "3-11 months", "1 year", "2-4 years",
                   "5-11 years", "12-18 years", "19-26 years", ">26 years")

    # All screened
    all_screened <- data %>%
      group_by(AGE_GROUP_DETAILED) %>%
      summarise(Screened = n())

    # Operated only
    operated <- data %>%
      filter(OPERATED == "Yes") %>%
      group_by(AGE_GROUP_DETAILED) %>%
      summarise(Operated = n())

    # Merge
    comparison <- full_join(all_screened, operated, by = "AGE_GROUP_DETAILED") %>%
      replace(is.na(.), 0) %>%
      mutate(AGE_GROUP_DETAILED = factor(AGE_GROUP_DETAILED, levels = age_order)) %>%
      arrange(AGE_GROUP_DETAILED)

    plot_ly(comparison) %>%
      add_trace(x = ~AGE_GROUP_DETAILED, y = ~Screened, type = 'bar',
                name = 'All Screened', marker = list(color = '#9B4C6F')) %>%
      add_trace(x = ~AGE_GROUP_DETAILED, y = ~Operated, type = 'bar',
                name = 'Operated', marker = list(color = '#27AE60')) %>%
      layout(barmode = 'group',
             xaxis = list(title = "Age Group"),
             yaxis = list(title = "Number of Patients"),
             legend = list(x = 0.7, y = 1),
             margin = list(l = 60, r = 20, t = 20, b = 100))
  })

  # ==========================================
  # DATA TABLE (NEW!)
  # ==========================================

  output$data_table <- renderDT({
    data <- filtered_data()
    req(data)

    # Select and rename columns for display
    display_data <- data %>%
      select(
        `REDCAP NUMBER`,
        `Program Hospital`,
        GENDER,
        `AGE (Years)` = AGE_YEARS,
        `Age Group` = AGE_GROUP_DETAILED,
        `CONDITIONS(MEDICAL)`,
        PROCEDURE,
        `CLEARED FOR SURGERY`,
        OPERATED,
        PROVINCE,
        DISTRICT,
        `Travel Hours` = `TRAVEL DURATION HOURS`
      ) %>%
      mutate(`AGE (Years)` = round(`AGE (Years)`, 1))

    datatable(
      display_data,
      options = list(
        pageLength = 25,
        scrollX = TRUE,
        dom = 'Bfrtip',
        buttons = c('copy', 'csv', 'excel'),
        searchHighlight = TRUE,
        columnDefs = list(
          list(className = 'dt-center', targets = c(1, 2, 7, 8))
        )
      ),
      filter = 'top',
      rownames = FALSE,
      class = 'cell-border stripe hover',
      extensions = 'Buttons'
    )
  })

  # Make data table rendering more robust and ensure it's a plain data.frame for DT
  output$data_table <- DT::renderDT({
    data <- filtered_data()
    req(data)

    display_data <- data %>%
      dplyr::select(
        `REDCAP NUMBER`,
        `Program Hospital`,
        GENDER,
        `AGE (Years)` = AGE_YEARS,
        `Age Group` = AGE_GROUP_DETAILED,
        `CONDITIONS(MEDICAL)`,
        PROCEDURE,
        `CLEARED FOR SURGERY`,
        OPERATED,
        PROVINCE,
        DISTRICT,
        `Travel Hours` = `TRAVEL DURATION HOURS`
      ) %>%
      dplyr::mutate(`AGE (Years)` = round(`AGE (Years)`, 1)) %>%
      as.data.frame()

    DT::datatable(
      display_data,
      options = list(
        pageLength = 25,
        scrollX = TRUE,
        dom = 'Bfrtip',
        buttons = c('copy', 'csv', 'excel'),
        searchHighlight = TRUE
      ),
      filter = 'top',
      rownames = FALSE,
      class = 'cell-border stripe hover',
      extensions = 'Buttons',
      escape = TRUE
    )
  }, server = TRUE)

  # Download Handler
  output$download_data <- downloadHandler(
    filename = function() {
      paste("health_data_", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(filtered_data(), file, row.names = FALSE)
    }
  )

  # Simple upload notes for help box
  output$upload_notes <- renderText({
    paste0("Instructions:\n", 
           "- Click 'Load Sample Data' to populate demo records.\n",
           "- Or upload an Excel file in the 'Data Source' tab.\n",
           "- Use filters in the sidebar to narrow data.\n",
           "- If DT doesn't show data, ensure the file has columns: Program Hospital, DATE OF BIRTH, CLEARED FOR SURGERY, etc.")
  })

  # AI-style insights for each tab
  output$insights_summary <- renderText({
    generate_insights(filtered_data(), "summary")
  })

  output$insights_dashboard <- renderText({
    generate_insights(filtered_data(), "general")
  })

  output$insights_age <- renderText({
    generate_insights(filtered_data(), "age")
  })

  output$insights_map <- renderText({
    generate_insights(filtered_data(), "map")
  })

  output$insights_data <- renderText({
    generate_insights(filtered_data(), "general")
  })

  # ==========================================
  # RESET FILTERS
  # ==========================================

  observeEvent(input$reset_filters, {
    updateSelectInput(session, "filter_hospital", selected = "all")
    updateSelectInput(session, "filter_gender", selected = "all")
    updateSelectInput(session, "filter_condition", selected = "all")
    updateSelectInput(session, "filter_surgery", selected = "all")
    showNotification("Filters reset!", type = "message", duration = 2)
  })

  # ==========================================
  # RWANDA MAP (NEW!)
  # ==========================================

  # Province coordinates for map markers
  province_coords <- data.frame(
    PROVINCE = c("Kigali", "Northern", "Southern", "Eastern", "Western"),
    lat = c(-1.9536, -1.5000, -2.5969, -1.9500, -2.3500),
    lng = c(30.0606, 29.9167, 29.7500, 30.5000, 29.2500)
  )

  # Reactive data for map
  map_data <- reactive({
    data <- filtered_data()
    req(data)

    if (input$map_level == "province") {
      # Province level aggregation
      map_summary <- data %>%
        group_by(PROVINCE) %>%
        summarise(
          total = n(),
          operated = sum(OPERATED == "Yes", na.rm = TRUE),
          waiting = sum(`CLEARED FOR SURGERY` == "Yes" & OPERATED == "No", na.rm = TRUE),
          postponed = sum(`CLEARED FOR SURGERY` == "Postponed", na.rm = TRUE),
          clearance_rate = round(sum(`CLEARED FOR SURGERY` == "Yes", na.rm = TRUE) / n() * 100, 1),
          .groups = 'drop'
        ) %>%
        left_join(province_coords, by = "PROVINCE")

    } else {
      # District level aggregation
      map_summary <- data %>%
        group_by(PROVINCE, DISTRICT) %>%
        summarise(
          total = n(),
          operated = sum(OPERATED == "Yes", na.rm = TRUE),
          waiting = sum(`CLEARED FOR SURGERY` == "Yes" & OPERATED == "No", na.rm = TRUE),
          postponed = sum(`CLEARED FOR SURGERY` == "Postponed", na.rm = TRUE),
          clearance_rate = round(sum(`CLEARED FOR SURGERY` == "Yes", na.rm = TRUE) / n() * 100, 1),
          .groups = 'drop'
        ) %>%
        left_join(province_coords, by = "PROVINCE") %>%
        # Add small random offset for districts within same province
        mutate(
          lat = lat + runif(n(), -0.15, 0.15),
          lng = lng + runif(n(), -0.15, 0.15)
        )
    }

    return(map_summary)
  })

  # Render Rwanda Map
  output$rwanda_map <- renderLeaflet({
    # Base map of Rwanda
    leaflet() %>%
      addTiles(urlTemplate = "https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png",
               attribution = '&copy; OpenStreetMap contributors') %>%
      setView(lng = 29.8739, lat = -1.9403, zoom = 8)  # Center on Rwanda
  })

  # Update map with data
  observe({
    req(map_data())
    data <- map_data()
    # If no rows, skip updating map
    if (nrow(data) == 0) return()

    metric <- input$map_metric

    # ensure metric exists
    if (!(metric %in% names(data))) metric <- "total"

    # Get values for selected metric safely
    values <- data[[metric]]
    if (is.null(values) || length(values) == 0 || all(is.na(values))) {
      values <- rep(0, nrow(data))
    }

    # Create color palette with safe domain
    if (metric == "clearance_rate") {
      pal <- colorNumeric(
        palette = c("#E74C3C", "#F39C12", "#F1C40F", "#2ECC71", "#27AE60"),
        domain = c(0, 100)
      )
      metric_label <- "Clearance Rate"
      metric_suffix <- "%"
    } else {
      max_val <- suppressWarnings(max(values, na.rm = TRUE))
      if (!is.finite(max_val) || max_val <= 0) max_val <- 1
      pal <- colorNumeric(
        palette = c("#FEF5E7", "#F8C471", "#E67E22", "#CA6F1E", "#9B4C6F"),
        domain = c(0, max_val)
      )
      metric_label <- switch(metric,
                             "total" = "Total Patients",
                             "operated" = "Operated",
                             "waiting" = "Waiting",
                             "postponed" = "Postponed",
                             "Metric")
      metric_suffix <- ""
    }

    # Create labels (guard against missing columns)
    safe_col <- function(df, col) if (col %in% names(df)) df[[col]] else rep(NA, nrow(df))

    if (input$map_level == "province") {
      labels <- sprintf(
        "<strong>%s Province</strong><br/>\n        Total Patients: %s<br/>\n        Operated: %s<br/>\n        Waiting: %s<br/>\n        Postponed: %s<br/>\n        Clearance Rate: %s%%",
        safe_col(data, "PROVINCE"), safe_col(data, "total"), safe_col(data, "operated"),
        safe_col(data, "waiting"), safe_col(data, "postponed"), safe_col(data, "clearance_rate")
      ) %>% lapply(htmltools::HTML)
    } else {
      labels <- sprintf(
        "<strong>%s District</strong><br/>\n        <em>(%s Province)</em><br/>\n        Total Patients: %s<br/>\n        Operated: %s<br/>\n        Waiting: %s<br/>\n        Postponed: %s<br/>\n        Clearance Rate: %s%%",
        safe_col(data, "DISTRICT"), safe_col(data, "PROVINCE"), safe_col(data, "total"),
        safe_col(data, "operated"), safe_col(data, "waiting"), safe_col(data, "postponed"), safe_col(data, "clearance_rate")
      ) %>% lapply(htmltools::HTML)
    }

    # Determine circle radius based on metric (avoid zero/NA)
    radius_values <- sqrt(pmax(values, 1)) * 8

    # Update map safely
    tryCatch({
      leafletProxy("rwanda_map", data = data) %>%
        clearShapes() %>%
        clearControls() %>%
        addCircleMarkers(
          lng = ~lng,
          lat = ~lat,
          radius = radius_values,
          color = "#FFFFFF",
          fillColor = ~pal(values),
          weight = 2,
          opacity = 1,
          fillOpacity = 0.7,
          label = labels,
          labelOptions = labelOptions(
            style = list("font-weight" = "normal", padding = "3px 8px"),
            textsize = "13px",
            direction = "auto"
          )
        ) %>%
        addLegend(
          position = "bottomright",
          pal = pal,
          values = values,
          title = metric_label,
          opacity = 0.7,
          labFormat = labelFormat(suffix = metric_suffix)
        )
    }, error = function(e) {
      # If map update fails, log a notification but avoid breaking app
      showNotification(paste("Map update error:", e$message), type = "warning", duration = 5)
    })
  })

  # Refresh map button
  observeEvent(input$refresh_map, {
    showNotification("Map refreshed!", type = "message", duration = 2)
  })

  # Top Regions Table
  output$top_regions_table <- renderTable({
    data <- map_data()
    req(data)

    if (input$map_level == "province") {
      top_regions <- data %>%
        arrange(desc(total)) %>%
        select(Province = PROVINCE, Patients = total) %>%
        head(5)
    } else {
      top_regions <- data %>%
        arrange(desc(total)) %>%
        select(District = DISTRICT, Patients = total) %>%
        head(10)
    }

    return(top_regions)
  }, striped = TRUE, hover = TRUE, bordered = TRUE)

  # Map Summary Text
  output$map_summary <- renderText({
    data <- map_data()
    req(data)

    total_locations <- nrow(data)
    total_patients <- sum(data$total, na.rm = TRUE)
    avg_per_location <- round(total_patients / total_locations, 1)

    max_location <- data %>%
      filter(total == max(total, na.rm = TRUE)) %>%
      head(1)

    if (input$map_level == "province") {
      location_name <- max_location$PROVINCE
    } else {
      location_name <- paste0(max_location$DISTRICT, " (", max_location$PROVINCE, ")")
    }

    paste0(
      "Total Locations: ", total_locations, "\n",
      "Total Patients: ", total_patients, "\n",
      "Avg per Location: ", avg_per_location, "\n\n",
      "Highest Count:\n",
      location_name, "\n",
      "(", max_location$total, " patients)"
    )
  })

  # Province Chart
  output$map_province_chart <- renderPlotly({
    data <- filtered_data()
    req(data)

    province_data <- data %>%
      group_by(PROVINCE) %>%
      summarise(
        Total = n(),
        Operated = sum(OPERATED == "Yes", na.rm = TRUE),
        Waiting = sum(`CLEARED FOR SURGERY` == "Yes" & OPERATED == "No", na.rm = TRUE)
      ) %>%
      arrange(desc(Total))

    plot_ly(province_data) %>%
      add_trace(x = ~PROVINCE, y = ~Total, type = 'bar',
                name = 'Total', marker = list(color = '#9B4C6F')) %>%
      add_trace(x = ~PROVINCE, y = ~Operated, type = 'bar',
                name = 'Operated', marker = list(color = '#27AE60')) %>%
      add_trace(x = ~PROVINCE, y = ~Waiting, type = 'bar',
                name = 'Waiting', marker = list(color = '#4A90E2')) %>%
      layout(barmode = 'group',
             xaxis = list(title = ""),
             yaxis = list(title = "Number of Patients"),
             legend = list(x = 0.7, y = 1),
             margin = list(l = 60, r = 20, t = 20, b = 80))
  })

  # Top Districts Chart
  output$map_district_chart <- renderPlotly({
    data <- filtered_data()
    req(data)

    district_data <- data %>%
      group_by(DISTRICT) %>%
      summarise(count = n()) %>%
      arrange(desc(count)) %>%
      head(10)

    plot_ly(district_data,
            x = ~count,
            y = ~reorder(DISTRICT, count),
            type = 'bar',
            orientation = 'h',
            marker = list(color = '#E67E22',
                          line = list(color = '#FFFFFF', width = 1)),
            hovertemplate = paste('<b>%{y}</b><br>',
                                  'Patients: %{x}<extra></extra>')) %>%
      layout(xaxis = list(title = "Number of Patients"),
             yaxis = list(title = ""),
             margin = list(l = 120, r = 20, t = 20, b = 60))
  })

}

# ==========================================
# RUN APPLICATION
# ==========================================

shinyApp(ui = ui, server = server)

# ==========================================
# ✅ STEP 4 COMPLETE! - RWANDA INTERACTIVE MAP
# ==========================================
#
# NEW FEATURES ADDED:
#
# 1. INTERACTIVE RWANDA MAP:
#    - OpenStreetMap base layer showing Rwanda
#    - Circle markers sized by patient count
#    - Color-coded by selected metric
#    - Hover labels with detailed statistics
#
# 2. MAP CONTROLS:
#    - Select Metric: Total/Operated/Waiting/Postponed/Clearance Rate
#    - Geographic Level: Province or District view
#    - Refresh button to update map
#
# 3. COLOR SCHEMES:
#    - Patient counts: Light yellow → Orange → Dark maroon
#    - Clearance rate: Red (low) → Green (high)
#    - Circle size reflects patient volume
#
# 4. MAP STATISTICS PANEL:
#    - Top regions table (top 5 provinces or top 10 districts)
#    - Distribution summary with totals and averages
#    - Highest count location highlighted
#
# 5. SUPPORTING CHARTS:
#    - Province comparison: Total, Operated, Waiting (grouped bars)
#    - Top 10 districts: Horizontal bar chart
#
# HOW THE MAP WORKS:
#
# - Lines 979-1022: map_data() reactive
#   → Aggregates data by Province or District
#   → Calculates metrics: total, operated, waiting, postponed, clearance_rate
#   → Joins with province coordinates
#
# - Lines 1024-1034: Base map initialization
#   → Creates leaflet map centered on Rwanda
#   → Uses OpenStreetMap tiles
#
# - Lines 1036-1111: Dynamic map updates
#   → observe() watches for data/metric changes
#   → Creates color palette based on metric
#   → Adds circle markers with hover labels
#   → Updates legend
#
# - Province coordinates (Lines 975-979):
#   → Approximate center points for each province
#   → District markers get small random offset from province center
#
# CUSTOMIZATION GUIDE:
#
# Change map colors (Lines 1049-1062):
#   palette = c("#Color1", "#Color2", "#Color3", ...)
#
# Adjust circle sizes (Line 1088):
#   radius_values <- sqrt(values) * 8  # Change multiplier
#
# Modify zoom level (Line 1033):
#   setView(lng = 29.8739, lat = -1.9403, zoom = 8)  # Increase/decrease zoom
#
# NEXT STEPS (OPTIONAL):
# - Add time-series analysis
# - Export reports (PDF/PowerPoint)
# - Add user authentication
# - Email notifications for new data
#
# ==========================================

#library(rsconnect)
#rsconnect::deployApp("D:/USER/Programming projects/Visibles/From Scratch/Editable_final.R")
#renv::snapshot()
#rsconnect::deployApp()

#renv::restore()
#rsconnect::deployApp()
#rsconnect::deployApp(
 # appPrimaryDoc = "app.r",
  #appMode = "shiny",
  #appName = "health_operations"
#)

#renv::dependencies()


#tools::package_dependencies("units", reverse = TRUE)
#remove.packages(c("sf", "units"))
#renv::snapshot()
#rsconnect::deployApp(appName = "from_scratch")
#renv::status()
#remove.packages(c("class","classInt","DBI","proxy","units","s2","wk","e1071","KernSmooth"))
#renv::snapshot()
#install.packages("sf")
#library(leaflet)

#leaflet(data) |>
  # addMarkers(~lon, ~lat)
#renv::clean()
#renv::snapshot()

#grep("units", readLines("renv.lock"), value = TRUE)

#rsconnect::deployApp(
 # appName = "health_operations",
  #forceUpdate = TRUE,
  #appPrimaryDoc = "app.R"
#)

#install.packages("terra")

#install.packages("raster")

