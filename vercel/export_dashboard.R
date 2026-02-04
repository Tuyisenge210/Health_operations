# Minimal static exporter: builds a standalone HTML page with sample widgets
# Place this file in `vercel/` and run with R to produce `vercel/index.html`.

library(htmltools)
library(htmlwidgets)
library(plotly)
library(leaflet)
library(dplyr)

# Small sample data generator (copied subset from app.R)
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
    ProgramHospital = sample(hospitals, n, replace = TRUE),
    REDCAP = paste0("RDC", sprintf("%05d", 1:n)),
    FIRSTNAME = paste0("Patient_", 1:n),
    LASTNAME = paste0("LastName_", 1:n),
    GENDER = sample(c("F", "M"), n, replace = TRUE, prob = c(0.42, 0.58)),
    CLEARED = sample(c("Yes", "No", "Postponed"), n, replace = TRUE,
                    prob = c(0.60, 0.25, 0.15)),
    DATE_OF_BIRTH = sample(seq(as.Date("1960-01-01"), as.Date("2024-12-31"), by = "day"), n, replace = TRUE),
    PROVINCE = sample(provinces, n, replace = TRUE),
    CONDITIONS = sample(conditions, n, replace = TRUE,
                        prob = c(0.35, 0.25, 0.20, 0.10, 0.10)),
    PROCEDURE = sample(procedures, n, replace = TRUE),
    TRAVEL_HOURS = round(runif(n, 0.5, 12), 1),
    stringsAsFactors = FALSE
  )

  data$OPERATED <- ifelse(data$CLEARED == "Yes", "Yes", "No")
  data$DISTRICT <- sapply(data$PROVINCE, function(p) sample(districts_map[[p]], 1))
  return(data)
}

# Generate sample data
data <- generate_sample_data(150)

# Gender pie
gender_summary <- data %>% group_by(GENDER) %>% summarise(count = n())
p_gender <- plot_ly(gender_summary, labels=~GENDER, values=~count, type='pie', hole=0.4)

# Conditions bar
cond_summary <- data %>% group_by(CONDITIONS) %>% summarise(count = n())
p_cond <- plot_ly(cond_summary, x=~CONDITIONS, y=~count, type='bar')

# Map aggregation by province with basic coords
province_coords <- data.frame(
  PROVINCE = c("Kigali", "Northern", "Southern", "Eastern", "Western"),
  lat = c(-1.9536, -1.5000, -2.5969, -1.9500, -2.3500),
  lng = c(30.0606, 29.9167, 29.7500, 30.5000, 29.2500),
  stringsAsFactors = FALSE
)
map_agg <- data %>% group_by(PROVINCE) %>% summarise(total = n()) %>% left_join(province_coords, by = "PROVINCE")

m <- leaflet(map_agg) %>% addTiles() %>% setView(lng=29.8739, lat=-1.9403, zoom=7)
for(i in seq_len(nrow(map_agg))){
  r <- map_agg[i,]
  m <- addCircleMarkers(m, lng = r$lng, lat = r$lat, radius = sqrt(r$total)*4,
                        label = paste0(r$PROVINCE, ': ', r$total, ' patients'))
}

# Build simple HTML page with the widgets
page <- tagList(
  tags$head(tags$title("Rwanda Health Dashboard - Static Export")),
  tags$body(
    tags$h1("Rwanda Health Dashboard (Static Export)"),
    tags$div(style="display:flex; gap:20px; flex-wrap:wrap;",
             tags$div(style="flex:1; min-width:320px;", p_gender),
             tags$div(style="flex:1; min-width:320px;", p_cond)
    ),
    tags$hr(),
    tags$div(style="margin-top:20px;", m)
  )
)

# Ensure output directory exists
dir.create("vercel", showWarnings = FALSE)

# Save as standalone self-contained HTML
html_file <- file.path("vercel", "index.html")
htmltools::save_html(page, file = html_file)
cat("Static export written to:", normalizePath(html_file), "\n")
