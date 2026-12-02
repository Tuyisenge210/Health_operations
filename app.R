# ==========================================
# OPERATION SMILE RWANDA - HEALTH OPERATIONS DASHBOARD
# R Shiny Dashboard with Geopoint Analysis, Distance & Travel Time Metrics
# ==========================================

library(shiny)
library(shinydashboard)
library(readxl)
library(dplyr)
library(ggplot2)
library(plotly)
library(DT)
library(lubridate)
library(scales)
library(htmltools)

# ==========================================
# LOAD RWANDA GEOGRAPHIC SHAPEFILES (PURE CSV POLYGONS)
# ==========================================

load_geo_reference <- function() {
  districts_poly <- if (file.exists("data/rwanda_districts_poly.csv")) {
    read.csv("data/rwanda_districts_poly.csv", stringsAsFactors = FALSE)
  } else {
    NULL
  }

  provinces_poly <- if (file.exists("data/rwanda_provinces_poly.csv")) {
    read.csv("data/rwanda_provinces_poly.csv", stringsAsFactors = FALSE)
  } else {
    NULL
  }

  district_centroids <- if (file.exists("data/rwanda_districts_centroids.csv")) {
    read.csv("data/rwanda_districts_centroids.csv", stringsAsFactors = FALSE)
  } else {
    data.frame(
      DISTRICT = c("Gasabo", "Kicukiro", "Nyarugenge", "Burera", "Gicumbi", "Musanze",
                   "Huye", "Muhanga", "Nyamagabe", "Nyanza", "Kayonza", "Kirehe",
                   "Ngoma", "Bugesera", "Karongi", "Nyamasheke", "Rubavu", "Rusizi", "Ngororero"),
      PROVINCE = c("Kigali", "Kigali", "Kigali", "Northern", "Northern", "Northern",
                   "Southern", "Southern", "Southern", "Southern", "Eastern", "Eastern",
                   "Eastern", "Eastern", "Western", "Western", "Western", "Western", "Western"),
      CENTROID_LAT = c(-1.891, -2.009, -1.992, -1.466, -1.622, -1.498,
                       -2.525, -1.955, -2.411, -2.336, -1.845, -2.234,
                       -2.183, -2.240, -2.141, -2.354, -1.665, -2.559, -1.878),
      CENTROID_LNG = c(30.142, 30.144, 30.029, 29.827, 30.114, 29.607,
                       29.709, 29.723, 29.470, 29.793, 30.642, 30.710,
                       30.457, 30.150, 29.394, 29.156, 29.330, 29.080, 29.569),
      MIN_LAT = -2.8, MAX_LAT = -1.1, MIN_LNG = 28.9, MAX_LNG = 30.8,
      stringsAsFactors = FALSE
    )
  }

  list(
    districts_poly = districts_poly,
    provinces_poly = provinces_poly,
    district_centroids = district_centroids
  )
}

geo_ref <- load_geo_reference()

# Official Operation Smile Rwanda Program Hospital Hub Coordinates
HOSPITAL_HUBS <- data.frame(
  HOSPITAL_KEY = c("BUSHENGE", "KIBUYE", "RWINKWAVU", "BUTARO", "KIREHE",
                   "CHUK", "CHUB", "RMH", "RUHENGERI", "KING FAISAL", "KIGALI"),
  HOSPITAL_LABEL = c("Bushenge Hospital", "Kibuye Hospital", "Rwinkwavu Hospital",
                     "Butaro Hospital", "Kirehe Hospital", "CHUK Kigali",
                     "CHUB Butare", "Rwanda Military Hosp.", "Ruhengeri Hospital",
                     "King Faisal Hosp.", "Kigali Hub"),
  HOSPITAL_LAT = c(-2.4445, -2.0603, -1.9667, -1.4092, -2.2667,
                   -1.9554, -2.6033, -1.9706, -1.4988, -1.9441, -1.9536),
  HOSPITAL_LNG = c(29.0175, 29.3478, 30.6167, 29.8397, 30.6500,
                   30.0603, 29.7400, 30.1044, 29.6340, 30.0897, 30.0606),
  stringsAsFactors = FALSE
)

# Unified High-Contrast Color Palettes (WCAG AA compliant)
OSR_COLORS <- list(
  navy     = "#1B365D",
  blue     = "#1D4ED8",
  sky      = "#0284C7",
  teal     = "#0F766E",
  emerald  = "#15803D",
  amber    = "#B45309",
  crimson  = "#B91C1C",
  purple   = "#5B21B6",
  slate    = "#475569",
  muted    = "#94A3B8"
)

GENDER_COLORS <- c("F" = "#B45309", "M" = "#1D4ED8", "Other" = "#475569", "Unknown" = "#94A3B8")
SURGERY_COLORS <- c("Yes" = "#15803D", "No" = "#B91C1C", "Postponed" = "#B45309", "Unknown" = "#94A3B8")
STATUS_OUTCOME_COLORS <- c(
  "Operated"    = "#15803D",
  "Waiting"     = "#0284C7",
  "Postponed"   = "#D97706",
  "Not Cleared" = "#DC2626"
)

# Standard R ggplot2 Theme for Publication-Quality Visibility
theme_osr <- function(base_size = 12.5) {
  theme_minimal(base_size = base_size) +
    theme(
      text = element_text(color = "#1E293B"),
      plot.title = element_text(size = base_size + 2.5, face = "bold", color = "#0F172A", margin = margin(b = 4)),
      plot.subtitle = element_text(size = base_size - 1, color = "#475569", margin = margin(b = 10)),
      plot.caption = element_text(size = base_size - 2.5, color = "#64748B", hjust = 1, margin = margin(t = 8)),
      axis.title = element_text(size = base_size - 0.5, face = "bold", color = "#334155"),
      axis.text = element_text(size = base_size - 1.5, color = "#475569"),
      panel.grid.major = element_line(color = "#E2E8F0", linewidth = 0.45),
      panel.grid.minor = element_blank(),
      panel.background = element_rect(fill = "#FFFFFF", color = NA),
      plot.background = element_rect(fill = "#FFFFFF", color = NA),
      legend.title = element_text(size = base_size - 1, face = "bold", color = "#1E293B"),
      legend.text = element_text(size = base_size - 1.5, color = "#334155"),
      legend.background = element_rect(fill = "#F8FAFC", color = "#E2E8F0", linewidth = 0.3),
      legend.key = element_rect(fill = "transparent", color = NA),
      plot.margin = margin(12, 14, 10, 12)
    )
}

# ==========================================
# HELPER FUNCTIONS (AGE, GEOMETRY & NORMALIZATION)
# ==========================================

# Haversine great-circle distance in kilometers
haversine_km <- function(lat1, lng1, lat2, lng2) {
  valid <- !is.na(lat1) & !is.na(lng1) & !is.na(lat2) & !is.na(lng2)
  out <- rep(NA_real_, length(lat1))
  if (any(valid)) {
    r <- 6371.0
    rad <- pi / 180
    dlat <- (lat2[valid] - lat1[valid]) * rad
    dlng <- (lng2[valid] - lng1[valid]) * rad
    a <- sin(dlat / 2)^2 + cos(lat1[valid] * rad) * cos(lat2[valid] * rad) * sin(dlng / 2)^2
    out[valid] <- 2 * r * asin(pmin(1, sqrt(a)))
  }
  out
}

# Parse dates reliably from Date, POSIXct, Excel serial numeric, or strings
parse_flexible_date <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x))
  if (is.numeric(x)) return(as.Date(x, origin = "1899-12-30"))

  x_chr <- trimws(as.character(x))
  x_chr[x_chr == "" | tolower(x_chr) %in% c("na", "null", "n/a")] <- NA_character_

  # Handle numeric strings from Excel
  is_num_str <- !is.na(x_chr) & grepl("^[0-9]+(\\.[0-9]+)?$", x_chr)
  out <- rep(as.Date(NA), length(x_chr))
  if (any(is_num_str)) {
    out[is_num_str] <- as.Date(as.numeric(x_chr[is_num_str]), origin = "1899-12-30")
  }
  rem <- !is.na(x_chr) & !is_num_str
  if (any(rem)) {
    parsed <- suppressWarnings(lubridate::parse_date_time(
      x_chr[rem],
      orders = c("dmy", "ymd", "mdy", "d-b-y", "Y-m-d H:M:S", "d/m/Y H:M")
    ))
    out[rem] <- as.Date(parsed)
  }
  out
}

calculate_age <- function(dob, reference_date = Sys.Date()) {
  dob_parsed <- parse_flexible_date(dob)
  as.numeric(difftime(reference_date, dob_parsed, units = "days")) / 365.25
}

calculate_age_months <- function(dob, reference_date = Sys.Date()) {
  dob_parsed <- parse_flexible_date(dob)
  as.numeric(difftime(reference_date, dob_parsed, units = "days")) / 30.44
}

categorize_age_detailed <- function(dob) {
  age_years <- calculate_age(dob)
  age_months <- calculate_age_months(dob)

  dplyr::case_when(
    is.na(age_years) ~ "Unknown",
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

categorize_age_5year <- function(dob) {
  age_years <- calculate_age(dob)

  dplyr::case_when(
    is.na(age_years) ~ "Unknown",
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

to_title_clean <- function(x) {
  x <- trimws(as.character(x))
  sapply(x, function(val) {
    if (is.na(val) || !nzchar(val)) return(NA_character_)
    words <- strsplit(tolower(val), "\\s+")[[1]]
    paste(paste0(toupper(substring(words, 1, 1)), substring(words, 2)), collapse = " ")
  }, USE.NAMES = FALSE)
}

normalize_province_name <- function(x) {
  val <- trimws(tolower(as.character(x)))
  dplyr::case_when(
    val %in% c("kigali", "umujyi wa kigali", "kigali city", "ville de kigali") ~ "Kigali",
    val %in% c("northern", "northern province", "amajyaruguru", "north") ~ "Northern",
    val %in% c("southern", "southern province", "amajyepfo", "south") ~ "Southern",
    val %in% c("eastern", "eastern province", "iburasirazuba", "east") ~ "Eastern",
    val %in% c("western", "western province", "iburengerazuba", "west") ~ "Western",
    TRUE ~ to_title_clean(x)
  )
}

# Derive patient outcome status cleanly
compute_patient_status <- function(cleared, operated) {
  dplyr::case_when(
    operated == "Yes" ~ "Operated",
    cleared == "Yes" & operated == "No" ~ "Waiting",
    cleared == "Postponed" ~ "Postponed",
    TRUE ~ "Not Cleared"
  )
}

# Attach hospital coordinates, geopoints (if missing), and travel distance/time
enrich_geospatial_metrics <- function(data) {
  centroids <- geo_ref$district_centroids

  # Ensure character types for matching
  data$`Program Hospital` <- toupper(trimws(as.character(data$`Program Hospital`)))
  data$PROVINCE <- normalize_province_name(data$PROVINCE)
  data$DISTRICT <- to_title_clean(data$DISTRICT)

  # Match hospital coordinates
  hosp_idx <- match(data$`Program Hospital`, HOSPITAL_HUBS$HOSPITAL_KEY)
  data$HOSPITAL_LAT <- HOSPITAL_HUBS$HOSPITAL_LAT[hosp_idx]
  data$HOSPITAL_LNG <- HOSPITAL_HUBS$HOSPITAL_LNG[hosp_idx]

  # Geocode missing patient coordinates using district centroids
  has_coords <- ("LATITUDE" %in% colnames(data)) && ("LONGITUDE" %in% colnames(data))
  if (!has_coords) {
    data$LATITUDE <- NA_real_
    data$LONGITUDE <- NA_real_
  } else {
    data$LATITUDE <- suppressWarnings(as.numeric(data$LATITUDE))
    data$LONGITUDE <- suppressWarnings(as.numeric(data$LONGITUDE))
  }

  # Support ODK/Kobo GEOPOINT column ("lat lng alt acc") if present
  if ("GEOPOINT" %in% colnames(data)) {
    need_gp <- is.na(data$LATITUDE) | is.na(data$LONGITUDE)
    gp_vals <- trimws(as.character(data$GEOPOINT[need_gp]))
    if (length(gp_vals) > 0) {
      parts <- strsplit(gp_vals, "\\s+")
      lat_parsed <- suppressWarnings(sapply(parts, function(p) if (length(p) >= 2) as.numeric(p[1]) else NA_real_))
      lng_parsed <- suppressWarnings(sapply(parts, function(p) if (length(p) >= 2) as.numeric(p[2]) else NA_real_))
      data$LATITUDE[need_gp] <- lat_parsed
      data$LONGITUDE[need_gp] <- lng_parsed
    }
  }

  provided_mask <- !is.na(data$LATITUDE) & !is.na(data$LONGITUDE) &
    data$LATITUDE >= -3.0 & data$LATITUDE <= -1.0 &
    data$LONGITUDE >= 28.8 & data$LONGITUDE <= 31.0

  data$COORDINATE_SOURCE <- ifelse(provided_mask, "GPS Geopoint", "District Centroid")

  # Fill missing patient coordinates deterministically from district centroids
  missing_coord_idx <- which(!provided_mask)
  if (length(missing_coord_idx) > 0) {
    dist_match <- match(tolower(data$DISTRICT[missing_coord_idx]), tolower(centroids$DISTRICT))
    for (k in seq_along(missing_coord_idx)) {
      row_i <- missing_coord_idx[k]
      cm <- dist_match[k]
      if (!is.na(cm)) {
        # Deterministic micro-dispersion within district polygon bounds so points remain visible
        angle <- ((row_i * 137.5) %% 360) * pi / 180
        radius_frac <- 0.18 * (((row_i * 31) %% 100) / 100)
        lat_span <- (centroids$MAX_LAT[cm] - centroids$MIN_LAT[cm]) * radius_frac
        lng_span <- (centroids$MAX_LNG[cm] - centroids$MIN_LNG[cm]) * radius_frac
        data$LATITUDE[row_i] <- round(centroids$CENTROID_LAT[cm] + sin(angle) * lat_span, 5)
        data$LONGITUDE[row_i] <- round(centroids$CENTROID_LNG[cm] + cos(angle) * lng_span, 5)
        if (is.na(data$PROVINCE[row_i]) || !nzchar(data$PROVINCE[row_i])) {
          data$PROVINCE[row_i] <- centroids$PROVINCE[cm]
        }
      } else {
        # Province fallback if district is unmatched
        prov_rows <- centroids[tolower(centroids$PROVINCE) == tolower(data$PROVINCE[row_i]), ]
        if (nrow(prov_rows) > 0) {
          data$LATITUDE[row_i] <- mean(prov_rows$CENTROID_LAT)
          data$LONGITUDE[row_i] <- mean(prov_rows$CENTROID_LNG)
        } else {
          data$LATITUDE[row_i] <- -1.9403
          data$LONGITUDE[row_i] <- 29.8739
        }
      }
    }
  }

  # Fallback for unknown hospital coordinates: use Kigali center or mean patient location
  missing_hosp <- is.na(data$HOSPITAL_LAT) | is.na(data$HOSPITAL_LNG)
  if (any(missing_hosp)) {
    data$HOSPITAL_LAT[missing_hosp] <- -1.9536
    data$HOSPITAL_LNG[missing_hosp] <- 30.0606
  }

  # Calculate straight-line geodesic distance & estimated Rwanda road distance
  data$STRAIGHT_DISTANCE_KM <- round(
    haversine_km(data$LATITUDE, data$LONGITUDE, data$HOSPITAL_LAT, data$HOSPITAL_LNG), 1
  )

  if (!"TRAVEL DISTANCE KM" %in% colnames(data) || all(is.na(data$`TRAVEL DISTANCE KM`))) {
    # Rwanda's mountainous road network adds ~1.35x winding factor over straight-line distance
    data$`TRAVEL DISTANCE KM` <- round(data$STRAIGHT_DISTANCE_KM * 1.35, 1)
  } else {
    data$`TRAVEL DISTANCE KM` <- suppressWarnings(as.numeric(data$`TRAVEL DISTANCE KM`))
    na_dist <- is.na(data$`TRAVEL DISTANCE KM`)
    data$`TRAVEL DISTANCE KM`[na_dist] <- round(data$STRAIGHT_DISTANCE_KM[na_dist] * 1.35, 1)
  }

  if (!"TRAVEL DURATION HOURS" %in% colnames(data) || all(is.na(data$`TRAVEL DURATION HOURS`))) {
    # Estimate travel time from road distance (avg ~32 km/h in hilly terrain + 0.3h transfer)
    data$`TRAVEL DURATION HOURS` <- round(pmax(0.3, data$`TRAVEL DISTANCE KM` / 32 + 0.3), 1)
  } else {
    data$`TRAVEL DURATION HOURS` <- suppressWarnings(as.numeric(data$`TRAVEL DURATION HOURS`))
    na_time <- is.na(data$`TRAVEL DURATION HOURS`)
    data$`TRAVEL DURATION HOURS`[na_time] <- round(pmax(0.3, data$`TRAVEL DISTANCE KM`[na_time] / 32 + 0.3), 1)
  }

  data$AVG_SPEED_KMH <- round(data$`TRAVEL DISTANCE KM` / pmax(data$`TRAVEL DURATION HOURS`, 0.2), 1)
  data
}

# Normalize uploaded Excel columns & values safely
normalize_uploaded_data <- function(raw_df) {
  df <- as.data.frame(raw_df, stringsAsFactors = FALSE)
  names(df) <- trimws(names(df))
  lower_names <- tolower(names(df))

  rename_first <- function(candidates, target) {
    idx <- which(lower_names %in% tolower(candidates))
    if (length(idx) > 0 && !(target %in% names(df))) {
      names(df)[idx[1]] <<- target
      lower_names[idx[1]] <<- tolower(target)
    }
  }

  rename_first(c("program hospital", "hospital", "facility"), "Program Hospital")
  rename_first(c("redcap number", "redcap_number", "redcap id", "patient id"), "REDCAP NUMBER")
  rename_first(c("first name", "firstname"), "FIRST NAME")
  rename_first(c("last name", "lastname"), "LAST NAME")
  rename_first(c("gender", "sex"), "GENDER")
  rename_first(c("cleared for surgery", "cleared", "surgery clearance"), "CLEARED FOR SURGERY")
  rename_first(c("date of birth", "dob", "birth date"), "DATE OF BIRTH")
  rename_first(c("province", "region"), "PROVINCE")
  rename_first(c("district"), "DISTRICT")
  rename_first(c("sector"), "SECTOR")
  rename_first(c("conditions(medical)", "condition", "medical condition", "conditions"), "CONDITIONS(MEDICAL)")
  rename_first(c("procedure", "surgery type"), "PROCEDURE")
  rename_first(c("procedure date/surgery date", "surgery date", "procedure date"), "PROCEDURE DATE/SURGERY DATE")
  rename_first(c("latitude", "lat", "gps_lat", "patient_lat"), "LATITUDE")
  rename_first(c("longitude", "lng", "lon", "long", "gps_lng", "patient_lng"), "LONGITUDE")
  rename_first(c("geopoint", "gps", "coordinates"), "GEOPOINT")
  rename_first(c("travel distance km", "distance km", "distance_km", "travel_distance"), "TRAVEL DISTANCE KM")
  rename_first(c("travel duration hours", "travel hours", "travel_time", "duration hours"), "TRAVEL DURATION HOURS")

  # Ensure mandatory columns exist with safe fallbacks
  n <- nrow(df)
  if (!"REDCAP NUMBER" %in% names(df)) df$`REDCAP NUMBER` <- paste0("REC-", sprintf("%04d", seq_len(n)))
  if (!"Program Hospital" %in% names(df)) df$`Program Hospital` <- "UNSPECIFIED"
  if (!"GENDER" %in% names(df)) df$GENDER <- "Unknown"
  if (!"CLEARED FOR SURGERY" %in% names(df)) df$`CLEARED FOR SURGERY` <- "Unknown"
  if (!"DATE OF BIRTH" %in% names(df)) df$`DATE OF BIRTH` <- NA
  if (!"PROVINCE" %in% names(df)) df$PROVINCE <- "Unknown"
  if (!"DISTRICT" %in% names(df)) df$DISTRICT <- "Unknown"
  if (!"CONDITIONS(MEDICAL)" %in% names(df)) df$`CONDITIONS(MEDICAL)` <- "Unspecified"
  if (!"PROCEDURE" %in% names(df)) df$PROCEDURE <- "Unspecified"
  if (!"PROCEDURE DATE/SURGERY DATE" %in% names(df)) df$`PROCEDURE DATE/SURGERY DATE` <- NA

  # Standardize categorical values
  df$GENDER <- toupper(trimws(as.character(df$GENDER)))
  df$GENDER[df$GENDER %in% c("FEMALE", "F")] <- "F"
  df$GENDER[df$GENDER %in% c("MALE", "M")] <- "M"
  df$GENDER[is.na(df$GENDER) | !nzchar(df$GENDER)] <- "Unknown"

  df$`CLEARED FOR SURGERY` <- to_title_clean(df$`CLEARED FOR SURGERY`)
  df$`CLEARED FOR SURGERY`[is.na(df$`CLEARED FOR SURGERY`)] <- "Unknown"

  df$`CONDITIONS(MEDICAL)` <- trimws(as.character(df$`CONDITIONS(MEDICAL)`))
  df$`CONDITIONS(MEDICAL)`[is.na(df$`CONDITIONS(MEDICAL)`) | !nzchar(df$`CONDITIONS(MEDICAL)`)] <- "Other"

  df$`DATE OF BIRTH` <- parse_flexible_date(df$`DATE OF BIRTH`)
  df$`PROCEDURE DATE/SURGERY DATE` <- parse_flexible_date(df$`PROCEDURE DATE/SURGERY DATE`)

  # Harmonized OPERATED definition: cleared AND has recorded surgery date
  if (!"OPERATED" %in% names(df)) {
    df$OPERATED <- ifelse(
      df$`CLEARED FOR SURGERY` == "Yes" & !is.na(df$`PROCEDURE DATE/SURGERY DATE`),
      "Yes", "No"
    )
  } else {
    df$OPERATED <- to_title_clean(df$OPERATED)
  }

  df$PATIENT_STATUS <- compute_patient_status(df$`CLEARED FOR SURGERY`, df$OPERATED)
  df$AGE_YEARS <- calculate_age(df$`DATE OF BIRTH`)
  df$AGE_GROUP_DETAILED <- categorize_age_detailed(df$`DATE OF BIRTH`)
  df$AGE_GROUP_5YEAR <- categorize_age_5year(df$`DATE OF BIRTH`)

  df <- enrich_geospatial_metrics(df)
  df
}

# ==========================================
# GENERATE SAMPLE DATA WITH GEOCOORDINATES, DISTANCE & TRAVEL TIME
# ==========================================

generate_sample_data <- function(n = 200) {
  set.seed(2026)

  centroids <- geo_ref$district_centroids
  hospitals <- c("BUSHENGE", "KIBUYE", "RWINKWAVU", "BUTARO", "KIREHE")
  conditions <- c("Contracture", "Cleft", "Mass Excision", "Keloids", "Other")
  procedures <- c("Cleft Lip Repair", "Contracture Release", "Mass Excision",
                  "Keloid Excision", "Scar Revision")

  # Map hospitals to realistic primary catchment provinces while allowing cross-province referrals
  hospital_primary_provinces <- list(
    "BUSHENGE"  = c("Western", "Western", "Southern"),
    "KIBUYE"    = c("Western", "Western", "Southern", "Kigali"),
    "RWINKWAVU" = c("Eastern", "Eastern", "Kigali", "Northern"),
    "BUTARO"    = c("Northern", "Northern", "Kigali", "Western"),
    "KIREHE"    = c("Eastern", "Eastern", "Southern")
  )

  assigned_hospitals <- sample(hospitals, n, replace = TRUE, prob = c(0.20, 0.22, 0.24, 0.18, 0.16))

  # Sample district per patient realistically from catchment provinces
  sampled_indices <- vapply(assigned_hospitals, function(h) {
    pref_prov <- sample(hospital_primary_provinces[[h]], 1)
    # 85% from preferred catchment, 15% national referrals
    if (runif(1) < 0.85) {
      pool <- which(centroids$PROVINCE == pref_prov)
    } else {
      pool <- seq_len(nrow(centroids))
    }
    sample(pool, 1)
  }, integer(1))

  sel_districts <- centroids[sampled_indices, ]

  # Generate realistic patient GPS geopoints inside each district's bounds
  lat_jitter <- (sel_districts$MAX_LAT - sel_districts$MIN_LAT) * runif(n, -0.32, 0.32)
  lng_jitter <- (sel_districts$MAX_LNG - sel_districts$MIN_LNG) * runif(n, -0.32, 0.32)
  patient_lat <- round(sel_districts$CENTROID_LAT + lat_jitter, 5)
  patient_lng <- round(sel_districts$CENTROID_LNG + lng_jitter, 5)

  cleared_status <- sample(c("Yes", "No", "Postponed"), n, replace = TRUE, prob = c(0.64, 0.22, 0.14))
  # Among cleared patients, ~76% already have a surgery date (Operated), ~24% are Waiting
  proc_dates <- as.Date(rep(NA, n))
  operated_mask <- cleared_status == "Yes" & runif(n) < 0.76
  proc_dates[operated_mask] <- sample(
    seq(as.Date("2024-01-10"), as.Date("2026-10-30"), by = "day"),
    sum(operated_mask), replace = TRUE
  )

  # Realistic pediatric & adult age distribution (weighted towards children/youth for OSR)
  dob_pool <- c(
    sample(seq(as.Date("2016-01-01"), as.Date("2026-06-01"), by = "day"), n, replace = TRUE),
    sample(seq(as.Date("1975-01-01"), as.Date("2015-12-31"), by = "day"), n, replace = TRUE)
  )
  dob <- sample(dob_pool, n, prob = c(rep(0.72, n), rep(0.28, n)))

  data <- data.frame(
    `Program Hospital` = assigned_hospitals,
    `REDCAP NUMBER` = paste0("OSR-", sprintf("%04d", seq_len(n))),
    GENDER = sample(c("F", "M"), n, replace = TRUE, prob = c(0.45, 0.55)),
    `CLEARED FOR SURGERY` = cleared_status,
    `DATE OF BIRTH` = dob,
    PROVINCE = sel_districts$PROVINCE,
    DISTRICT = sel_districts$DISTRICT,
    SECTOR = paste0("Sector_", sample(1:5, n, replace = TRUE)),
    LATITUDE = patient_lat,
    LONGITUDE = patient_lng,
    WEIGHT = round(runif(n, 8, 78), 1),
    HEIGHT = round(runif(n, 68, 182), 1),
    `CONDITIONS(MEDICAL)` = sample(conditions, n, replace = TRUE, prob = c(0.32, 0.34, 0.16, 0.10, 0.08)),
    PROCEDURE = sample(procedures, n, replace = TRUE),
    `PROCEDURE DATE/SURGERY DATE` = proc_dates,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  data$OPERATED <- ifelse(data$`CLEARED FOR SURGERY` == "Yes" & !is.na(data$`PROCEDURE DATE/SURGERY DATE`), "Yes", "No")
  data$PATIENT_STATUS <- compute_patient_status(data$`CLEARED FOR SURGERY`, data$OPERATED)
  data$AGE_YEARS <- calculate_age(data$`DATE OF BIRTH`)
  data$AGE_GROUP_DETAILED <- categorize_age_detailed(data$`DATE OF BIRTH`)
  data$AGE_GROUP_5YEAR <- categorize_age_5year(data$`DATE OF BIRTH`)

  # Attach hospital coords, calculate geodesic & road distance, and derive realistic travel time
  hosp_idx <- match(data$`Program Hospital`, HOSPITAL_HUBS$HOSPITAL_KEY)
  data$HOSPITAL_LAT <- HOSPITAL_HUBS$HOSPITAL_LAT[hosp_idx]
  data$HOSPITAL_LNG <- HOSPITAL_HUBS$HOSPITAL_LNG[hosp_idx]
  data$COORDINATE_SOURCE <- "GPS Geopoint"
  data$STRAIGHT_DISTANCE_KM <- round(
    haversine_km(data$LATITUDE, data$LONGITUDE, data$HOSPITAL_LAT, data$HOSPITAL_LNG), 1
  )
  # Rwanda mountainous road factor (~1.25x to 1.48x straight-line distance)
  road_factor <- runif(n, 1.25, 1.48)
  data$`TRAVEL DISTANCE KM` <- round(pmax(1.5, data$STRAIGHT_DISTANCE_KM * road_factor), 1)
  # Realistic travel time (hours) correlated with distance + terrain/transfer variance
  terrain_speed_kmh <- runif(n, 24, 42)
  transfer_overhead_hrs <- runif(n, 0.2, 0.65)
  data$`TRAVEL DURATION HOURS` <- round(pmax(0.3, data$`TRAVEL DISTANCE KM` / terrain_speed_kmh + transfer_overhead_hrs), 1)
  data$AVG_SPEED_KMH <- round(data$`TRAVEL DISTANCE KM` / pmax(data$`TRAVEL DURATION HOURS`, 0.2), 1)

  data
}

# ==========================================
# UI DEFINITION
# ==========================================

ui <- dashboardPage(
  skin = "blue",

  dashboardHeader(
    title = tags$a(
      href = "#",
      class = "osr-brand-link",
      tags$img(src = "logo.svg", alt = "Operation Smile Rwanda Logo", class = "osr-brand-logo")
    ),
    titleWidth = 270,
    tags$li(
      class = "dropdown osr-header-status",
      uiOutput("header_dataset_badge")
    )
  ),

  dashboardSidebar(
    width = 270,
    sidebarMenu(
      id = "sidebar_menu",
      menuItem("Data Source", tabName = "upload", icon = icon("database")),
      menuItem("Summary Overview", tabName = "Summary", icon = icon("gauge-high"), selected = TRUE),
      menuItem("Detailed Analytics", tabName = "dashboard", icon = icon("chart-column")),
      menuItem("Age Analysis", tabName = "age_analysis", icon = icon("child-reaching")),
      menuItem("Geographic & Geopoints", tabName = "map", icon = icon("location-dot")),
      menuItem("Data View", tabName = "data", icon = icon("table"))
    ),

    tags$div(
      class = "sidebar-filter-panel",
      tags$div(
        class = "sidebar-filter-header",
        icon("sliders"),
        tags$span("Global Filters")
      ),

      selectizeInput(
        "filter_province", "Province:",
        choices = NULL, multiple = TRUE,
        options = list(plugins = list("remove_button"), placeholder = "All Provinces")
      ),
      selectizeInput(
        "filter_hospital", "Program Hospital:",
        choices = NULL, multiple = TRUE,
        options = list(plugins = list("remove_button"), placeholder = "All Hospitals")
      ),
      selectizeInput(
        "filter_gender", "Gender:",
        choices = NULL, multiple = TRUE,
        options = list(plugins = list("remove_button"), placeholder = "All Genders")
      ),
      selectizeInput(
        "filter_condition", "Medical Condition:",
        choices = NULL, multiple = TRUE,
        options = list(plugins = list("remove_button"), placeholder = "All Conditions")
      ),
      selectizeInput(
        "filter_surgery", "Surgery Clearance:",
        choices = NULL, multiple = TRUE,
        options = list(plugins = list("remove_button"), placeholder = "All Statuses")
      ),

      actionButton(
        "reset_filters", "Reset All Filters",
        icon = icon("rotate-left"),
        class = "btn-reset-filters"
      )
    )
  ),

  dashboardBody(
    tags$head(
      tags$title("Operation Smile Rwanda | Health Operations Dashboard"),
      tags$link(rel = "shortcut icon", href = "logo.svg"),
      tags$style(HTML("
        /* ---- Global Typography & Canvas ---- */
        body, h1, h2, h3, h4, h5, h6, .h1, .h2, .h3, .h4, .h5, .h6 {
          font-family: 'Inter', 'Segoe UI', system-ui, -apple-system, sans-serif;
        }
        body { background-color: #F4F7FA; color: #1E293B; font-size: 14px; }
        .content-wrapper, .right-side { background-color: #F4F7FA; }
        .content { padding: 18px 22px; }

        /* ---- Header & Navbar ---- */
        .skin-blue .main-header .logo {
          background-color: #152946;
          color: #FFFFFF;
          height: 54px;
          line-height: 54px;
          padding: 4px 12px;
          border-bottom: 1px solid rgba(255,255,255,0.08);
        }
        .skin-blue .main-header .logo:hover { background-color: #1B365D; }
        .skin-blue .main-header .navbar {
          background-color: #1B365D;
          min-height: 54px;
          box-shadow: 0 2px 6px rgba(15, 23, 42, 0.15);
        }
        .skin-blue .main-header .navbar .sidebar-toggle {
          height: 54px;
          padding: 17px 16px;
          color: #FFFFFF;
        }
        .skin-blue .main-header .navbar .sidebar-toggle:hover { background-color: #244675; }
        .osr-brand-link { display: inline-flex; align-items: center; height: 100%; }
        .osr-brand-logo { height: 38px; width: auto; max-width: 100%; }

        .osr-header-status {
          display: flex;
          align-items: center;
          height: 54px;
          padding-right: 16px;
        }
        .osr-badge {
          display: inline-flex;
          align-items: center;
          gap: 7px;
          padding: 6px 12px;
          border-radius: 999px;
          font-size: 12.5px;
          font-weight: 600;
          letter-spacing: 0.2px;
        }
        .osr-badge-active { background: #0F766E; color: #FFFFFF; border: 1px solid #14B8A6; }
        .osr-badge-empty  { background: #334155; color: #F1F5F9; border: 1px solid #475569; }

        /* ---- Sidebar ---- */
        .skin-blue .main-sidebar {
          background-color: #152946;
          padding-top: 54px;
        }
        .skin-blue .sidebar-menu > li > a {
          color: #E2E8F0;
          font-weight: 500;
          font-size: 14px;
          padding: 12px 16px;
          border-left: 4px solid transparent;
          transition: background-color 0.18s ease, border-color 0.18s ease;
        }
        .skin-blue .sidebar-menu > li:hover > a,
        .skin-blue .sidebar-menu > li.active > a {
          background-color: #1E3A5F;
          color: #FFFFFF;
          border-left-color: #38BDF8;
        }
        .sidebar-filter-panel {
          padding: 14px 16px 24px 16px;
          margin-top: 10px;
          border-top: 1px solid rgba(255,255,255,0.12);
        }
        .sidebar-filter-header {
          display: flex;
          align-items: center;
          gap: 8px;
          color: #7DD3FC;
          font-size: 13px;
          font-weight: 700;
          text-transform: uppercase;
          letter-spacing: 0.7px;
          margin-bottom: 12px;
        }
        .sidebar-filter-panel .control-label {
          color: #E2E8F0;
          font-size: 12.5px;
          font-weight: 600;
          margin-bottom: 4px;
        }
        .sidebar-filter-panel .selectize-input {
          background-color: #FFFFFF;
          border: 1px solid #CBD5E1;
          border-radius: 6px;
          font-size: 12.5px;
          min-height: 34px;
        }
        .btn-reset-filters {
          width: 100%;
          margin-top: 8px;
          background-color: #0284C7;
          color: #FFFFFF;
          border: none;
          border-radius: 6px;
          padding: 9px 12px;
          font-weight: 600;
          font-size: 13px;
          transition: background-color 0.15s ease;
        }
        .btn-reset-filters:hover, .btn-reset-filters:focus {
          background-color: #0369A1;
          color: #FFFFFF;
          outline: 2px solid #7DD3FC;
        }

        /* ---- Page Headers ---- */
        .page-header-block {
          margin: 0 0 18px 0;
          padding-bottom: 10px;
          border-bottom: 2px solid #E2E8F0;
        }
        .page-header-block h2 {
          margin: 0;
          font-size: 23px;
          font-weight: 700;
          color: #0F172A;
        }
        .page-header-block p {
          margin: 4px 0 0 0;
          font-size: 13.5px;
          color: #475569;
        }

        /* ---- High-Contrast WCAG AA Value & Info Boxes ---- */
        .small-box.bg-navy       { background-color: #1E3A8A !important; color: #FFFFFF !important; }
        .small-box.bg-green      { background-color: #15803D !important; color: #FFFFFF !important; }
        .small-box.bg-light-blue { background-color: #0369A1 !important; color: #FFFFFF !important; }
        .small-box.bg-red        { background-color: #B91C1C !important; color: #FFFFFF !important; }
        .bg-osr-navy    { background-color: #1E3A8A !important; color: #FFFFFF !important; }
        .bg-osr-emerald { background-color: #15803D !important; color: #FFFFFF !important; }
        .bg-osr-sky     { background-color: #0369A1 !important; color: #FFFFFF !important; }
        .bg-osr-crimson { background-color: #B91C1C !important; color: #FFFFFF !important; }
        .bg-osr-amber   { background-color: #B45309 !important; color: #FFFFFF !important; }
        .bg-osr-teal    { background-color: #0F766E !important; color: #FFFFFF !important; }

        .small-box {
          border-radius: 10px;
          box-shadow: 0 3px 10px rgba(15, 23, 42, 0.10);
          margin-bottom: 18px;
          overflow: hidden;
        }
        .small-box .inner { padding: 16px 18px; }
        .small-box h3 {
          font-size: 34px;
          font-weight: 800;
          margin: 0 0 6px 0;
          font-variant-numeric: tabular-nums;
        }
        .small-box p { font-size: 14px; font-weight: 600; margin: 0; color: #F8FAFC; }
        .small-box .icon { font-size: 60px; top: 14px; right: 16px; color: rgba(255,255,255,0.20); }

        .info-box {
          min-height: 92px;
          border-radius: 10px;
          box-shadow: 0 2px 8px rgba(15, 23, 42, 0.08);
          border: 1px solid #E2E8F0;
          background: #FFFFFF;
          margin-bottom: 18px;
          overflow: hidden;
        }
        .info-box-icon {
          border-radius: 0;
          height: 92px;
          line-height: 92px;
          width: 78px;
          font-size: 32px;
        }
        .info-box-content { padding: 14px 16px; margin-left: 78px; }
        .info-box-text {
          font-size: 12.5px;
          font-weight: 700;
          text-transform: uppercase;
          letter-spacing: 0.4px;
          color: #475569;
        }
        .info-box-number {
          font-size: 24px;
          font-weight: 800;
          color: #0F172A;
          margin-top: 4px;
          font-variant-numeric: tabular-nums;
        }
        .info-box .progress-description { font-size: 12px; color: #64748B; margin-top: 2px; }

        /* ---- Cards / Boxes ---- */
        .box {
          border-radius: 10px;
          border-top: 3px solid #1B365D;
          box-shadow: 0 2px 8px rgba(15, 23, 42, 0.06);
          border-left: 1px solid #E2E8F0;
          border-right: 1px solid #E2E8F0;
          border-bottom: 1px solid #E2E8F0;
          background: #FFFFFF;
          margin-bottom: 20px;
        }
        .box.box-solid > .box-header {
          background-color: #F8FAFC !important;
          color: #0F172A !important;
          border-bottom: 1px solid #E2E8F0;
          border-radius: 8px 8px 0 0;
          padding: 12px 16px;
        }
        .box.box-solid.box-primary { border-top: 3px solid #1D4ED8; }
        .box.box-solid.box-info    { border-top: 3px solid #0284C7; }
        .box.box-solid.box-success { border-top: 3px solid #15803D; }
        .box.box-solid.box-warning { border-top: 3px solid #D97706; }
        .box-header .box-title {
          font-size: 15.5px;
          font-weight: 700;
          color: #0F172A;
        }
        .box-body { padding: 16px; }

        /* ---- Action Buttons ---- */
        .btn-osr-primary {
          background-color: #1B365D;
          color: #FFFFFF;
          border: none;
          border-radius: 8px;
          width: 100%;
          padding: 12px 16px;
          font-size: 15px;
          font-weight: 600;
          transition: background-color 0.15s ease;
        }
        .btn-osr-primary:hover, .btn-osr-primary:focus {
          background-color: #152946;
          color: #FFFFFF;
          outline: 2px solid #38BDF8;
        }
        .btn-osr-secondary {
          background-color: #0F766E;
          color: #FFFFFF;
          border: none;
          border-radius: 6px;
          padding: 8px 14px;
          font-weight: 600;
        }
        .btn-osr-secondary:hover { background-color: #115E59; color: #FFFFFF; }

        /* ---- Insight Cards & Status Cards ---- */
        .insight-panel {
          background: #F8FAFC;
          border-left: 4px solid #0284C7;
          border-radius: 6px;
          padding: 14px 16px;
          font-size: 13.8px;
          line-height: 1.6;
          color: #1E293B;
        }
        .insight-panel ul { margin: 6px 0 0 0; padding-left: 20px; }
        .insight-panel li { margin-bottom: 4px; }

        .status-grid {
          display: grid;
          grid-template-columns: repeat(2, 1fr);
          gap: 10px;
        }
        .status-metric-tile {
          background: #F8FAFC;
          border: 1px solid #E2E8F0;
          border-radius: 8px;
          padding: 10px 12px;
        }
        .status-metric-label { font-size: 11.5px; font-weight: 700; color: #64748B; text-transform: uppercase; }
        .status-metric-val { font-size: 18px; font-weight: 800; color: #0F172A; margin-top: 2px; }

        /* ---- Shiny Validate Empty State Visibility ---- */
        .shiny-output-error-validation {
          color: #334155;
          background-color: #F8FAFC;
          border: 1px dashed #94A3B8;
          border-radius: 8px;
          padding: 28px 20px;
          text-align: center;
          font-size: 14px;
          font-weight: 600;
          margin: 10px 0;
        }

        /* ---- DataTables Polish ---- */
        .dataTables_wrapper { padding: 4px; font-size: 13px; }
        table.dataTable thead th { background-color: #F1F5F9; color: #0F172A; font-weight: 700; }

        /* ---- Responsive Media Queries (Mobile, Tablet, Laptop, Ultra-Wide) ---- */
        @media (max-width: 992px) {
          .small-box .icon { display: none; }
          .small-box h3 { font-size: 26px; }
          .status-grid { grid-template-columns: 1fr; }
        }
        @media (max-width: 767px) {
          .skin-blue .main-header .logo { width: 100% !important; text-align: left; }
          .skin-blue .main-header .navbar { margin-left: 0 !important; }
          .osr-header-status { display: none; }
          .content { padding: 12px; }
        }
        @media (min-width: 1800px) {
          .content { max-width: 1760px; margin: 0 auto; }
        }
      "))
    ),

    tabItems(
      # ==========================================
      # DATA SOURCE TAB (Balanced 6 + 6 Grid)
      # ==========================================
      tabItem(
        tabName = "upload",
        div(class = "page-header-block",
            h2("Data Source & Ingestion"),
            p("Load synthetic Rwanda clinical records with GPS coordinates or upload an Operation Smile Excel workbook.")
        ),

        fluidRow(
          column(
            width = 6,
            box(
              title = "Option 1: Load Sample Dataset (200 Records)",
              status = "primary", solidHeader = TRUE, width = 12,
              p("Generates 200 synthetic patient records across Rwanda's 30 districts with exact GPS coordinates, program hospital hubs, estimated road travel distance (km), and travel duration (hours)."),
              actionButton(
                "load_sample", "Load Sample Data (with Geopoints)",
                icon = icon("play-circle"), class = "btn-osr-primary"
              )
            ),
            box(
              title = "Option 2: Upload Hospital Excel File",
              status = "info", solidHeader = TRUE, width = 12,
              p("Supports .xlsx and .xls clinical exports. Automatically normalizes column casing, derives missing district geopoints, and computes road travel distance and duration."),
              fileInput(
                "file_upload", "Select Excel Workbook (.xlsx or .xls)",
                accept = c(".xlsx", ".xls"),
                buttonLabel = "Browse...",
                placeholder = "No file selected"
              )
            )
          ),

          column(
            width = 6,
            box(
              title = "Active Dataset Status",
              status = "success", solidHeader = TRUE, width = 12,
              uiOutput("data_status_card")
            ),
            box(
              title = "Schema Compatibility & Upload Guide",
              status = "warning", solidHeader = TRUE, width = 12,
              div(class = "insight-panel",
                  tags$strong("Supported Columns (Case-Insensitive Mapping):"),
                  tags$ul(
                    tags$li(tags$code("Program Hospital"), " — e.g., BUSHENGE, KIBUYE, RWINKWAVU, BUTARO, KIREHE"),
                    tags$li(tags$code("PROVINCE"), " & ", tags$code("DISTRICT"), " — Automatically matched to Rwanda's 30 official districts"),
                    tags$li(tags$code("LATITUDE"), " & ", tags$code("LONGITUDE"), " (or ", tags$code("GEOPOINT"), ") — Optional; auto-geocoded from district centroids if absent"),
                    tags$li(tags$code("TRAVEL DISTANCE KM"), " & ", tags$code("TRAVEL DURATION HOURS"), " — Optional; derived via Haversine + Rwanda road factor if absent"),
                    tags$li(tags$code("DATE OF BIRTH"), ", ", tags$code("CLEARED FOR SURGERY"), ", ", tags$code("PROCEDURE DATE/SURGERY DATE"))
                  )
              )
            )
          )
        )
      ),

      # ==========================================
      # SUMMARY OVERVIEW TAB
      # ==========================================
      tabItem(
        tabName = "Summary",
        div(class = "page-header-block",
            h2("Program Overview"),
            p("Executive operational snapshot across patient screening, surgery clearance, and clinical conditions.")
        ),

        fluidRow(
          valueBoxOutput("card_screened", width = 3),
          valueBoxOutput("card_operated", width = 3),
          valueBoxOutput("card_waiting", width = 3),
          valueBoxOutput("card_postponed", width = 3)
        ),

        fluidRow(
          box(
            title = "Gender Distribution", status = "primary", solidHeader = TRUE, width = 4,
            plotlyOutput("summary_gender_chart", height = "320px")
          ),
          box(
            title = "Surgery Clearance Status", status = "primary", solidHeader = TRUE, width = 4,
            plotlyOutput("summary_surgery_chart", height = "320px")
          ),
          box(
            title = "Top Conditions Treated", status = "info", solidHeader = TRUE, width = 4,
            plotlyOutput("summary_conditions_chart", height = "320px")
          )
        ),

        fluidRow(
          box(
            title = "Operational Insights & Recommendations",
            status = "warning", solidHeader = TRUE, width = 12,
            uiOutput("insights_summary")
          )
        )
      ),

      # ==========================================
      # DETAILED ANALYTICS TAB
      # ==========================================
      tabItem(
        tabName = "dashboard",
        div(class = "page-header-block",
            h2("Detailed Clinical & Access Analytics"),
            p("Breakdown of patient travel burden, gender clearance parity, conditions, hospitals, and provinces.")
        ),

        fluidRow(
          infoBoxOutput("travel_mean", width = 3),
          infoBoxOutput("travel_median", width = 3),
          infoBoxOutput("travel_dist_mean", width = 3),
          infoBoxOutput("travel_dist_max", width = 3)
        ),

        fluidRow(
          box(
            title = "Patients by Gender", status = "primary", solidHeader = TRUE, width = 6,
            plotlyOutput("dash_gender_pie", height = "350px")
          ),
          box(
            title = "Surgery Clearance by Gender", status = "primary", solidHeader = TRUE, width = 6,
            plotlyOutput("dash_surgery_gender", height = "350px")
          )
        ),

        fluidRow(
          box(
            title = "Conditions Distribution", status = "info", solidHeader = TRUE, width = 6,
            plotlyOutput("dash_conditions_bar", height = "350px")
          ),
          box(
            title = "Conditions by Surgery Clearance", status = "info", solidHeader = TRUE, width = 6,
            plotlyOutput("dash_conditions_surgery", height = "350px")
          )
        ),

        fluidRow(
          box(
            title = "Patients by Program Hospital", status = "warning", solidHeader = TRUE, width = 6,
            plotlyOutput("dash_hospital_bar", height = "350px")
          ),
          box(
            title = "Patients by Province", status = "success", solidHeader = TRUE, width = 6,
            plotlyOutput("dash_province_bar", height = "350px")
          )
        ),

        fluidRow(
          box(
            title = "Clinical & Access Insights",
            status = "warning", solidHeader = TRUE, width = 12,
            uiOutput("insights_dashboard")
          )
        )
      ),

      # ==========================================
      # AGE ANALYSIS TAB
      # ==========================================
      tabItem(
        tabName = "age_analysis",
        div(class = "page-header-block",
            h2("Age Group Analysis"),
            p("Detailed pediatric and adult cohort breakdown comparing screened vs. operated patients.")
        ),

        fluidRow(
          box(
            title = "Age Distribution - All Screened (Detailed)", status = "primary", solidHeader = TRUE, width = 6,
            plotlyOutput("age_screened_detailed", height = "350px")
          ),
          box(
            title = "Age Distribution - All Screened (5-Year Intervals)", status = "info", solidHeader = TRUE, width = 6,
            plotlyOutput("age_screened_5year", height = "350px")
          )
        ),

        fluidRow(
          box(
            title = "Age Distribution - Operated (Detailed)", status = "success", solidHeader = TRUE, width = 6,
            plotlyOutput("age_operated_detailed", height = "350px")
          ),
          box(
            title = "Age Distribution - Operated (5-Year Intervals)", status = "warning", solidHeader = TRUE, width = 6,
            plotlyOutput("age_operated_5year", height = "350px")
          )
        ),

        fluidRow(
          box(
            title = "Screened vs. Operated Comparison by Age Cohort", status = "primary", solidHeader = TRUE, width = 12,
            plotlyOutput("age_comparison_chart", height = "400px")
          )
        ),

        fluidRow(
          box(
            title = "Cohort Insights", status = "warning", solidHeader = TRUE, width = 12,
            uiOutput("insights_age")
          )
        )
      ),

      # ==========================================
      # GEOGRAPHIC & GEOPOINT ANALYSIS TAB (NATIVE R GGPLOT2 GRAPHS)
      # ==========================================
      tabItem(
        tabName = "map",
        div(class = "page-header-block",
            h2("Geographic & Geopoint Analysis (R Graphics)"),
            p("Native R ggplot2 spatial mapping of Rwanda patient geopoints, hospital catchment flows, travel distance (km), and travel time (hours).")
        ),

        # Geographic Controls Bar
        fluidRow(
          box(
            title = "Geopoint & Spatial Analysis Controls",
            status = "primary", solidHeader = TRUE, width = 12,
            fluidRow(
              column(3,
                     selectInput("map_metric", "Choropleth Metric:",
                                 choices = c(
                                   "Total Patients" = "total",
                                   "Operated Patients" = "operated",
                                   "Waiting Patients" = "waiting",
                                   "Postponed Patients" = "postponed",
                                   "Surgery Clearance Rate (%)" = "clearance_rate",
                                   "Mean Distance Travelled (km)" = "mean_distance_km",
                                   "Mean Time Travelled (hrs)" = "mean_time_hrs"
                                 ),
                                 selected = "total")
              ),
              column(3,
                     selectInput("map_level", "Boundary Level:",
                                 choices = c("District (30 Districts)" = "district",
                                             "Province (5 Provinces)" = "province"),
                                 selected = "district")
              ),
              column(4,
                     tags$label("Map Overlays:"),
                     div(style = "display: flex; gap: 14px; flex-wrap: wrap; padding-top: 4px;",
                         checkboxInput("geo_show_points", "Patient Geopoints", value = TRUE),
                         checkboxInput("geo_show_flows", "Catchment Flows", value = TRUE),
                         checkboxInput("geo_show_labels", "Region Labels", value = TRUE)
                     )
              ),
              column(2,
                     tags$label("Actions:"),
                     div(style = "display: flex; flex-direction: column; gap: 6px;",
                         actionButton("refresh_map", "Reset Map Options", icon = icon("rotate"), class = "btn-osr-secondary"),
                         downloadButton("download_geo_map", "Export Map PNG", class = "btn btn-default btn-sm")
                     )
              )
            )
          )
        ),

        # Geographic & Travel KPI Summary
        fluidRow(
          infoBoxOutput("geo_kpi_districts", width = 3),
          infoBoxOutput("geo_kpi_mean_dist", width = 3),
          infoBoxOutput("geo_kpi_mean_time", width = 3),
          infoBoxOutput("geo_kpi_max_dist", width = 3)
        ),

        # Row 1: R ggplot2 Rwanda Geopoint Spatial Map + 2D Spatial Density Contour
        fluidRow(
          box(
            title = "Rwanda Spatial Map: Patient Geopoints & Hospital Catchment Flows (ggplot2)",
            status = "primary", solidHeader = TRUE, width = 7,
            plotOutput("geo_rwanda_map", height = "520px")
          ),
          box(
            title = "Geopoint Spatial Density & Hotspot Contours (ggplot2)",
            status = "info", solidHeader = TRUE, width = 5,
            plotOutput("geo_density_plot", height = "520px")
          )
        ),

        # Row 2: Distance Travelled vs Time Travelled + Travel Burden by Province
        fluidRow(
          box(
            title = "Distance Travelled (km) vs. Time Travelled (hours) by Hospital",
            status = "success", solidHeader = TRUE, width = 6,
            plotOutput("geo_distance_time_plot", height = "390px")
          ),
          box(
            title = "Travel Distance Distribution by Province (Boxplot + Geopoints)",
            status = "warning", solidHeader = TRUE, width = 6,
            plotOutput("geo_travel_boxplot", height = "390px")
          )
        ),

        # Row 3: Province & Top Districts R ggplot2 Bar Charts
        fluidRow(
          box(
            title = "Patients by Province: Total, Operated & Waiting",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("map_province_chart", height = "370px")
          ),
          box(
            title = "Top 10 Districts by Patient Count & Average Distance",
            status = "warning", solidHeader = TRUE, width = 6,
            plotOutput("map_district_chart", height = "370px")
          )
        ),

        # Row 4: Top Regions Table & Spatial Insights
        fluidRow(
          box(
            title = "Regional Geopoint & Travel Summary Table",
            status = "info", solidHeader = TRUE, width = 7,
            DTOutput("top_regions_table")
          ),
          box(
            title = "Spatial Distribution & Travel Insights",
            status = "success", solidHeader = TRUE, width = 5,
            uiOutput("insights_map")
          )
        )
      ),

      # ==========================================
      # DATA VIEW TAB (Unnested Boxes, Single Renderer)
      # ==========================================
      tabItem(
        tabName = "data",
        div(class = "page-header-block",
            h2("Patient Records & Geopoint Table"),
            p("Inspect filtered clinical records, patient coordinates, calculated road distance, and travel time.")
        ),

        fluidRow(
          box(
            title = "Dataset Insights", status = "warning", solidHeader = TRUE, width = 12,
            uiOutput("insights_data")
          )
        ),

        fluidRow(
          box(
            title = "Interactive Patient & Geopoint Table",
            status = "primary", solidHeader = TRUE, width = 12,
            div(style = "margin-bottom: 14px;",
                downloadButton("download_data", "Download Filtered CSV (with Geopoints & Travel Metrics)", class = "btn-osr-secondary")
            ),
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

  initial_data <- generate_sample_data(200)
  patient_data <- reactiveVal(initial_data)
  active_source_label <- reactiveVal("Sample Geopoint Data")

  # Populate sidebar selectize filters from dataset
  sync_filter_choices <- function(data) {
    updateSelectizeInput(session, "filter_province",
                         choices = sort(unique(na.omit(data$PROVINCE))),
                         selected = character(0), server = FALSE)
    updateSelectizeInput(session, "filter_hospital",
                         choices = sort(unique(na.omit(data$`Program Hospital`))),
                         selected = character(0), server = FALSE)
    updateSelectizeInput(session, "filter_gender",
                         choices = sort(unique(na.omit(data$GENDER))),
                         selected = character(0), server = FALSE)
    updateSelectizeInput(session, "filter_condition",
                         choices = sort(unique(na.omit(data$`CONDITIONS(MEDICAL)`))),
                         selected = character(0), server = FALSE)
    updateSelectizeInput(session, "filter_surgery",
                         choices = sort(unique(na.omit(data$`CLEARED FOR SURGERY`))),
                         selected = character(0), server = FALSE)
  }

  # Initialize sidebar filter choices for preloaded sample data
  sync_filter_choices(initial_data)

  # Filtered reactive dataset
  filtered_data <- reactive({
    data <- patient_data()
    req(data)

    if (length(input$filter_province) > 0) {
      data <- data %>% filter(PROVINCE %in% input$filter_province)
    }
    if (length(input$filter_hospital) > 0) {
      data <- data %>% filter(`Program Hospital` %in% input$filter_hospital)
    }
    if (length(input$filter_gender) > 0) {
      data <- data %>% filter(GENDER %in% input$filter_gender)
    }
    if (length(input$filter_condition) > 0) {
      data <- data %>% filter(`CONDITIONS(MEDICAL)` %in% input$filter_condition)
    }
    if (length(input$filter_surgery) > 0) {
      data <- data %>% filter(`CLEARED FOR SURGERY` %in% input$filter_surgery)
    }

    data
  })

  # Helper for structured HTML insights (XSS-safe via htmlEscape)
  render_insights_html <- function(data, context = "general") {
    if (is.null(data)) {
      return(div(class = "insight-panel",
                 "No dataset loaded yet. Open the Data Source tab to load sample geopoint data or upload an Excel file."))
    }
    if (nrow(data) == 0) {
      return(div(class = "insight-panel",
                 "No records match the current filter combination. Click 'Reset All Filters' in the sidebar."))
    }

    total <- nrow(data)
    operated <- sum(data$OPERATED == "Yes", na.rm = TRUE)
    waiting <- sum(data$PATIENT_STATUS == "Waiting", na.rm = TRUE)
    operated_pct <- round(operated / total * 100, 1)

    top_cond <- data %>% count(`CONDITIONS(MEDICAL)`, sort = TRUE) %>% slice(1)
    top_hosp <- data %>% count(`Program Hospital`, sort = TRUE) %>% slice(1)
    med_dist <- round(median(data$`TRAVEL DISTANCE KM`, na.rm = TRUE), 1)
    med_time <- round(median(data$`TRAVEL DURATION HOURS`, na.rm = TRUE), 1)

    items <- list(
      tags$li(tags$strong("Volume & Surgical Throughput: "),
              sprintf("%d patients screened; %d operated (%.1f%%); %d cleared & waiting.",
                      total, operated, operated_pct, waiting)),
      tags$li(tags$strong("Primary Condition & Hub: "),
              sprintf("Top condition is %s (%d cases); highest volume hospital is %s (%d records).",
                      htmlEscape(top_cond$`CONDITIONS(MEDICAL)`[1]), top_cond$n[1],
                      htmlEscape(top_hosp$`Program Hospital`[1]), top_hosp$n[1])),
      tags$li(tags$strong("Geographic Travel Burden: "),
              sprintf("Median road distance is %.1f km with median travel duration of %.1f hours.",
                      med_dist, med_time))
    )

    if (context == "summary") {
      rec_text <- if (operated_pct < 50) {
        "Operative conversion is below 50%; prioritize surgical backlog clearance and follow-up for waiting patients."
      } else {
        "Operative conversion is strong; monitor regional waiting lists and outreach capacity."
      }
      items <- c(items, list(tags$li(tags$strong("Operational Recommendation: "), rec_text)))
    } else if (context == "age") {
      avg_age <- round(mean(data$AGE_YEARS, na.rm = TRUE), 1)
      ped_pct <- round(mean(data$AGE_YEARS < 18, na.rm = TRUE) * 100, 1)
      items <- c(items, list(tags$li(tags$strong("Age Profile: "),
                                     sprintf("Mean age is %.1f years; %.1f%% of patients are pediatric (<18 yrs).",
                                             avg_age, ped_pct))))
    } else if (context == "map") {
      top_dist <- data %>%
        group_by(DISTRICT, PROVINCE) %>%
        summarise(n = n(), avg_km = round(mean(`TRAVEL DISTANCE KM`, na.rm = TRUE), 1), .groups = "drop") %>%
        arrange(desc(n)) %>%
        slice(1)
      far_dist <- data %>%
        group_by(DISTRICT) %>%
        summarise(avg_km = round(mean(`TRAVEL DISTANCE KM`, na.rm = TRUE), 1), .groups = "drop") %>%
        arrange(desc(avg_km)) %>%
        slice(1)
      gps_pct <- round(mean(data$COORDINATE_SOURCE == "GPS Geopoint", na.rm = TRUE) * 100, 0)
      items <- c(items, list(
        tags$li(tags$strong("Highest Concentration District: "),
                sprintf("%s (%s Province) with %d patients (avg %.1f km travel).",
                        htmlEscape(top_dist$DISTRICT[1]), htmlEscape(top_dist$PROVINCE[1]),
                        top_dist$n[1], top_dist$avg_km[1])),
        tags$li(tags$strong("Longest Travel Corridor: "),
                sprintf("Patients from %s travel an average of %.1f km to their assigned hospital (%d%% direct GPS geopoints).",
                        htmlEscape(far_dist$DISTRICT[1]), far_dist$avg_km[1], gps_pct))
      ))
    }

    div(class = "insight-panel", tags$ul(items))
  }

  # Header dataset status pill
  output$header_dataset_badge <- renderUI({
    raw <- patient_data()
    if (is.null(raw)) {
      span(class = "osr-badge osr-badge-empty", icon("circle-info"), "No Data Loaded")
    } else {
      filt <- filtered_data()
      span(class = "osr-badge osr-badge-active",
           icon("check-circle"),
           sprintf("%d / %d Patients (%s)", nrow(filt), nrow(raw), active_source_label()))
    }
  })

  # ==========================================
  # DATA LOADING HANDLERS
  # ==========================================

  observeEvent(input$load_sample, {
    withProgress(message = "Generating Rwanda sample dataset...", value = 0, {
      incProgress(0.5, detail = "Assigning district geopoints & road distances...")
      data <- generate_sample_data(200)
      patient_data(data)
      active_source_label("Sample Geopoint Data")

      incProgress(0.4, detail = "Updating global filters...")
      sync_filter_choices(data)
      incProgress(0.1, detail = "Ready")
    })
    showNotification("Sample data (200 patients with GPS & travel metrics) loaded!", type = "message", duration = 3)
  })

  observeEvent(input$file_upload, {
    req(input$file_upload)
    withProgress(message = "Processing uploaded Excel workbook...", value = 0, {
      tryCatch({
        incProgress(0.4, detail = "Reading Excel rows...")
        raw_df <- readxl::read_excel(input$file_upload$datapath)
        validate(need(nrow(raw_df) > 0, "The uploaded Excel sheet contains zero rows."))

        incProgress(0.4, detail = "Normalizing schema & computing geopoints...")
        data <- normalize_uploaded_data(raw_df)
        patient_data(data)
        active_source_label(basename(input$file_upload$name))

        sync_filter_choices(data)
        incProgress(0.2, detail = "Ready")
        showNotification(
          sprintf("Loaded %d records from %s!", nrow(data), input$file_upload$name),
          type = "message", duration = 4
        )
      }, error = function(e) {
        showNotification(paste("Upload error:", e$message), type = "error", duration = 10)
      })
    })
  })

  observeEvent(input$reset_filters, {
    updateSelectizeInput(session, "filter_province", selected = character(0))
    updateSelectizeInput(session, "filter_hospital", selected = character(0))
    updateSelectizeInput(session, "filter_gender", selected = character(0))
    updateSelectizeInput(session, "filter_condition", selected = character(0))
    updateSelectizeInput(session, "filter_surgery", selected = character(0))
    showNotification("All filters reset.", type = "message", duration = 2)
  })

  # Data status card
  output$data_status_card <- renderUI({
    data <- patient_data()
    if (is.null(data)) {
      return(div(class = "insight-panel",
                 tags$strong("Status: Waiting for Data"),
                 tags$p(style = "margin-top:6px; margin-bottom:0;",
                        "Click 'Load Sample Data' on the left or upload an Operation Smile Excel workbook (.xlsx / .xls) to populate all charts and geopoint analytics.")))
    }

    dist_cov <- length(unique(data$DISTRICT[data$DISTRICT != "Unknown"]))
    hosp_cov <- length(unique(data$`Program Hospital`))
    mean_km <- round(mean(data$`TRAVEL DISTANCE KM`, na.rm = TRUE), 1)
    mean_hr <- round(mean(data$`TRAVEL DURATION HOURS`, na.rm = TRUE), 1)
    gps_n <- sum(data$COORDINATE_SOURCE == "GPS Geopoint", na.rm = TRUE)

    div(
      div(class = "status-grid",
          div(class = "status-metric-tile",
              div(class = "status-metric-label", "Total Records"),
              div(class = "status-metric-val", nrow(data))),
          div(class = "status-metric-tile",
              div(class = "status-metric-label", "Program Hospitals"),
              div(class = "status-metric-val", hosp_cov)),
          div(class = "status-metric-tile",
              div(class = "status-metric-label", "Districts Covered"),
              div(class = "status-metric-val", paste0(dist_cov, " / 30"))),
          div(class = "status-metric-tile",
              div(class = "status-metric-label", "Avg Distance / Time"),
              div(class = "status-metric-val", sprintf("%.1f km · %.1f h", mean_km, mean_hr)))
      ),
      tags$p(style = "margin-top:12px; margin-bottom:0; font-size:12.5px; color:#475569;",
             tags$strong("Source: "), htmlEscape(active_source_label()),
             sprintf(" | Direct GPS Geopoints: %d of %d (%d%%)",
                     gps_n, nrow(data), round(gps_n / nrow(data) * 100)))
    )
  })

  # ==========================================
  # SUMMARY KPI VALUE BOXES
  # ==========================================

  output$card_screened <- renderValueBox({
    data <- patient_data()
    if (is.null(data)) {
      return(valueBox("--", "Total Screened (Load Data)", icon = icon("users"), color = "navy"))
    }
    df <- filtered_data()
    valueBox(value = nrow(df), subtitle = "Total Screened Patients", icon = icon("users"), color = "navy")
  })

  output$card_operated <- renderValueBox({
    data <- patient_data()
    if (is.null(data)) {
      return(valueBox("--", "Operated Patients", icon = icon("check-circle"), color = "green"))
    }
    df <- filtered_data()
    op <- sum(df$OPERATED == "Yes", na.rm = TRUE)
    pct <- if (nrow(df) > 0) round(op / nrow(df) * 100, 1) else 0
    valueBox(value = op, subtitle = sprintf("Operated Patients (%.1f%%)", pct), icon = icon("check-circle"), color = "green")
  })

  output$card_waiting <- renderValueBox({
    data <- patient_data()
    if (is.null(data)) {
      return(valueBox("--", "Waiting for Surgery", icon = icon("clock"), color = "light-blue"))
    }
    df <- filtered_data()
    wait <- sum(df$PATIENT_STATUS == "Waiting", na.rm = TRUE)
    valueBox(value = wait, subtitle = "Cleared & Waiting for Surgery", icon = icon("clock"), color = "light-blue")
  })

  output$card_postponed <- renderValueBox({
    data <- patient_data()
    if (is.null(data)) {
      return(valueBox("--", "Postponed Cases", icon = icon("pause-circle"), color = "red"))
    }
    df <- filtered_data()
    post <- sum(df$`CLEARED FOR SURGERY` == "Postponed", na.rm = TRUE)
    valueBox(value = post, subtitle = "Postponed Cases", icon = icon("pause-circle"), color = "red")
  })

  # ==========================================
  # DETAILED TRAVEL INFO BOXES
  # ==========================================

  output$travel_mean <- renderInfoBox({
    validate(need(patient_data(), ""))
    df <- filtered_data()
    val <- if (nrow(df) > 0) sprintf("%.1f hrs", mean(df$`TRAVEL DURATION HOURS`, na.rm = TRUE)) else "0.0 hrs"
    infoBox("Mean Travel Time", val, "Average patient transit", icon = icon("clock"), color = "blue", fill = FALSE)
  })

  output$travel_median <- renderInfoBox({
    validate(need(patient_data(), ""))
    df <- filtered_data()
    val <- if (nrow(df) > 0) sprintf("%.1f hrs", median(df$`TRAVEL DURATION HOURS`, na.rm = TRUE)) else "0.0 hrs"
    infoBox("Median Travel Time", val, "50th percentile transit", icon = icon("stopwatch"), color = "teal", fill = FALSE)
  })

  output$travel_dist_mean <- renderInfoBox({
    validate(need(patient_data(), ""))
    df <- filtered_data()
    val <- if (nrow(df) > 0) sprintf("%.1f km", mean(df$`TRAVEL DISTANCE KM`, na.rm = TRUE)) else "0.0 km"
    infoBox("Mean Road Distance", val, "Patient to program hub", icon = icon("route"), color = "navy", fill = FALSE)
  })

  output$travel_dist_max <- renderInfoBox({
    validate(need(patient_data(), ""))
    df <- filtered_data()
    val <- if (nrow(df) > 0) sprintf("%.1f km", max(df$`TRAVEL DISTANCE KM`, na.rm = TRUE)) else "0.0 km"
    infoBox("Max Distance Travelled", val, "Furthest recorded outreach", icon = icon("mountain"), color = "red", fill = FALSE)
  })

  # ==========================================
  # SUMMARY & DETAILED PLOTLY CHARTS (UNIFIED COLORS & MARGINS)
  # ==========================================

  output$summary_gender_chart <- renderPlotly({
    validate(need(patient_data(), "Load sample data or upload an Excel file in 'Data Source'."))
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No records match the active filters."))

    gender_summary <- df %>% count(GENDER, name = "count")
    cols <- unname(GENDER_COLORS[gender_summary$GENDER])
    cols[is.na(cols)] <- "#64748B"

    plot_ly(gender_summary, labels = ~GENDER, values = ~count, type = "pie", hole = 0.45,
            marker = list(colors = cols, line = list(color = "#FFFFFF", width = 2)),
            textposition = "inside", textinfo = "label+percent",
            hovertemplate = "<b>Gender: %{label}</b><br>Patients: %{value} (%{percent})<extra></extra>") %>%
      layout(showlegend = TRUE,
             legend = list(orientation = "h", x = 0.25, y = -0.05),
             margin = list(l = 15, r = 15, t = 20, b = 35),
             font = list(family = "Inter, Segoe UI, sans-serif", color = "#1E293B"))
  })

  output$summary_surgery_chart <- renderPlotly({
    validate(need(patient_data(), "Load sample data or upload an Excel file in 'Data Source'."))
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No records match the active filters."))

    surgery_summary <- df %>% count(`CLEARED FOR SURGERY`, name = "count")
    cols <- unname(SURGERY_COLORS[surgery_summary$`CLEARED FOR SURGERY`])
    cols[is.na(cols)] <- "#64748B"

    plot_ly(surgery_summary, labels = ~`CLEARED FOR SURGERY`, values = ~count, type = "pie", hole = 0.45,
            marker = list(colors = cols, line = list(color = "#FFFFFF", width = 2)),
            textposition = "inside", textinfo = "label+percent",
            hovertemplate = "<b>Clearance: %{label}</b><br>Patients: %{value} (%{percent})<extra></extra>") %>%
      layout(showlegend = TRUE,
             legend = list(orientation = "h", x = 0.1, y = -0.05),
             margin = list(l = 15, r = 15, t = 20, b = 35),
             font = list(family = "Inter, Segoe UI, sans-serif", color = "#1E293B"))
  })

  output$summary_conditions_chart <- renderPlotly({
    validate(need(patient_data(), "Load sample data or upload an Excel file in 'Data Source'."))
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No records match the active filters."))

    cond_summary <- df %>% count(`CONDITIONS(MEDICAL)`, name = "count") %>% arrange(desc(count))

    plot_ly(cond_summary, x = ~reorder(`CONDITIONS(MEDICAL)`, -count), y = ~count, type = "bar",
            marker = list(color = OSR_COLORS$navy),
            text = ~count, textposition = "outside",
            hovertemplate = "<b>%{x}</b><br>Patients: %{y}<extra></extra>") %>%
      layout(xaxis = list(title = "", tickangle = -22),
             yaxis = list(title = "Patients", range = c(0, max(cond_summary$count) * 1.18)),
             margin = list(l = 50, r = 15, t = 25, b = 75),
             font = list(family = "Inter, Segoe UI, sans-serif", color = "#1E293B"))
  })

  output$dash_gender_pie <- renderPlotly({
    validate(need(patient_data(), "Load data in 'Data Source' to display charts."))
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No records match the active filters."))

    gender_data <- df %>% count(GENDER, name = "count")
    cols <- unname(GENDER_COLORS[gender_data$GENDER])
    cols[is.na(cols)] <- "#64748B"

    plot_ly(gender_data, labels = ~GENDER, values = ~count, type = "pie", hole = 0.4,
            marker = list(colors = cols, line = list(color = "#FFFFFF", width = 2)),
            textposition = "inside", textinfo = "label+value+percent") %>%
      layout(showlegend = TRUE, margin = list(l = 20, r = 40, t = 20, b = 20),
             font = list(family = "Inter, Segoe UI, sans-serif", color = "#1E293B"))
  })

  output$dash_surgery_gender <- renderPlotly({
    validate(need(patient_data(), "Load data in 'Data Source' to display charts."))
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No records match the active filters."))

    surgery_gender <- df %>% count(GENDER, `CLEARED FOR SURGERY`, name = "count")

    plot_ly(surgery_gender, x = ~`CLEARED FOR SURGERY`, y = ~count, color = ~GENDER,
            colors = GENDER_COLORS, type = "bar") %>%
      layout(barmode = "group",
             xaxis = list(title = "Surgery Clearance Status"),
             yaxis = list(title = "Number of Patients"),
             margin = list(l = 55, r = 20, t = 25, b = 55),
             font = list(family = "Inter, Segoe UI, sans-serif", color = "#1E293B"))
  })

  output$dash_conditions_bar <- renderPlotly({
    validate(need(patient_data(), "Load data in 'Data Source' to display charts."))
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No records match the active filters."))

    cond_data <- df %>% count(`CONDITIONS(MEDICAL)`, name = "count") %>% arrange(count)

    plot_ly(cond_data, x = ~count, y = ~factor(`CONDITIONS(MEDICAL)`, levels = `CONDITIONS(MEDICAL)`),
            type = "bar", orientation = "h", marker = list(color = OSR_COLORS$blue),
            text = ~count, textposition = "outside") %>%
      layout(xaxis = list(title = "Number of Patients", range = c(0, max(cond_data$count) * 1.15)),
             yaxis = list(title = ""),
             margin = list(l = 120, r = 30, t = 20, b = 50),
             font = list(family = "Inter, Segoe UI, sans-serif", color = "#1E293B"))
  })

  output$dash_conditions_surgery <- renderPlotly({
    validate(need(patient_data(), "Load data in 'Data Source' to display charts."))
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No records match the active filters."))

    cond_surg <- df %>% count(`CONDITIONS(MEDICAL)`, `CLEARED FOR SURGERY`, name = "count")

    plot_ly(cond_surg, x = ~`CONDITIONS(MEDICAL)`, y = ~count, color = ~`CLEARED FOR SURGERY`,
            colors = SURGERY_COLORS, type = "bar") %>%
      layout(barmode = "stack",
             xaxis = list(title = "", tickangle = -20),
             yaxis = list(title = "Number of Patients"),
             margin = list(l = 55, r = 20, t = 25, b = 75),
             font = list(family = "Inter, Segoe UI, sans-serif", color = "#1E293B"))
  })

  output$dash_hospital_bar <- renderPlotly({
    validate(need(patient_data(), "Load data in 'Data Source' to display charts."))
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No records match the active filters."))

    hosp_data <- df %>% count(`Program Hospital`, name = "count") %>% arrange(desc(count))

    plot_ly(hosp_data, x = ~reorder(`Program Hospital`, -count), y = ~count, type = "bar",
            marker = list(color = OSR_COLORS$amber),
            text = ~count, textposition = "outside") %>%
      layout(xaxis = list(title = "", tickangle = -18),
             yaxis = list(title = "Number of Patients", range = c(0, max(hosp_data$count) * 1.16)),
             margin = list(l = 55, r = 20, t = 25, b = 65),
             font = list(family = "Inter, Segoe UI, sans-serif", color = "#1E293B"))
  })

  output$dash_province_bar <- renderPlotly({
    validate(need(patient_data(), "Load data in 'Data Source' to display charts."))
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No records match the active filters."))

    prov_data <- df %>% count(PROVINCE, name = "count") %>% arrange(desc(count))

    plot_ly(prov_data, x = ~reorder(PROVINCE, -count), y = ~count, type = "bar",
            marker = list(color = OSR_COLORS$teal),
            text = ~count, textposition = "outside") %>%
      layout(xaxis = list(title = ""),
             yaxis = list(title = "Number of Patients", range = c(0, max(prov_data$count) * 1.16)),
             margin = list(l = 55, r = 20, t = 25, b = 55),
             font = list(family = "Inter, Segoe UI, sans-serif", color = "#1E293B"))
  })

  # ==========================================
  # AGE ANALYSIS CHARTS
  # ==========================================

  AGE_ORDER_DETAILED <- c("0-2 months", "3-11 months", "1 year", "2-4 years",
                          "5-11 years", "12-18 years", "19-26 years", ">26 years")
  AGE_ORDER_5YEAR <- c("0-4 years", "5-9 years", "10-14 years", "15-19 years",
                       "20-24 years", "25-29 years", "30-34 years", "35-39 years", "40+ years")

  build_age_bar <- function(df, col_name, levels_vec, bar_color, y_title) {
    counts <- df %>%
      filter(.data[[col_name]] %in% levels_vec) %>%
      count(.data[[col_name]], name = "count")
    names(counts)[1] <- "group"

    full_df <- data.frame(group = factor(levels_vec, levels = levels_vec), stringsAsFactors = FALSE) %>%
      left_join(counts, by = "group") %>%
      mutate(count = ifelse(is.na(count), 0L, count))

    max_y <- max(full_df$count, 1)
    plot_ly(full_df, x = ~group, y = ~count, type = "bar",
            marker = list(color = bar_color),
            text = ~count, textposition = "outside",
            hovertemplate = "<b>%{x}</b><br>Patients: %{y}<extra></extra>") %>%
      layout(xaxis = list(title = "", tickangle = -30),
             yaxis = list(title = y_title, range = c(0, max_y * 1.18)),
             margin = list(l = 55, r = 20, t = 30, b = 85),
             font = list(family = "Inter, Segoe UI, sans-serif", color = "#1E293B"))
  }

  output$age_screened_detailed <- renderPlotly({
    validate(need(patient_data(), "Load data in 'Data Source' to display age charts."))
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No records match the active filters."))
    build_age_bar(df, "AGE_GROUP_DETAILED", AGE_ORDER_DETAILED, OSR_COLORS$navy, "Screened Patients")
  })

  output$age_screened_5year <- renderPlotly({
    validate(need(patient_data(), "Load data in 'Data Source' to display age charts."))
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No records match the active filters."))
    build_age_bar(df, "AGE_GROUP_5YEAR", AGE_ORDER_5YEAR, OSR_COLORS$blue, "Screened Patients")
  })

  output$age_operated_detailed <- renderPlotly({
    validate(need(patient_data(), "Load data in 'Data Source' to display age charts."))
    df <- filtered_data() %>% filter(OPERATED == "Yes")
    validate(need(nrow(df) > 0, "No operated patients match the active filters."))
    build_age_bar(df, "AGE_GROUP_DETAILED", AGE_ORDER_DETAILED, OSR_COLORS$emerald, "Operated Patients")
  })

  output$age_operated_5year <- renderPlotly({
    validate(need(patient_data(), "Load data in 'Data Source' to display age charts."))
    df <- filtered_data() %>% filter(OPERATED == "Yes")
    validate(need(nrow(df) > 0, "No operated patients match the active filters."))
    build_age_bar(df, "AGE_GROUP_5YEAR", AGE_ORDER_5YEAR, OSR_COLORS$amber, "Operated Patients")
  })

  output$age_comparison_chart <- renderPlotly({
    validate(need(patient_data(), "Load data in 'Data Source' to display comparison chart."))
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No records match the active filters."))

    all_s <- df %>% filter(AGE_GROUP_DETAILED %in% AGE_ORDER_DETAILED) %>% count(AGE_GROUP_DETAILED, name = "Screened")
    op_s  <- df %>% filter(OPERATED == "Yes", AGE_GROUP_DETAILED %in% AGE_ORDER_DETAILED) %>% count(AGE_GROUP_DETAILED, name = "Operated")

    comp <- data.frame(AGE_GROUP_DETAILED = factor(AGE_ORDER_DETAILED, levels = AGE_ORDER_DETAILED), stringsAsFactors = FALSE) %>%
      left_join(all_s, by = "AGE_GROUP_DETAILED") %>%
      left_join(op_s, by = "AGE_GROUP_DETAILED") %>%
      mutate(
        Screened = ifelse(is.na(Screened), 0L, Screened),
        Operated = ifelse(is.na(Operated), 0L, Operated)
      )

    plot_ly(comp) %>%
      add_trace(x = ~AGE_GROUP_DETAILED, y = ~Screened, type = "bar", name = "All Screened",
                marker = list(color = OSR_COLORS$navy)) %>%
      add_trace(x = ~AGE_GROUP_DETAILED, y = ~Operated, type = "bar", name = "Operated",
                marker = list(color = OSR_COLORS$emerald)) %>%
      layout(barmode = "group",
             xaxis = list(title = "Age Group", tickangle = -20),
             yaxis = list(title = "Number of Patients"),
             legend = list(orientation = "h", x = 0.35, y = 1.08),
             margin = list(l = 55, r = 20, t = 35, b = 80),
             font = list(family = "Inter, Segoe UI, sans-serif", color = "#1E293B"))
  })

  # ==========================================
  # GEOGRAPHIC & GEOPOINT R GRAPHS (GGPLOT2)
  # ==========================================

  map_region_stats <- reactive({
    df <- filtered_data()
    req(df)

    if (input$map_level == "province") {
      df %>%
        group_by(PROVINCE) %>%
        summarise(
          total = n(),
          operated = sum(OPERATED == "Yes", na.rm = TRUE),
          waiting = sum(PATIENT_STATUS == "Waiting", na.rm = TRUE),
          postponed = sum(`CLEARED FOR SURGERY` == "Postponed", na.rm = TRUE),
          clearance_rate = round(sum(`CLEARED FOR SURGERY` == "Yes", na.rm = TRUE) / n() * 100, 1),
          mean_distance_km = round(mean(`TRAVEL DISTANCE KM`, na.rm = TRUE), 1),
          mean_time_hrs = round(mean(`TRAVEL DURATION HOURS`, na.rm = TRUE), 1),
          .groups = "drop"
        )
    } else {
      df %>%
        group_by(PROVINCE, DISTRICT) %>%
        summarise(
          total = n(),
          operated = sum(OPERATED == "Yes", na.rm = TRUE),
          waiting = sum(PATIENT_STATUS == "Waiting", na.rm = TRUE),
          postponed = sum(`CLEARED FOR SURGERY` == "Postponed", na.rm = TRUE),
          clearance_rate = round(sum(`CLEARED FOR SURGERY` == "Yes", na.rm = TRUE) / n() * 100, 1),
          mean_distance_km = round(mean(`TRAVEL DISTANCE KM`, na.rm = TRUE), 1),
          mean_time_hrs = round(mean(`TRAVEL DURATION HOURS`, na.rm = TRUE), 1),
          .groups = "drop"
        )
    }
  })

  observeEvent(input$refresh_map, {
    updateSelectInput(session, "map_metric", selected = "total")
    updateSelectInput(session, "map_level", selected = "district")
    updateCheckboxInput(session, "geo_show_points", value = TRUE)
    updateCheckboxInput(session, "geo_show_flows", value = TRUE)
    updateCheckboxInput(session, "geo_show_labels", value = TRUE)
    showNotification("Geographic view options reset to defaults.", type = "message", duration = 2)
  })

  # Geographic KPI InfoBoxes
  output$geo_kpi_districts <- renderInfoBox({
    validate(need(patient_data(), ""))
    df <- filtered_data()
    n_dist <- length(unique(df$DISTRICT[df$DISTRICT != "Unknown"]))
    infoBox("Districts Reached", paste0(n_dist, " / 30"), "Active administrative units",
            icon = icon("map"), color = "navy", fill = FALSE)
  })

  output$geo_kpi_mean_dist <- renderInfoBox({
    validate(need(patient_data(), ""))
    df <- filtered_data()
    val <- if (nrow(df) > 0) sprintf("%.1f km", mean(df$`TRAVEL DISTANCE KM`, na.rm = TRUE)) else "0.0 km"
    infoBox("Mean Distance Travelled", val, "Geodesic x Rwanda road factor",
            icon = icon("route"), color = "blue", fill = FALSE)
  })

  output$geo_kpi_mean_time <- renderInfoBox({
    validate(need(patient_data(), ""))
    df <- filtered_data()
    val <- if (nrow(df) > 0) sprintf("%.1f hrs", median(df$`TRAVEL DURATION HOURS`, na.rm = TRUE)) else "0.0 hrs"
    infoBox("Median Time Travelled", val, "One-way patient transit",
            icon = icon("clock"), color = "teal", fill = FALSE)
  })

  output$geo_kpi_max_dist <- renderInfoBox({
    validate(need(patient_data(), ""))
    df <- filtered_data()
    val <- if (nrow(df) > 0) sprintf("%.1f km", max(df$`TRAVEL DISTANCE KM`, na.rm = TRUE)) else "0.0 km"
    infoBox("Longest Catchment Trip", val, "Maximum recorded road distance",
            icon = icon("location-arrow"), color = "red", fill = FALSE)
  })

  # Reusable ggplot2 builder for Rwanda Spatial Map (used by UI and PNG export)
  build_rwanda_geopoint_map <- function() {
    df <- filtered_data()
    stats <- map_region_stats()
    metric <- input$map_metric
    if (!(metric %in% names(stats))) metric <- "total"

    metric_titles <- c(
      total = "Total Screened Patients",
      operated = "Operated Patients",
      waiting = "Waiting Patients",
      postponed = "Postponed Patients",
      clearance_rate = "Clearance Rate (%)",
      mean_distance_km = "Mean Travel Distance (km)",
      mean_time_hrs = "Mean Travel Time (hrs)"
    )
    metric_title <- metric_titles[[metric]]

    # Build polygon dataframe merged with selected metric
    if (input$map_level == "province" && !is.null(geo_ref$provinces_poly)) {
      poly_df <- geo_ref$provinces_poly %>%
        left_join(stats, by = "PROVINCE")
      label_df <- geo_ref$district_centroids %>%
        group_by(PROVINCE) %>%
        summarise(lat = mean(CENTROID_LAT), lng = mean(CENTROID_LNG), .groups = "drop") %>%
        left_join(stats, by = "PROVINCE") %>%
        mutate(REGION_LABEL = PROVINCE)
    } else {
      poly_df <- geo_ref$districts_poly %>%
        left_join(stats %>% select(-PROVINCE), by = "DISTRICT")
      label_df <- geo_ref$district_centroids %>%
        select(DISTRICT, PROVINCE, lat = CENTROID_LAT, lng = CENTROID_LNG) %>%
        left_join(stats %>% select(-PROVINCE), by = "DISTRICT") %>%
        mutate(REGION_LABEL = DISTRICT)
    }

    poly_df$fill_val <- poly_df[[metric]]

    # Base choropleth layer
    p <- ggplot() +
      geom_polygon(
        data = poly_df,
        aes(x = long, y = lat, group = group, fill = fill_val),
        color = "#94A3B8", linewidth = 0.35
      )

    # Bold province boundary overlay for geographic clarity
    if (!is.null(geo_ref$provinces_poly)) {
      p <- p + geom_polygon(
        data = geo_ref$provinces_poly,
        aes(x = long, y = lat, group = group),
        fill = NA, color = "#334155", linewidth = 0.65
      )
    }

    # Color scale adapted to selected metric
    if (metric == "clearance_rate") {
      p <- p + scale_fill_gradientn(
        name = metric_title,
        colors = c("#FEE2E2", "#FDE68A", "#6EE7B7", "#059669"),
        limits = c(0, 100),
        na.value = "#F1F5F9"
      )
    } else if (metric %in% c("mean_distance_km", "mean_time_hrs")) {
      p <- p + scale_fill_gradientn(
        name = metric_title,
        colors = c("#EFF6FF", "#93C5FD", "#F59E0B", "#B91C1C"),
        na.value = "#F1F5F9"
      )
    } else {
      p <- p + scale_fill_gradientn(
        name = metric_title,
        colors = c("#EFF6FF", "#93C5FD", "#2563EB", "#1E3A8A"),
        na.value = "#F1F5F9"
      )
    }

    # Optional patient-to-hospital catchment vectors
    if (isTRUE(input$geo_show_flows)) {
      p <- p + geom_segment(
        data = df,
        aes(x = LONGITUDE, y = LATITUDE, xend = HOSPITAL_LNG, yend = HOSPITAL_LAT),
        color = "#0284C7", alpha = 0.22, linewidth = 0.4
      )
    }

    # Optional patient geopoints colored by surgical outcome
    if (isTRUE(input$geo_show_points)) {
      p <- p + geom_point(
        data = df,
        aes(x = LONGITUDE, y = LATITUDE, color = PATIENT_STATUS),
        size = 2.2, alpha = 0.85
      ) +
        scale_color_manual(
          name = "Patient Status",
          values = STATUS_OUTCOME_COLORS,
          drop = FALSE
        )
    }

    # Always highlight active Program Hospital Hubs
    active_hubs <- df %>%
      group_by(`Program Hospital`, HOSPITAL_LAT, HOSPITAL_LNG) %>%
      summarise(n_patients = n(), .groups = "drop")

    p <- p +
      geom_point(
        data = active_hubs,
        aes(x = HOSPITAL_LNG, y = HOSPITAL_LAT),
        shape = 23, size = 4.4, fill = "#DC2626", color = "#FFFFFF", stroke = 1.1
      ) +
      geom_label(
        data = active_hubs,
        aes(x = HOSPITAL_LNG, y = HOSPITAL_LAT,
            label = paste0(`Program Hospital`, " (", n_patients, ")")),
        size = 3.1, fontface = "bold", color = "#0F172A",
        fill = alpha("#FFFFFF", 0.88), label.padding = unit(0.18, "lines"),
        nudge_y = 0.065, show.legend = FALSE
      )

    # Optional region centroid labels
    if (isTRUE(input$geo_show_labels)) {
      lbl_sub <- label_df %>% filter(!is.na(total) & total > 0)
      if (nrow(lbl_sub) > 0) {
        p <- p + geom_text(
          data = lbl_sub,
          aes(x = lng, y = lat, label = REGION_LABEL),
          size = 2.8, color = "#1E293B", fontface = "bold",
          alpha = 0.85, check_overlap = TRUE
        )
      }
    }

    p +
      coord_quickmap(xlim = c(28.82, 30.92), ylim = c(-2.86, -1.03)) +
      labs(
        title = sprintf("Rwanda Geopoint Distribution — %s", metric_title),
        subtitle = sprintf(
          "%d patients across %d districts | Red diamonds = Program Hospital Hubs | Mean trip: %.1f km (%.1f hrs)",
          nrow(df), length(unique(df$DISTRICT[df$DISTRICT != "Unknown"])),
          mean(df$`TRAVEL DISTANCE KM`, na.rm = TRUE),
          mean(df$`TRAVEL DURATION HOURS`, na.rm = TRUE)
        ),
        x = "Longitude (°E)",
        y = "Latitude (°S)",
        caption = "Boundaries: Rwanda Administrative Shapefiles (RWA_adm1/adm2) | Pure R ggplot2"
      ) +
      theme_osr(12) +
      theme(
        legend.position = "right",
        legend.box = "vertical"
      )
  }

  # Graph 1: Rwanda Spatial Map (ggplot2)
  output$geo_rwanda_map <- renderPlot({
    validate(need(patient_data(), "No data loaded yet. Go to 'Data Source' to load sample geopoint data or upload an Excel file."))
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No records match the active filters."))
    build_rwanda_geopoint_map()
  }, res = 110)

  # PNG Download Handler for the R Spatial Map
  output$download_geo_map <- downloadHandler(
    filename = function() {
      paste0("OSR_Rwanda_Geopoint_Map_", Sys.Date(), ".png")
    },
    content = function(file) {
      req(patient_data())
      p <- build_rwanda_geopoint_map()
      ggplot2::ggsave(filename = file, plot = p, width = 10, height = 7.5, dpi = 300, bg = "#FFFFFF")
    }
  )

  # Graph 2: 2D Spatial Density & Hotspot Contour (ggplot2)
  output$geo_density_plot <- renderPlot({
    validate(need(patient_data(), "Load data in 'Data Source' to analyze geopoint clustering."))
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No records match the active filters."))

    p <- ggplot()

    if (!is.null(geo_ref$districts_poly)) {
      p <- p + geom_polygon(
        data = geo_ref$districts_poly,
        aes(x = long, y = lat, group = group),
        fill = "#F8FAFC", color = "#CBD5E1", linewidth = 0.3
      )
    }

    has_variance <- nrow(df) >= 8 &&
      stats::sd(df$LONGITUDE, na.rm = TRUE) > 1e-4 &&
      stats::sd(df$LATITUDE, na.rm = TRUE) > 1e-4

    if (has_variance) {
      p <- p +
        stat_density_2d(
          data = df,
          aes(x = LONGITUDE, y = LATITUDE, fill = after_stat(level)),
          geom = "polygon", alpha = 0.55, bins = 8
        ) +
        scale_fill_gradient(
          name = "Density Level",
          low = "#DBEAFE", high = "#1E3A8A"
        )
    }

    active_hubs <- df %>%
      group_by(`Program Hospital`, HOSPITAL_LAT, HOSPITAL_LNG) %>%
      summarise(n = n(), .groups = "drop")

    p +
      geom_point(
        data = df,
        aes(x = LONGITUDE, y = LATITUDE),
        color = "#0F172A", fill = "#38BDF8", shape = 21, size = 2.0, alpha = 0.75
      ) +
      geom_point(
        data = active_hubs,
        aes(x = HOSPITAL_LNG, y = HOSPITAL_LAT),
        shape = 23, size = 4, fill = "#DC2626", color = "#FFFFFF", stroke = 1
      ) +
      coord_quickmap(xlim = c(28.82, 30.92), ylim = c(-2.86, -1.03)) +
      labs(
        title = "Patient Geopoint Density Hotspots",
        subtitle = if (has_variance) {
          "2D Kernel Density contours highlight high-demand geographic clusters"
        } else {
          "Filtered sample size too small for density contours; showing exact coordinates"
        },
        x = "Longitude (°E)",
        y = "Latitude (°S)"
      ) +
      theme_osr(12) +
      theme(legend.position = "bottom")
  }, res = 110)

  # Graph 3: Distance Travelled (km) vs Time Travelled (hours) (ggplot2)
  output$geo_distance_time_plot <- renderPlot({
    validate(need(patient_data(), "Load data in 'Data Source' to inspect distance vs. travel time."))
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No records match the active filters."))

    can_fit <- nrow(df) >= 3 &&
      stats::sd(df$`TRAVEL DISTANCE KM`, na.rm = TRUE) > 0 &&
      stats::sd(df$`TRAVEL DURATION HOURS`, na.rm = TRUE) > 0

    corr_label <- if (can_fit) {
      r_val <- stats::cor(df$`TRAVEL DISTANCE KM`, df$`TRAVEL DURATION HOURS`, use = "complete.obs")
      sprintf("Linear Trend | Pearson r = %.2f (R² = %.2f) | Mean Speed = %.1f km/h",
              r_val, r_val^2, mean(df$AVG_SPEED_KMH, na.rm = TRUE))
    } else {
      "Insufficient variance for linear regression fit"
    }

    p <- ggplot(df, aes(x = `TRAVEL DISTANCE KM`, y = `TRAVEL DURATION HOURS`, color = `Program Hospital`)) +
      geom_point(size = 2.6, alpha = 0.8)

    if (can_fit) {
      p <- p + geom_smooth(
        aes(group = 1), method = "lm", formula = y ~ x,
        se = TRUE, color = "#0F172A", fill = "#CBD5E1", linetype = "dashed", linewidth = 0.9
      )
    }

    p +
      scale_color_brewer(palette = "Dark2", name = "Program Hospital") +
      labs(
        title = "Distance Travelled vs. Time Travelled",
        subtitle = corr_label,
        x = "Estimated Road Distance Travelled (km)",
        y = "Travel Duration (hours)"
      ) +
      theme_osr(12) +
      theme(legend.position = "bottom")
  }, res = 110)

  # Graph 4: Travel Distance Distribution by Province (Boxplot + Geopoint Jitter)
  output$geo_travel_boxplot <- renderPlot({
    validate(need(patient_data(), "Load data in 'Data Source' to inspect regional travel burden."))
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No records match the active filters."))

    med_global <- median(df$`TRAVEL DISTANCE KM`, na.rm = TRUE)

    prov_medians <- df %>%
      group_by(PROVINCE) %>%
      summarise(med_km = median(`TRAVEL DISTANCE KM`, na.rm = TRUE), n = n(), .groups = "drop")

    ggplot(df, aes(x = reorder(PROVINCE, `TRAVEL DISTANCE KM`, FUN = median), y = `TRAVEL DISTANCE KM`, fill = PROVINCE)) +
      geom_boxplot(alpha = 0.72, outlier.shape = NA, width = 0.55, color = "#1E293B") +
      geom_jitter(width = 0.16, size = 1.9, alpha = 0.55, color = "#0F172A") +
      geom_hline(yintercept = med_global, linetype = "dashed", color = "#DC2626", linewidth = 0.8) +
      geom_text(
        data = prov_medians,
        aes(x = PROVINCE, y = med_km, label = sprintf("%.1f km", med_km)),
        hjust = -0.2, vjust = -0.6, size = 3.3, fontface = "bold", color = "#0F172A",
        inherit.aes = FALSE
      ) +
      coord_flip() +
      scale_fill_brewer(palette = "Set2", guide = "none") +
      scale_y_continuous(expand = expansion(mult = c(0.05, 0.16))) +
      labs(
        title = "Travel Distance Burden by Province",
        subtitle = sprintf("Dashed red line = National Median (%.1f km) | Points = individual patient trips", med_global),
        x = NULL,
        y = "Estimated Road Distance Travelled (km)"
      ) +
      theme_osr(12)
  }, res = 110)

  # Graph 5: Patients by Province (R ggplot2 Grouped Bar)
  output$map_province_chart <- renderPlot({
    validate(need(patient_data(), "Load data in 'Data Source' to view provincial breakdown."))
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No records match the active filters."))

    prov_long <- df %>%
      group_by(PROVINCE) %>%
      summarise(
        Total = n(),
        Operated = sum(OPERATED == "Yes", na.rm = TRUE),
        Waiting = sum(PATIENT_STATUS == "Waiting", na.rm = TRUE),
        .groups = "drop"
      ) %>%
      arrange(desc(Total))

    prov_order <- prov_long$PROVINCE
    plot_df <- rbind(
      data.frame(PROVINCE = prov_long$PROVINCE, Metric = "Total Screened", Count = prov_long$Total),
      data.frame(PROVINCE = prov_long$PROVINCE, Metric = "Operated", Count = prov_long$Operated),
      data.frame(PROVINCE = prov_long$PROVINCE, Metric = "Waiting", Count = prov_long$Waiting)
    )
    plot_df$PROVINCE <- factor(plot_df$PROVINCE, levels = prov_order)
    plot_df$Metric <- factor(plot_df$Metric, levels = c("Total Screened", "Operated", "Waiting"))

    ggplot(plot_df, aes(x = PROVINCE, y = Count, fill = Metric)) +
      geom_col(position = position_dodge(width = 0.78), width = 0.72) +
      geom_text(
        aes(label = Count),
        position = position_dodge(width = 0.78),
        vjust = -0.45, size = 3.4, fontface = "bold", color = "#1E293B"
      ) +
      scale_fill_manual(values = c(
        "Total Screened" = OSR_COLORS$navy,
        "Operated" = OSR_COLORS$emerald,
        "Waiting" = OSR_COLORS$sky
      )) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.16))) +
      labs(
        title = "Patient Volume & Surgical Progress by Province",
        x = NULL,
        y = "Number of Patients",
        fill = "Metric"
      ) +
      theme_osr(12) +
      theme(legend.position = "bottom")
  }, res = 110)

  # Graph 6: Top 10 Districts by Patient Volume & Avg Distance (R ggplot2 Horizontal Bar)
  output$map_district_chart <- renderPlot({
    validate(need(patient_data(), "Load data in 'Data Source' to view top districts."))
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No records match the active filters."))

    dist_summary <- df %>%
      group_by(DISTRICT, PROVINCE) %>%
      summarise(
        count = n(),
        mean_km = round(mean(`TRAVEL DISTANCE KM`, na.rm = TRUE), 1),
        .groups = "drop"
      ) %>%
      arrange(desc(count), desc(mean_km)) %>%
      head(10)

    ggplot(dist_summary, aes(x = reorder(paste0(DISTRICT, " (", PROVINCE, ")"), count), y = count, fill = mean_km)) +
      geom_col(width = 0.7) +
      geom_text(
        aes(label = sprintf("%d pts · %.1f km avg", count, mean_km)),
        hjust = -0.08, size = 3.3, fontface = "bold", color = "#1E293B"
      ) +
      coord_flip() +
      scale_fill_gradient(name = "Mean Distance (km)", low = "#0EA5E9", high = "#1E3A8A") +
      scale_y_continuous(expand = expansion(mult = c(0, 0.34))) +
      labs(
        title = "Top 10 Districts by Patient Volume & Mean Travel Distance",
        x = NULL,
        y = "Number of Patients"
      ) +
      theme_osr(12) +
      theme(legend.position = "bottom")
  }, res = 110)

  # Regional Summary Table (DT)
  output$top_regions_table <- renderDT({
    validate(need(patient_data(), "Load data in 'Data Source' to view regional statistics."))
    stats <- map_region_stats()
    validate(need(nrow(stats) > 0, "No geographic records match the active filters."))

    if (input$map_level == "province") {
      tbl <- stats %>%
        arrange(desc(total)) %>%
        select(
          Province = PROVINCE,
          Patients = total,
          Operated = operated,
          Waiting = waiting,
          `Clearance (%)` = clearance_rate,
          `Avg Dist (km)` = mean_distance_km,
          `Avg Time (hrs)` = mean_time_hrs
        ) %>%
        as.data.frame()
    } else {
      tbl <- stats %>%
        arrange(desc(total)) %>%
        select(
          District = DISTRICT,
          Province = PROVINCE,
          Patients = total,
          Operated = operated,
          Waiting = waiting,
          `Clearance (%)` = clearance_rate,
          `Avg Dist (km)` = mean_distance_km,
          `Avg Time (hrs)` = mean_time_hrs
        ) %>%
        as.data.frame()
    }

    DT::datatable(
      tbl,
      options = list(pageLength = 10, scrollX = TRUE, dom = "tip"),
      rownames = FALSE,
      class = "cell-border stripe hover",
      escape = TRUE
    )
  })

  # ==========================================
  # DATA TABLE (SINGLE CONSOLIDATED SERVER-SIDE RENDERER)
  # ==========================================

  output$data_table <- DT::renderDT({
    validate(need(patient_data(), "No data loaded yet. Go to 'Data Source' to load sample data or upload an Excel file."))
    df <- filtered_data()
    validate(need(nrow(df) > 0, "No records match the active filters."))

    display_data <- df %>%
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
        LATITUDE,
        LONGITUDE,
        `Distance (km)` = `TRAVEL DISTANCE KM`,
        `Travel Time (hrs)` = `TRAVEL DURATION HOURS`
      ) %>%
      dplyr::mutate(
        `AGE (Years)` = round(`AGE (Years)`, 1),
        LATITUDE = round(LATITUDE, 4),
        LONGITUDE = round(LONGITUDE, 4)
      ) %>%
      as.data.frame()

    DT::datatable(
      display_data,
      options = list(
        pageLength = 25,
        scrollX = TRUE,
        dom = "Bfrtip",
        buttons = c("copy", "csv", "excel"),
        searchHighlight = TRUE,
        columnDefs = list(
          list(className = "dt-center", targets = c(2, 3, 7, 8, 11, 12, 13, 14))
        )
      ),
      filter = "top",
      rownames = FALSE,
      class = "cell-border stripe hover",
      extensions = "Buttons",
      escape = TRUE
    )
  }, server = TRUE)

  output$download_data <- downloadHandler(
    filename = function() {
      paste0("OSR_health_geopoint_data_", Sys.Date(), ".csv")
    },
    content = function(file) {
      req(filtered_data())
      write.csv(filtered_data(), file, row.names = FALSE)
    }
  )

  # ==========================================
  # PER-TAB INSIGHTS OUTPUTS
  # ==========================================

  output$insights_summary   <- renderUI({ render_insights_html(if (is.null(patient_data())) NULL else filtered_data(), "summary") })
  output$insights_dashboard <- renderUI({ render_insights_html(if (is.null(patient_data())) NULL else filtered_data(), "general") })
  output$insights_age       <- renderUI({ render_insights_html(if (is.null(patient_data())) NULL else filtered_data(), "age") })
  output$insights_map       <- renderUI({ render_insights_html(if (is.null(patient_data())) NULL else filtered_data(), "map") })
  output$insights_data      <- renderUI({ render_insights_html(if (is.null(patient_data())) NULL else filtered_data(), "general") })
}

# ==========================================
# RUN APPLICATION
# ==========================================

shinyApp(ui = ui, server = server)
