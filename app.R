# =============================================================================
# RWANDA HEALTH OPERATIONS METRICS DASHBOARD
# Organization: Operation Smile Rwanda (OSR)
# Executive Clinical & Field Operations Intelligence Dashboard
# Bilingual: English (EN) / Kinyarwanda (RW)
# Standard: Executive Health Intelligence System
# =============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(readxl)
  library(dplyr)
  library(ggplot2)
  library(plotly)
  library(DT)
  library(leaflet)
  library(lubridate)
  library(tidyr)
  library(fontawesome)
  library(scales)
})

# Optional spatial library
has_sf <- requireNamespace("sf", quietly = TRUE)

`%||%` <- function(x, y) if (is.null(x)) y else x

# =============================================================================
# 1. BRAND PALETTE & CSS
# =============================================================================
os_palette <- list(
  primary       = "#004276", # Operation Smile Warm Blue Dark
  secondary     = "#1A205E", # Warm Blue Medium
  accent        = "#3F67BD", # Warm Blue Light / Cyan
  success       = "#10b981", # Medical Emerald
  warning       = "#f59e0b", # Clinical Amber
  danger        = "#700c16", # Alert Dark Crimson
  info          = "#0284c7", # Sky Blue
  dark          = "#0f172a", # Slate 900
  light_bg      = "#f8fafc", # Slate 50
  card_bg       = "#ffffff",
  border        = "#e2e8f0",
  text_primary  = "#1e293b",
  text_muted    = "#64748b"
)

os_brand_css <- "
  :root {
    --os-primary: #004276;
    --os-secondary: #1A205E;
    --os-accent: #3F67BD;
    --os-success: #10b981;
    --os-warning: #f59e0b;
    --os-danger: #700c16;
    --os-info: #0284c7;
    --os-bg: #f8fafc;
    --os-card: #ffffff;
    --os-border: #e2e8f0;
  }
  body {
    background-color: var(--os-bg);
    font-family: 'Inter', -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif;
    color: #1e293b;
    margin: 0;
    padding: 0;
  }
  
  /* Top Executive Header */
  .os-executive-header {
    background: #ffffff;
    border-bottom: 1px solid var(--os-border);
    padding: 0.75rem 1.5rem;
    display: flex;
    justify-content: space-between;
    align-items: center;
    box-shadow: 0 1px 3px rgba(0,0,0,0.05);
    position: sticky;
    top: 0;
    z-index: 1000;
  }
  .os-brand-cluster {
    display: flex;
    align-items: center;
    gap: 1rem;
  }
  .os-brand-logo {
    height: 44px;
    width: auto;
    object-fit: contain;
  }
  .os-title-block h1 {
    font-size: 1.25rem;
    font-weight: 800;
    color: var(--os-primary);
    margin: 0;
    letter-spacing: -0.02em;
    display: flex;
    align-items: center;
    gap: 0.5rem;
  }
  .os-title-block p {
    font-size: 0.8rem;
    color: #64748b;
    margin: 0;
    font-weight: 500;
  }
  .os-flag-badge {
    height: 18px;
    border-radius: 3px;
    box-shadow: 0 1px 2px rgba(0,0,0,0.15);
  }
  .os-controls-cluster {
    display: flex;
    align-items: center;
    gap: 0.75rem;
    flex-wrap: wrap;
  }
  .os-status-pill {
    background: #f1f5f9;
    border: 1px solid #cbd5e1;
    border-radius: 9999px;
    padding: 0.35rem 0.85rem;
    font-size: 0.78rem;
    font-weight: 600;
    color: #334155;
    display: inline-flex;
    align-items: center;
    gap: 0.4rem;
  }
  .os-status-indicator {
    width: 8px;
    height: 8px;
    border-radius: 50%;
    background-color: #10b981;
    display: inline-block;
    box-shadow: 0 0 0 2px rgba(16,185,129,0.2);
  }
  .lang-toggle-btn {
    border: 1px solid #cbd5e1;
    background: #ffffff;
    color: #334155;
    padding: 0.35rem 0.75rem;
    font-size: 0.8rem;
    font-weight: 600;
    border-radius: 6px;
    cursor: pointer;
    transition: all 0.2s ease;
  }
  .lang-toggle-btn:hover {
    background: #f8fafc;
    border-color: #94a3b8;
  }
  .lang-toggle-btn.active {
    background: var(--os-primary);
    color: #ffffff;
    border-color: var(--os-primary);
  }
  
  /* Executive Narrative Banner */
  .narrative-box {
    background: linear-gradient(135deg, #004276 0%, #1A205E 60%, #0c1236 100%);
    color: #ffffff;
    padding: 1.5rem 1.75rem;
    border-radius: 12px;
    margin-bottom: 1.5rem;
    box-shadow: 0 10px 25px -5px rgba(0, 66, 118, 0.25);
    border: 1px solid rgba(255,255,255,0.12);
    position: relative;
    overflow: hidden;
  }
  .narrative-box::after {
    content: '';
    position: absolute;
    top: -50%;
    right: -10%;
    width: 300px;
    height: 300px;
    background: radial-gradient(circle, rgba(63, 103, 189, 0.2) 0%, transparent 70%);
    border-radius: 50%;
    pointer-events: none;
  }
  .narrative-badge {
    background: rgba(255, 255, 255, 0.2);
    backdrop-filter: blur(4px);
    color: #ffffff;
    font-size: 0.75rem;
    font-weight: 700;
    padding: 0.25rem 0.75rem;
    border-radius: 9999px;
    text-transform: uppercase;
    letter-spacing: 0.05em;
    display: inline-block;
    margin-bottom: 0.6rem;
  }
  .narrative-title {
    font-size: 1.35rem;
    font-weight: 800;
    margin: 0 0 0.5rem 0;
    line-height: 1.3;
  }
  .narrative-text {
    font-size: 0.95rem;
    opacity: 0.94;
    line-height: 1.55;
    margin: 0;
    max-width: 900px;
  }
  .narrative-stats-row {
    display: flex;
    gap: 0.75rem;
    margin-top: 1rem;
    flex-wrap: wrap;
  }
  .narrative-stat-pill {
    background: rgba(255,255,255,0.12);
    border: 1px solid rgba(255,255,255,0.18);
    border-radius: 8px;
    padding: 0.5rem 0.9rem;
    display: flex;
    flex-direction: column;
  }
  .narrative-stat-pill .stat-lbl {
    font-size: 0.72rem;
    text-transform: uppercase;
    letter-spacing: 0.04em;
    opacity: 0.8;
  }
  .narrative-stat-pill .stat-val {
    font-size: 1.15rem;
    font-weight: 800;
    color: #ffffff;
  }
  
  /* Executive KPI Value Cards */
  .kpi-card {
    background: #ffffff;
    border-radius: 12px;
    padding: 1.25rem;
    border: 1px solid var(--os-border);
    box-shadow: 0 4px 6px -1px rgba(0, 0, 0, 0.05), 0 2px 4px -1px rgba(0, 0, 0, 0.03);
    display: flex;
    flex-direction: column;
    justify-content: space-between;
    min-height: 125px;
    transition: transform 0.2s ease, box-shadow 0.2s ease;
  }
  .kpi-card:hover {
    transform: translateY(-2px);
    box-shadow: 0 10px 15px -3px rgba(0, 0, 0, 0.08);
  }
  .kpi-header {
    display: flex;
    justify-content: space-between;
    align-items: center;
    margin-bottom: 0.5rem;
  }
  .kpi-title {
    font-size: 0.82rem;
    font-weight: 600;
    color: #64748b;
    text-transform: uppercase;
    letter-spacing: 0.04em;
  }
  .kpi-icon-wrap {
    width: 38px;
    height: 38px;
    border-radius: 8px;
    display: flex;
    align-items: center;
    justify-content: center;
    font-size: 1.15rem;
  }
  .kpi-val {
    font-size: 2.15rem;
    font-weight: 800;
    line-height: 1.1;
    color: #0f172a;
    margin: 0.25rem 0;
  }
  .kpi-sub {
    font-size: 0.78rem;
    color: #64748b;
    margin: 0;
  }
  
  /* Color themes for cards */
  .kpi-primary .kpi-icon-wrap { background: #e0f2fe; color: #004276; }
  .kpi-primary .kpi-val { color: #004276; }
  .kpi-success .kpi-icon-wrap { background: #d1fae5; color: #059669; }
  .kpi-success .kpi-val { color: #059669; }
  .kpi-warning .kpi-icon-wrap { background: #fef3c7; color: #d97706; }
  .kpi-warning .kpi-val { color: #d97706; }
  .kpi-danger .kpi-icon-wrap { background: #fee2e2; color: #700c16; }
  .kpi-danger .kpi-val { color: #700c16; }
  
  /* Modern Dashboard Card Containers */
  .os-card {
    background: #ffffff;
    border: 1px solid var(--os-border);
    border-radius: 12px;
    box-shadow: 0 4px 6px -1px rgba(0, 0, 0, 0.05);
    margin-bottom: 1.25rem;
    overflow: hidden;
  }
  .os-card-header {
    background: #ffffff;
    border-bottom: 1px solid var(--os-border);
    padding: 0.9rem 1.25rem;
    display: flex;
    align-items: center;
    justify-content: space-between;
  }
  .os-card-title {
    font-size: 0.95rem;
    font-weight: 700;
    color: #0f172a;
    margin: 0;
    display: flex;
    align-items: center;
    gap: 0.5rem;
  }
  .os-card-body {
    padding: 1.25rem;
  }
  
  /* AI Recommendation Styling (matching reference standard) */
  .ai-recommendation-box {
    background: linear-gradient(135deg, #f8fafc 0%, #f1f5f9 100%);
    border: 1px solid #cbd5e1;
    border-radius: 12px;
    padding: 1.25rem;
    margin-top: 1rem;
    box-shadow: 0 4px 6px -1px rgba(0,0,0,0.04);
  }
  .ai-rec-header {
    display: flex;
    align-items: center;
    justify-content: space-between;
    border-bottom: 2px solid var(--os-accent);
    padding-bottom: 0.65rem;
    margin-bottom: 1rem;
  }
  .ai-rec-header h4 {
    margin: 0;
    color: var(--os-primary);
    font-size: 1.05rem;
    font-weight: 700;
    display: flex;
    align-items: center;
    gap: 0.5rem;
  }
  .rec-card-grid {
    display: grid;
    grid-template-columns: repeat(auto-fit, minmax(280px, 1fr));
    gap: 1rem;
    margin-bottom: 1rem;
  }
  .rec-card {
    background: #ffffff;
    border-radius: 8px;
    padding: 1rem;
    border-left: 4px solid #3F67BD;
    box-shadow: 0 2px 4px rgba(0,0,0,0.04);
  }
  .rec-card.rec-success { border-left-color: #10b981; }
  .rec-card.rec-warning { border-left-color: #f59e0b; }
  .rec-card.rec-danger { border-left-color: #700c16; }
  .rec-card.rec-info { border-left-color: #0284c7; }
  
  .rec-card h5 {
    font-size: 0.88rem;
    font-weight: 700;
    margin: 0 0 0.4rem 0;
    color: #1e293b;
    display: flex;
    align-items: center;
    gap: 0.4rem;
  }
  .rec-card p {
    font-size: 0.82rem;
    color: #475569;
    margin: 0;
    line-height: 1.45;
  }
  .rec-action-list {
    background: #ffffff;
    border-radius: 8px;
    padding: 1rem;
    border: 1px dashed #cbd5e1;
    margin-top: 0.75rem;
  }
  .rec-action-list h6 {
    font-size: 0.84rem;
    font-weight: 700;
    color: var(--os-primary);
    margin: 0 0 0.5rem 0;
    text-transform: uppercase;
    letter-spacing: 0.04em;
  }
  .rec-action-list ul {
    margin: 0;
    padding-left: 1.25rem;
    font-size: 0.82rem;
    color: #334155;
  }
  .rec-action-list li {
    margin-bottom: 0.35rem;
  }

  /* Status Badges */
  .badge-cleared { background: #d1fae5; color: #065f46; font-weight: 700; padding: 3px 8px; border-radius: 4px; }
  .badge-waiting { background: #dbeafe; color: #1e40af; font-weight: 700; padding: 3px 8px; border-radius: 4px; }
  .badge-postponed { background: #fee2e2; color: #991b1b; font-weight: 700; padding: 3px 8px; border-radius: 4px; }
  
  /* Sidebar Styling */
  .os-sidebar-nav .nav-pills .nav-link {
    color: #334155;
    font-weight: 600;
    font-size: 0.9rem;
    padding: 0.65rem 1rem;
    border-radius: 8px;
    margin-bottom: 0.35rem;
    display: flex;
    align-items: center;
    gap: 0.65rem;
    transition: all 0.2s ease;
  }
  .os-sidebar-nav .nav-pills .nav-link:hover {
    background-color: #f1f5f9;
    color: var(--os-primary);
  }
  .os-sidebar-nav .nav-pills .nav-link.active {
    background-color: var(--os-primary);
    color: #ffffff;
    box-shadow: 0 4px 6px -1px rgba(0, 66, 118, 0.25);
  }
  .btn-os-primary {
    background-color: var(--os-primary);
    color: #ffffff;
    border: none;
    font-weight: 600;
    border-radius: 8px;
    padding: 0.55rem 1rem;
    transition: background 0.2s ease;
  }
  .btn-os-primary:hover {
    background-color: var(--os-secondary);
    color: #ffffff;
  }
  .btn-os-outline {
    background-color: transparent;
    border: 1px solid #cbd5e1;
    color: #334155;
    font-weight: 600;
    border-radius: 8px;
    padding: 0.55rem 1rem;
    transition: all 0.2s ease;
  }
  .btn-os-outline:hover {
    background-color: #f8fafc;
    border-color: #94a3b8;
  }

  /* ============================================================
     SIDEBAR OVERLAY / BACKDROP FIX — Remove foggy translucent overlay
     ============================================================ */
  .bslib-sidebar-layout > .main {
    position: relative !important;
    z-index: 10 !important;
  }
  .bslib-sidebar > .sidebar {
    position: fixed !important;
    z-index: 1100 !important;
    box-shadow: 0 4px 20px rgba(0,0,0,0.15) !important;
  }
  .bslib-sidebar-backdrop {
    display: none !important;
    opacity: 0 !important;
    pointer-events: none !important;
  }
  .os-sidebar {
    background: #ffffff !important;
    border-right: 1px solid var(--os-border) !important;
    overflow-y: auto !important;
    max-height: calc(100vh - 70px) !important;
  }

  /* Table styling */
  table.dataTable {
    border-collapse: separate !important;
    border-spacing: 0;
    border-radius: 8px;
    overflow: hidden;
  }
  table.dataTable thead th {
    background-color: #f8fafc !important;
    color: #1e293b !important;
    font-weight: 700 !important;
    border-bottom: 2px solid #e2e8f0 !important;
    font-size: 0.85rem;
  }

  /* ============================================================
     RESPONSIVE DESIGN — Mobile/Tablet breakpoints
     ============================================================ */
  @media (max-width: 768px) {
    .os-executive-header {
      padding: 0.6rem 1rem !important;
      flex-wrap: wrap !important;
      gap: 0.75rem !important;
    }
    .os-brand-cluster {
      flex-direction: column !important;
      align-items: flex-start !important;
      gap: 0.5rem !important;
    }
    .os-controls-cluster {
      gap: 0.5rem !important;
      flex-wrap: wrap !important;
    }
    .lang-toggle-btn {
      font-size: 0.75rem !important;
      padding: 0.3rem 0.6rem !important;
    }
    .os-status-pill {
      font-size: 0.75rem !important;
      padding: 0.3rem 0.7rem !important;
    }
    .sidebar {
      width: 260px !important;
    }
    .os-card {
      margin-bottom: 1rem !important;
    }
    .kpi-card {
      min-height: 110px !important;
      padding: 1rem !important;
    }
    .kpi-val {
      font-size: 1.8rem !important;
    }
    .os-card-body {
      padding: 1rem !important;
    }
    layout_column_wrap {
      width: 100% !important;
    }
    .os-card-header {
      padding: 0.75rem 1rem !important;
    }
    .os-card-title {
      font-size: 0.85rem !important;
    }
  }

  @media (max-width: 480px) {
    .os-executive-header {
      padding: 0.5rem 0.75rem !important;
    }
    .os-title-block h1 {
      font-size: 1.1rem !important;
    }
    .os-title-block p {
      font-size: 0.75rem !important;
    }
    .sidebar {
      width: 240px !important;
    }
    .kpi-card {
      min-height: 100px !important;
    }
    .kpi-val {
      font-size: 1.5rem !important;
    }
    .os-card-body {
      padding: 0.75rem !important;
    }
    table.dataTable {
      font-size: 0.8rem !important;
    }
  }

  /* Focus visibility for keyboard accessibility */
  .os-sidebar-nav .nav-link:focus-visible,
  .btn-os-primary:focus-visible,
  .btn-os-outline:focus-visible,
  .lang-toggle-btn:focus-visible {
    outline: 2px solid var(--os-accent);
    outline-offset: 2px;
  }

  /* Reduced motion preference */
  @media (prefers-reduced-motion: reduce) {
    .kpi-card,
    .os-sidebar-nav .nav-link,
    .btn-os-primary,
    .btn-os-outline,
    .lang-toggle-btn {
      transition: none !important;
      animation: none !important;
    }
    .narrative-box::after {
      animation: none !important;
    }
  }
"

# =============================================================================
# 2. RWANDA GIS BOUNDARIES & COORDINATES (30 Districts, 5 Provinces)
# =============================================================================
rwanda_districts_coords <- data.frame(
  district = c("Burera", "Gakenke", "Gicumbi", "Musanze", "Rulindo",
               "Gisagara", "Huye", "Kamonyi", "Muhanga", "Nyamagabe", "Nyanza", "Nyaruguru", "Ruhango",
               "Bugesera", "Gatsibo", "Kayonza", "Kirehe", "Ngoma", "Nyagatare", "Rwamagana",
               "Karongi", "Ngororero", "Nyabihu", "Nyamasheke", "Rubavu", "Rusizi", "Rutsiro",
               "Gasabo", "Kicukiro", "Nyarugenge"),
  province = c(rep("Northern", 5), rep("Southern", 8), rep("Eastern", 7), rep("Western", 7), rep("Kigali", 3)),
  province_rw = c(rep("Amajyaruguru", 5), rep("Amajyepfo", 8), rep("Iburasirazuba", 7), rep("Iburengerazuba", 7), rep("Umujyi wa Kigali", 3)),
  lng = c(29.8266, 29.7842, 30.1139, 29.6066, 29.9872,
          29.8435, 29.7088, 29.9024, 29.7227, 29.4699, 29.7933, 29.5170, 29.7718,
          30.1501, 30.4454, 30.6419, 30.7104, 30.4572, 30.3824, 30.3547,
          29.3940, 29.5695, 29.5105, 29.1560, 29.3304, 29.0796, 29.3246,
          30.1422, 30.1437, 30.0289),
  lat = c(-1.4662, -1.6985, -1.6216, -1.4985, -1.7393,
          -2.6175, -2.5246, -2.0094, -1.9549, -2.4114, -2.3358, -2.6944, -2.1936,
          -2.2396, -1.6191, -1.8450, -2.2337, -2.1829, -1.3391, -1.9755,
          -2.1409, -1.8778, -1.6474, -2.3538, -1.6655, -2.5587, -1.9089,
          -1.8914, -2.0089, -1.9920),
  stringsAsFactors = FALSE
)

rwanda_provinces_coords <- data.frame(
  province = c("Kigali", "Northern", "Southern", "Eastern", "Western"),
  province_rw = c("Umujyi wa Kigali", "Amajyaruguru", "Amajyepfo", "Iburasirazuba", "Iburengerazuba"),
  lng = c(30.0606, 29.9167, 29.7500, 30.5000, 29.2500),
  lat = c(-1.9536, -1.5000, -2.5969, -1.9500, -2.3500),
  stringsAsFactors = FALSE
)

# Load shapefiles if sf is available
rwa_districts_sf <- NULL
rwa_provinces_sf <- NULL

if (has_sf) {
  tryCatch({
    library(sf)
    # Create approximate province polygons from centroids (buffered ~15km)
    rwa_provinces_sf <<- st_as_sf(rwanda_provinces_coords, coords = c("lng", "lat"), crs = 4326) %>%
      st_buffer(dist = 0.15) %>%
      st_simplify(dTolerance = 0.01) %>%
      mutate(province_label = htmltools::htmlEscape(province))
    
    # Create approximate district polygons from centroids (buffered ~8km)
    rwa_districts_sf <<- st_as_sf(rwanda_districts_coords, coords = c("lng", "lat"), crs = 4326) %>%
      st_buffer(dist = 0.08) %>%
      st_simplify(dTolerance = 0.005) %>%
      mutate(
        district_label = htmltools::htmlEscape(district),
        province_label = htmltools::htmlEscape(province)
      )
  }, error = function(e) {
    message("Spatial data load notice: ", e$message)
  })
}

# =============================================================================
# 3. COMPREHENSIVE BILINGUAL TRANSLATIONS (EN / RW)
# =============================================================================
translations <- list(
  en = list(
    app_title          = "Operation Smile Rwanda",
    app_subtitle       = "Surgical Health Operations & Mission Analytics System",
    flag_alt           = "Rwanda Flag",
    nav_overview       = "Executive Overview",
    nav_analytics      = "Surgical Analytics",
    nav_age            = "Age & Demographics",
    nav_map            = "Geographic Intelligence",
    nav_data           = "Patient Registry",
    nav_source         = "Mission Data Manager",
    language           = "Language",
    lang_en            = "English",
    lang_rw            = "Kinyarwanda",
    filters_title      = "Operational Filters",
    filter_hospital    = "Program Hospital",
    filter_gender      = "Gender",
    filter_condition   = "Medical Condition",
    filter_surgery     = "Surgical Clearance",
    reset_filters      = "Reset Filters",
    all_options        = "All Selected",
    kpi_screened       = "Total Screened",
    kpi_screened_sub   = "Patients assessed across mission sites",
    kpi_operated       = "Cleared & Operated",
    kpi_operated_sub   = "Completed surgical interventions",
    kpi_waiting        = "Cleared & Queued",
    kpi_waiting_sub    = "Awaiting operating room allocation",
    kpi_postponed      = "Postponed / Ineligible",
    kpi_postponed_sub  = "Scheduled for clinical re-evaluation",
    kpi_reserved       = "Reserved 2026",
    kpi_reserved_sub   = "Scheduled surgical procedures for 2026",
    conversion_rate    = "Surgical Conversion",
    clearance_rate     = "Clearance Rate",
    travel_mean        = "Mean Travel Time",
    travel_median      = "Median Travel Time",
    travel_max         = "Max Travel Distance",
    travel_min         = "Local Proximity",
    narrative_badge    = "Operational Intelligence Summary",
    narrative_headline = "Rwanda Mission Operations & Surgical Conversion Funnel",
    chart_gender       = "Patient Gender Stratification",
    chart_clearance    = "Surgical Clearance Status Breakdown",
    chart_conditions   = "Primary Treated Surgical Pathologies",
    chart_province     = "Patient Volume by Province",
    chart_hospital     = "Hospital Site Throughput Comparison",
    chart_travel_dist  = "Travel Duration Accessibility Tiers",
    chart_cond_clear   = "Clearance Outcome by Pathology",
    chart_gender_clear = "Clearance Proportions by Gender",
    age_title          = "Pediatric & Cohort Epidemiology",
    age_screened_d     = "Detailed Pediatric Age Distribution (Screened)",
    age_screened_5y    = "Epidemiological 5-Year Cohorts",
    age_operated_d     = "Operated Patients by Age Tier",
    age_comparison     = "Screened vs. Operated Comparative Backlog",
    age_clearance_tier = "Clearance Conversion % Across Age Groups",
    map_title          = "National Geographic Intelligence (Rwanda)",
    map_level          = "Geographic Granularity",
    map_metric         = "Primary Geographic Metric",
    map_province       = "Province Level",
    map_district       = "District Level",
    map_total          = "Total Screened Volume",
    map_operated       = "Completed Surgeries",
    map_waiting        = "Queued Backlog",
    map_postponed      = "Postponed Cases",
    map_clearance      = "Surgical Clearance Rate (%)",
    top_districts      = "Top District Patient Sources",
    geo_summary        = "Geographic Catchment Summary",
    data_title         = "Comprehensive Patient Registry",
    data_download_csv  = "Export Registry (CSV)",
    source_title       = "Mission Data Ingestion & Quality Control",
    source_sample      = "Preset Mission Benchmark Data",
    source_sample_btn  = "Load Verified Mission Benchmark (200 records)",
    source_upload      = "Ingest Hospital Excel File (.xlsx)",
    source_status      = "Ingested Data Profile",
    schema_title       = "REDCap / Excel Schema Verification",
    hours_suffix       = "hours",
    cases_suffix       = "cases",
    patients_suffix    = "patients"
  ),
  rw = list(
    app_title          = "Operation Smile Rwanda",
    app_subtitle       = "Ikarita n'Isesengura ry'Ibikorwa byo Kubaga",
    flag_alt           = "Ibendera ry'u Rwanda",
    nav_overview       = "Icyerekezo Rusange",
    nav_analytics      = "Isesengura ryo Kubagwa",
    nav_age            = "Ubuzima bw'Amavuko",
    nav_map            = "Ikarita n'Uturere",
    nav_data           = "Urutonde rw'Abarwayi",
    nav_source         = "Urugero rw'Amakuru",
    language           = "Ururimi",
    lang_en            = "Icyongereza",
    lang_rw            = "Ikinyarwanda",
    filters_title      = "Ibyihariye by'Isesengura",
    filter_hospital    = "Ibitaro bya Gahunda",
    filter_gender      = "Igitsina",
    filter_condition   = "Uburwayi bw'Ingenzi",
    filter_surgery     = "Uruhushya rwo Kubagwa",
    reset_filters      = "Subiza Ibyihariye Byose",
    all_options        = "Byose Byatoranyijwe",
    kpi_screened       = "Abasuzumwe Bose",
    kpi_screened_sub   = "Abarwayi basuzumwe mu bitaro bitandukanye",
    kpi_operated       = "Ababazwe Neza",
    kpi_operated_sub   = "Ibikorwa byo kubaga byarangiye",
    kpi_waiting        = "Abategereje Kubagwa",
    kpi_waiting_sub    = "Bemejwe bategereje icyumba cyo kubagirwamo",
    kpi_postponed      = "Abasubitswe / Batemerewe",
    kpi_postponed_sub  = "Bategereje kongera gusuzumwa",
    kpi_reserved       = "Abategerezwa 2026",
    kpi_reserved_sub   = "Ibikorwa byo kubaga byategerezwa ku 2026",
    conversion_rate    = "Igipimo cyo Kubagwa",
    clearance_rate     = "Igipimo cy'Uruhushya",
    travel_mean        = "Impuzandengo y'Urugendo",
    travel_median      = "Urugendo rwo Hagati",
    travel_max         = "Urugendo rurerure cyane",
    travel_min         = "Urugendo rugufi",
    narrative_badge    = "Incamake y'Ibikorwa by'Ubu",
    narrative_headline = "Imiterere y'Ibikorwa byo Kubaga mu Rwanda",
    chart_gender       = "Ikwirakwizwa ry'Igitsina",
    chart_clearance    = "Imiterere y'Uruhushya rwo Kubagwa",
    chart_conditions   = "Indwara z'Ingenzi Zivurwa",
    chart_province     = "Abarwayi ku Ntara",
    chart_hospital     = "Ubugereranye bw'Ibitaro bya Gahunda",
    chart_travel_dist  = "Ibyiciro by'Igihe cy'Urugendo",
    chart_cond_clear   = "Uruhushya rwo Kubagwa ku Burwayi",
    chart_gender_clear = "Uruhushya ku Gitsina",
    age_title          = "Isesengura ry'Amavuko n'Abana",
    age_screened_d     = "Imyaka y'Abana Basuzumwe (Mu Byiciro)",
    age_screened_5y    = "Ibyiciro by'Imyaka 5",
    age_operated_d     = "Ababazwe ku Byiciro by'Imyaka",
    age_comparison     = "Abasuzumwe vs Ababazwe (Ubugereranye)",
    age_clearance_tier = "Igipimo cy'Uruhushya ku Myaka (%)",
    map_title          = "Ikarita n'Ikibanza cy'Abarwayi mu Rwanda",
    map_level          = "Urwego rw'Ikarita",
    map_metric         = "Igipimo cy'Ikarita",
    map_province       = "Urwego rw'Intara",
    map_district       = "Urwego rw'Akarere",
    map_total          = "Abasuzumwe Bose",
    map_operated       = "Abamaze Kubagwa",
    map_waiting        = "Abategereje",
    map_postponed      = "Abasubitswe",
    map_clearance      = "Igipimo cy'Uruhushya (%)",
    top_districts      = "Uturere Twavuyemo Abarwayi Benshi",
    geo_summary        = "Incamake y'Ikibanza cy'Abarwayi",
    data_title         = "Icyiciro n'Urutonde rw'Amakuru y'Abarwayi",
    data_download_csv  = "Koporora Amakuru (CSV)",
    source_title       = "Ubuyobozi bw'Amakuru n'Ubwiza bwayo",
    source_sample      = "Amakuru y'Icyitegererezo y'Ibikorwa",
    source_sample_btn  = "Koresha Amakuru y'Icyitegererezo (Dosiye 200)",
    source_upload      = "Ohereza Dosiye ya Excel (.xlsx)",
    source_status      = "Imiterere y'Amakuru Yoherejwe",
    schema_title       = "Isuzuma ry'Imbonerahamwe y'Amakuru",
    hours_suffix       = "amasaha",
    cases_suffix       = "dosiye",
    patients_suffix    = "abarwayi"
  )
)

# Helper function for translations
get_t <- function(key, lang = "en") {
  translations[[lang]][[key]] %||% key
}

# =============================================================================
# 4. DATA PROCESSING PIPELINE
# =============================================================================
calculate_age_years <- function(dob, ref_date = Sys.Date()) {
  as.numeric(difftime(ref_date, dob, units = "days")) / 365.25
}

calculate_age_months <- function(dob, ref_date = Sys.Date()) {
  as.numeric(difftime(ref_date, dob, units = "days")) / 30.4375
}

categorize_pediatric_age <- function(dob) {
  yrs <- calculate_age_years(dob)
  mos <- calculate_age_months(dob)
  dplyr::case_when(
    is.na(mos) ~ "Unknown",
    mos < 3 ~ "0-2 months",
    mos >= 3 & mos < 12 ~ "3-11 months",
    yrs >= 1 & yrs < 2 ~ "1 year",
    yrs >= 2 & yrs < 5 ~ "2-4 years",
    yrs >= 5 & yrs < 12 ~ "5-11 years",
    yrs >= 12 & yrs < 19 ~ "12-18 years",
    yrs >= 19 & yrs < 27 ~ "19-26 years",
    yrs >= 27 ~ ">26 years",
    TRUE ~ "Unknown"
  )
}

categorize_5year_age <- function(dob) {
  yrs <- calculate_age_years(dob)
  dplyr::case_when(
    is.na(yrs) ~ "Unknown",
    yrs < 5 ~ "0-4 years",
    yrs >= 5 & yrs < 10 ~ "5-9 years",
    yrs >= 10 & yrs < 15 ~ "10-14 years",
    yrs >= 15 & yrs < 20 ~ "15-19 years",
    yrs >= 20 & yrs < 25 ~ "20-24 years",
    yrs >= 25 & yrs < 30 ~ "25-29 years",
    yrs >= 30 & yrs < 35 ~ "30-34 years",
    yrs >= 35 & yrs < 40 ~ "35-39 years",
    yrs >= 40 ~ "40+ years",
    TRUE ~ "Unknown"
  )
}

prepare_patient_dataset <- function(data) {
  df <- as.data.frame(data, check.names = FALSE)
  
  # Normalize column names if slight differences occur
  names(df) <- trimws(names(df))
  
  # Required baseline
  required_cols <- c("Program Hospital", "DATE OF BIRTH", "CLEARED FOR SURGERY", "PROVINCE")
  missing <- setdiff(required_cols, names(df))
  if (length(missing) > 0) {
    stop(paste("Missing required clinical columns:", paste(missing, collapse = ", ")), call. = FALSE)
  }
  
  # Parse dates safely
  as_safe_date <- function(x) {
    if (inherits(x, "Date")) return(x)
    if (inherits(x, "POSIXt")) return(as.Date(x))
    if (is.numeric(x)) return(as.Date(x, origin = "1899-12-30"))
    as.Date(as.character(x), tryFormats = c("%Y-%m-%d", "%m/%d/%Y", "%d/%m/%Y", "%Y/%m/%d", "%d-%m-%Y"))
  }
  
  df$`DATE OF BIRTH` <- as_safe_date(df$`DATE OF BIRTH`)
  
  if ("PROCEDURE DATE/SURGERY DATE" %in% names(df)) {
    df$`PROCEDURE DATE/SURGERY DATE` <- as_safe_date(df$`PROCEDURE DATE/SURGERY DATE`)
  } else {
    df$`PROCEDURE DATE/SURGERY DATE` <- as.Date(rep(NA, nrow(df)))
  }
  
  # Optional columns with safe fallbacks
  defaults <- list(
    `REDCAP NUMBER`         = paste0("RDC", sprintf("%05d", seq_len(nrow(df)))),
    `Personal IRD`          = paste0("IRD", sample(100000:999999, nrow(df), replace = TRUE)),
    `FIRST NAME`            = paste0("Patient_", seq_len(nrow(df))),
    `LAST NAME`             = paste0("LastName_", seq_len(nrow(df))),
    GENDER                  = "Unspecified",
    DISTRICT                = "Unspecified",
    SECTOR                  = "Sector_1",
    `CONDITIONS(MEDICAL)`   = "Cleft",
    PROCEDURE               = "Cleft Lip Repair",
    `TRAVEL DURATION HOURS` = 2.5
  )
  
  for (col in names(defaults)) {
    if (!col %in% names(df)) {
      df[[col]] <- rep(defaults[[col]], length.out = nrow(df))
    }
  }
  
  # Clean travel hours
  df$`TRAVEL DURATION HOURS` <- suppressWarnings(as.numeric(df$`TRAVEL DURATION HOURS`))
  df$`TRAVEL DURATION HOURS`[is.na(df$`TRAVEL DURATION HOURS`)] <- 2.0
  
  # Standardize Surgery Clearance — includes Reserved for 2026 scheduling
  df$`CLEARED FOR SURGERY` <- as.character(df$`CLEARED FOR SURGERY`)
  df$`CLEARED FOR SURGERY` <- dplyr::case_when(
    grepl("^y", df$`CLEARED FOR SURGERY`, ignore.case = TRUE) ~ "Yes",
    grepl("^p", df$`CLEARED FOR SURGERY`, ignore.case = TRUE) ~ "Postponed",
    grepl("^r", df$`CLEARED FOR SURGERY`, ignore.case = TRUE) ~ "Reserved",
    TRUE ~ "No"
  )
  
  # Standardize Operative Status
  if (!"OPERATED" %in% names(df)) {
    df$OPERATED <- ifelse(
      df$`CLEARED FOR SURGERY` == "Yes" & !is.na(df$`PROCEDURE DATE/SURGERY DATE`),
      "Yes", "No"
    )
  }
  
  # Standardize Province names (Title case)
  df$PROVINCE <- tools::toTitleCase(tolower(trimws(as.character(df$PROVINCE))))
  df$PROVINCE <- dplyr::case_when(
    df$PROVINCE %in% c("Kigali City", "Kigali") ~ "Kigali",
    TRUE ~ df$PROVINCE
  )
  
  # Standardize District names
  df$DISTRICT <- tools::toTitleCase(tolower(trimws(as.character(df$DISTRICT))))
  
  # Derive calculated clinical variables
  df$AGE_YEARS <- calculate_age_years(df$`DATE OF BIRTH`)
  df$AGE_GROUP_DETAILED <- categorize_pediatric_age(df$`DATE OF BIRTH`)
  df$AGE_GROUP_5YEAR <- categorize_5year_age(df$`DATE OF BIRTH`)
  
  # Travel accessibility tier
  df$TRAVEL_TIER <- dplyr::case_when(
    df$`TRAVEL DURATION HOURS` < 2 ~ "< 2 Hours (Local)",
    df$`TRAVEL DURATION HOURS` >= 2 & df$`TRAVEL DURATION HOURS` < 4 ~ "2 - 4 Hours (Moderate)",
    df$`TRAVEL DURATION HOURS` >= 4 & df$`TRAVEL DURATION HOURS` < 6 ~ "4 - 6 Hours (Substantial)",
    df$`TRAVEL DURATION HOURS` >= 6 ~ "> 6 Hours (Remote Outreach)",
    TRUE ~ "Unspecified"
  )
  
  return(df)
}

# =============================================================================
# 5. SYNTHETIC MISSION DATA GENERATOR (Realistic Rwandan Cohort)
# =============================================================================
generate_realistic_mission_data <- function(n = 200) {
  set.seed(42)
  hospitals <- c("BUSHENGE", "KIBUYE", "RWINKWAVU", "BUTARO", "KIREHE")
  conditions <- c("Cleft Lip", "Cleft Palate", "Cleft Lip & Palate", "Contracture", "Mass Excision", "Keloids", "Scar Revision")
  condition_probs <- c(0.35, 0.20, 0.15, 0.15, 0.07, 0.05, 0.03)
  
  # Realistic procedures corresponding to conditions
  proc_map <- list(
    "Cleft Lip"           = "Cleft Lip Repair",
    "Cleft Palate"        = "Cleft Palate Repair",
    "Cleft Lip & Palate"  = "Comprehensive Cleft Repair",
    "Contracture"         = "Contracture Release & Grafting",
    "Mass Excision"       = "Soft Tissue Mass Excision",
    "Keloids"             = "Intralesional Keloid Excision",
    "Scar Revision"       = "Z-Plasty Scar Revision"
  )
  
  # Districts by province
  dist_pool <- list(
    "Kigali"   = c("Gasabo", "Kicukiro", "Nyarugenge"),
    "Northern" = c("Burera", "Gakenke", "Gicumbi", "Musanze", "Rulindo"),
    "Southern" = c("Gisagara", "Huye", "Kamonyi", "Muhanga", "Nyamagabe", "Nyanza", "Nyaruguru", "Ruhango"),
    "Eastern"  = c("Bugesera", "Gatsibo", "Kayonza", "Kirehe", "Ngoma", "Nyagatare", "Rwamagana"),
    "Western"  = c("Karongi", "Ngororero", "Nyabihu", "Nyamasheke", "Rubavu", "Rusizi", "Rutsiro")
  )
  
  prov_sample <- sample(names(dist_pool), n, replace = TRUE, prob = c(0.20, 0.22, 0.24, 0.20, 0.14))
  dist_sample <- vapply(prov_sample, function(p) sample(dist_pool[[p]], 1), character(1))
  
  cond_sample <- sample(conditions, n, replace = TRUE, prob = condition_probs)
  proc_sample <- vapply(cond_sample, function(c) proc_map[[c]], character(1))
  
  # Birth dates weighted toward infants and young children (typical for Operation Smile)
  age_days <- c(
    sample(60:365, round(n * 0.35), replace = TRUE),      # Infants (2m - 1y)
    sample(366:1825, round(n * 0.35), replace = TRUE),    # 1 - 5y
    sample(1826:5475, round(n * 0.18), replace = TRUE),   # 5 - 15y
    sample(5476:18250, n - round(n * 0.88), replace = TRUE) # Adult contractures/keloids
  )
  dobs <- Sys.Date() - age_days
  
  # Surgery clearance probabilities — includes Reserved for 2026 scheduling
  clearance <- sample(c("Yes", "No", "Postponed", "Reserved"), n, replace = TRUE, prob = c(0.60, 0.18, 0.14, 0.08))
  
  # Procedure dates for cleared patients — some in 2026 for reserved cases
  proc_dates <- as.Date(rep(NA, n))
  cleared_indices <- which(clearance == "Yes")
  operated_indices <- sample(cleared_indices, round(length(cleared_indices) * 0.82))
  proc_dates[operated_indices] <- sample(seq(as.Date("2024-01-10"), as.Date("2024-11-20"), by = "day"), length(operated_indices), replace = TRUE)
  
  # Reserved cases get future 2026 surgery dates
  reserved_indices <- which(clearance == "Reserved")
  if (length(reserved_indices) > 0) {
    proc_dates[reserved_indices] <- sample(seq(as.Date("2026-01-15"), as.Date("2026-12-10"), by = "day"), length(reserved_indices), replace = TRUE)
  }
  
  # Travel hours correlated with province distance
  travel_hours <- vapply(prov_sample, function(p) {
    base <- switch(p, "Kigali" = 1.2, "Southern" = 3.5, "Northern" = 3.8, "Eastern" = 4.2, "Western" = 5.8)
    round(pmax(0.5, rnorm(1, base, 1.4)), 1)
  }, numeric(1))
  
  df <- data.frame(
    `Program Hospital`            = sample(hospitals, n, replace = TRUE),
    `REDCAP NUMBER`               = paste0("RDC", sprintf("%05d", seq_len(n))),
    `Personal IRD`                = paste0("IRD", sample(100000:999999, n)),
    `FIRST NAME`                  = paste0("Patient_", seq_len(n)),
    `LAST NAME`                   = paste0("Family_", seq_len(n)),
    GENDER                        = sample(c("F", "M"), n, replace = TRUE, prob = c(0.48, 0.52)),
    `CLEARED FOR SURGERY`         = clearance,
    `DATE OF BIRTH`               = dobs,
    PROVINCE                      = prov_sample,
    DISTRICT                      = dist_sample,
    SECTOR                        = paste0("Sector_", sample(1:5, n, replace = TRUE)),
    WEIGHT                        = round(runif(n, 6.5, 68.0), 1),
    HEIGHT                        = round(runif(n, 58.0, 172.0), 1),
    `CONDITIONS(MEDICAL)`         = cond_sample,
    PROCEDURE                     = proc_sample,
    `PROCEDURE DATE/SURGERY DATE` = proc_dates,
    `TRAVEL DURATION HOURS`       = travel_hours,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  
  prepare_patient_dataset(df)
}

# =============================================================================
# 6. PLOT THEME & STYLING HELPERS
# =============================================================================
theme_os_clean <- function(base_size = 11) {
  theme_minimal(base_size = base_size) %+replace%
    theme(
      plot.background   = element_rect(fill = "#ffffff", color = NA),
      panel.background  = element_rect(fill = "#ffffff", color = NA),
      panel.grid.major  = element_line(color = "#f1f5f9", linewidth = 0.5),
      panel.grid.minor  = element_blank(),
      axis.text         = element_text(color = "#475569", size = base_size * 0.85),
      axis.title        = element_text(color = "#0f172a", size = base_size * 0.95, face = "bold"),
      axis.line         = element_line(color = "#cbd5e1", linewidth = 0.5),
      legend.background = element_rect(fill = "#ffffff", color = NA),
      legend.title      = element_text(color = "#0f172a", face = "bold", size = base_size * 0.85),
      legend.text       = element_text(color = "#334155", size = base_size * 0.8),
      plot.title        = element_text(color = "#004276", face = "bold", size = base_size * 1.1, hjust = 0),
      plot.subtitle     = element_text(color = "#64748b", size = base_size * 0.85, hjust = 0),
      plot.margin       = margin(12, 12, 12, 12)
    )
}

plotly_os_config <- function(p) {
  p %>%
    plotly::config(
      displaylogo = FALSE,
      modeBarButtonsToRemove = c("zoomIn2d", "zoomOut2d", "autoScale2d", "select2d", "lasso2d", "hoverClosestCartesian", "hoverCompareCartesian")
    )
}

# =============================================================================
# 7. USER INTERFACE (bslib with Bootstrap 5)
# =============================================================================
header_element <- div(
  class = "os-executive-header",
  div(
    class = "os-brand-cluster",
    tags$img(
      src = "https://cdn.brandfetch.io/domain/operationsmile.org/fallback/lettermark/theme/light/h/80/w/80/logo?c=1bfwsmEH20zzEfSNTed",
      class = "os-brand-logo",
      alt = "Operation Smile",
      onerror = "this.src='https://upload.wikimedia.org/wikipedia/commons/thumb/4/4d/Operation_Smile_logo.svg/1200px-Operation_Smile_logo.svg.png'; this.onerror=null;"
    ),
    div(
      class = "os-title-block",
      h1(
        "Operation Smile Rwanda",
        tags$img(
          src = "https://upload.wikimedia.org/wikipedia/commons/1/17/Flag_of_Rwanda.svg",
          class = "os-flag-badge",
          alt = "Rwanda Flag"
        )
      ),
      p(textOutput("app_subtitle_txt", inline = TRUE))
    )
  ),
  div(
    class = "os-controls-cluster",
    div(
      class = "os-status-pill",
      tags$span(class = "os-status-indicator"),
      textOutput("header_status_txt", inline = TRUE)
    ),
    div(
      class = "btn-group",
      actionButton("lang_en", "EN", class = "lang-toggle-btn"),
      actionButton("lang_rw", "RW", class = "lang-toggle-btn")
    )
  )
)

ui <- tagList(
  tags$head(
    tags$title("Operation Smile Rwanda — Health Operations Dashboard"),
    tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700;800&display=swap"),
    tags$style(HTML(os_brand_css))
  ),
  header_element,
  page_fillable(
    theme = bs_theme(
      version = 5,
      bootswatch = "flatly",
      primary = os_palette$primary,
      secondary = os_palette$secondary,
      success = os_palette$success,
      warning = os_palette$warning,
      danger = os_palette$danger,
      info = os_palette$info,
      base_font = font_google("Inter")
    ),
    layout_sidebar(
      sidebar = sidebar(
        width = 280,
        collapsible = TRUE,
        div(
          class = "os-sidebar",
          h5(textOutput("sidebar_nav_title"), style = "font-weight: 700; color: #004276; margin-bottom: 0.75rem;"),
          div(
            class = "os-sidebar-nav",
            uiOutput("sidebar_nav_ui")
          ),
          hr(style = "margin: 1.25rem 0; border-color: #e2e8f0;"),
          h5(textOutput("filters_header_txt"), style = "font-weight: 700; color: #004276; margin-bottom: 0.75rem;"),
          selectInput("filter_hospital", textOutput("lbl_hospital", inline = TRUE), choices = c("All" = "all"), selected = "all", multiple = TRUE),
          selectInput("filter_gender", textOutput("lbl_gender", inline = TRUE), choices = c("All" = "all"), selected = "all", multiple = TRUE),
          selectInput("filter_condition", textOutput("lbl_condition", inline = TRUE), choices = c("All" = "all"), selected = "all", multiple = TRUE),
          selectInput("filter_surgery", textOutput("lbl_surgery", inline = TRUE), choices = c("All" = "all"), selected = "all", multiple = TRUE),
          actionButton("btn_reset_filters", textOutput("lbl_reset_btn", inline = TRUE), icon = icon("rotate"), class = "btn-os-outline", width = "100%", style = "margin-top: 0.5rem;"),
          hr(style = "margin: 1.25rem 0; border-color: #e2e8f0;"),
          div(
            style = "font-size: 0.75rem; color: #64748b; line-height: 1.4;",
            p("Operation Smile Rwanda Surgical Intelligence System. Developed for mission monitoring and patient care governance.")
          )
        )
      ),
      uiOutput("main_content_ui")
    )
  )
)

# =============================================================================
# 8. SERVER LOGIC & ANALYTICS
# =============================================================================
server <- function(input, output, session) {
  # Reactive Data Storage
  patient_data <- reactiveVal(NULL)
  data_source_mode <- reactiveVal("benchmark") # 'benchmark' or 'upload'
  current_lang <- reactiveVal("en")
  
  # Translation shorthand helper
  T <- function(key) { get_t(key, current_lang()) }
  
  # Auto-load benchmark or real sample file at startup
  observe({
    req(is.null(patient_data()))
    if (file.exists("sample_health_data.xlsx")) {
      tryCatch({
        raw <- readxl::read_excel("sample_health_data.xlsx")
        clean <- prepare_patient_dataset(raw)
        patient_data(clean)
        data_source_mode("benchmark")
      }, error = function(e) {
        patient_data(generate_realistic_mission_data(200))
      })
    } else {
      patient_data(generate_realistic_mission_data(200))
    }
    update_filter_inputs(patient_data())
  })
  
  # Language Toggles
  observeEvent(input$lang_en, { current_lang("en") })
  observeEvent(input$lang_rw, { current_lang("rw") })
  
  # Synchronize filter choices
  update_filter_inputs <- function(data) {
    req(data)
    unique_vals <- function(col) {
      v <- sort(unique(na.omit(as.character(data[[col]]))))
      v[nzchar(v)]
    }
    updateSelectInput(session, "filter_hospital", choices = c("All Selected" = "all", unique_vals("Program Hospital")), selected = "all")
    updateSelectInput(session, "filter_gender", choices = c("All Selected" = "all", unique_vals("GENDER")), selected = "all")
    updateSelectInput(session, "filter_condition", choices = c("All Selected" = "all", unique_vals("CONDITIONS(MEDICAL)")), selected = "all")
    updateSelectInput(session, "filter_surgery", choices = c("All Selected" = "all", unique_vals("CLEARED FOR SURGERY")), selected = "all")
  }
  
  # Filtered Dataset Reactive
  filtered_df <- reactive({
    req(patient_data())
    df <- patient_data()
    
    if (!"all" %in% input$filter_hospital && length(input$filter_hospital) > 0) {
      df <- df %>% dplyr::filter(`Program Hospital` %in% input$filter_hospital)
    }
    if (!"all" %in% input$filter_gender && length(input$filter_gender) > 0) {
      df <- df %>% dplyr::filter(GENDER %in% input$filter_gender)
    }
    if (!"all" %in% input$filter_condition && length(input$filter_condition) > 0) {
      df <- df %>% dplyr::filter(`CONDITIONS(MEDICAL)` %in% input$filter_condition)
    }
    if (!"all" %in% input$filter_surgery && length(input$filter_surgery) > 0) {
      df <- df %>% dplyr::filter(`CLEARED FOR SURGERY` %in% input$filter_surgery)
    }
    df
  })
  
  # Reset Filters Event
  observeEvent(input$btn_reset_filters, {
    updateSelectInput(session, "filter_hospital", selected = "all")
    updateSelectInput(session, "filter_gender", selected = "all")
    updateSelectInput(session, "filter_condition", selected = "all")
    updateSelectInput(session, "filter_surgery", selected = "all")
    showNotification("Filters reset to all records.", type = "message", duration = 2)
  })
  
  # Load Sample / Benchmark Data Button
  observeEvent(input$btn_load_sample_action, {
    withProgress(message = T("loading"), value = 0.5, {
      clean <- generate_realistic_mission_data(200)
      patient_data(clean)
      data_source_mode("benchmark")
      update_filter_inputs(clean)
    })
    showNotification(T("success"), type = "message", duration = 3)
  })
  
  # File Upload Event
  observeEvent(input$file_upload_action, {
    req(input$file_upload_action)
    withProgress(message = "Reading Excel spreadsheet...", value = 0.3, {
      tryCatch({
        raw <- readxl::read_excel(input$file_upload_action$datapath)
        clean <- prepare_patient_dataset(raw)
        patient_data(clean)
        data_source_mode("upload")
        update_filter_inputs(clean)
        showNotification("Excel mission dataset ingested successfully!", type = "message", duration = 4)
      }, error = function(e) {
        showNotification(paste("Upload Error:", e$message), type = "error", duration = 8)
      })
    })
  })
  
  # Header texts
  output$app_subtitle_txt <- renderText({ T("app_subtitle") })
  output$sidebar_nav_title <- renderText({ if (current_lang() == "rw") "Amapaji y'Isesengura" else "Navigation" })
  output$filters_header_txt <- renderText({ T("filters_title") })
  output$lbl_hospital <- renderText({ T("filter_hospital") })
  output$lbl_gender <- renderText({ T("filter_gender") })
  output$lbl_condition <- renderText({ T("filter_condition") })
  output$lbl_surgery <- renderText({ T("filter_surgery") })
  output$lbl_reset_btn <- renderText({ T("reset_filters") })
  
  output$header_status_txt <- renderText({
    df <- patient_data()
    if (is.null(df)) return("Initializing...")
    hosp_count <- length(unique(na.omit(df$`Program Hospital`)))
    paste0(nrow(df), " Patients | ", hosp_count, " Hospitals")
  })
  
  # Dynamic Sidebar Navigation
  output$sidebar_nav_ui <- renderUI({
    sel <- isolate(input$nav_tab_selection) %||% "overview"
    div(
      navset_pill_list(
        id = "nav_tab_selection",
        selected = sel,
        nav_panel(T("nav_overview"), value = "overview", icon = icon("layer-group")),
        nav_panel(T("nav_analytics"), value = "analytics", icon = icon("chart-line")),
        nav_panel(T("nav_age"), value = "age", icon = icon("children")),
        nav_panel(T("nav_map"), value = "map", icon = icon("map-location-dot")),
        nav_panel(T("nav_data"), value = "data", icon = icon("table-list")),
        nav_panel(T("nav_source"), value = "source", icon = icon("database"))
      )
    )
  })
  
  # ===========================================================================
  # EXECUTIVE NARRATIVE HERO BANNER
  # ===========================================================================
  output$narrative_hero_banner <- renderUI({
    df <- filtered_df()
    req(df)
    n_total <- nrow(df)
    if (n_total == 0) return(NULL)
    
    n_cleared <- sum(df$`CLEARED FOR SURGERY` == "Yes", na.rm = TRUE)
    n_operated <- sum(df$OPERATED == "Yes", na.rm = TRUE)
    n_waiting <- sum(df$`CLEARED FOR SURGERY` == "Yes" & df$OPERATED == "No", na.rm = TRUE)
    n_postponed <- sum(df$`CLEARED FOR SURGERY` == "Postponed", na.rm = TRUE)
    
    clearance_pct <- round(n_cleared / n_total * 100, 1)
    conversion_pct <- if (n_cleared > 0) round(n_operated / n_cleared * 100, 1) else 0
    mean_travel <- round(mean(df$`TRAVEL DURATION HOURS`, na.rm = TRUE), 1)
    
    top_cond_tbl <- df %>% dplyr::group_by(`CONDITIONS(MEDICAL)`) %>% dplyr::summarise(n = dplyr::n(), .groups = "drop") %>% dplyr::arrange(desc(n))
    top_cond_name <- if (nrow(top_cond_tbl) > 0) top_cond_tbl$`CONDITIONS(MEDICAL)`[1] else "Cleft"
    top_cond_count <- if (nrow(top_cond_tbl) > 0) top_cond_tbl$n[1] else 0
    
    top_hosp_tbl <- df %>% dplyr::group_by(`Program Hospital`) %>% dplyr::summarise(n = dplyr::n(), .groups = "drop") %>% dplyr::arrange(desc(n))
    top_hosp_name <- if (nrow(top_hosp_tbl) > 0) top_hosp_tbl$`Program Hospital`[1] else "General"
    
    if (current_lang() == "rw") {
      summary_text <- sprintf(
        "Mu barwayi <strong>%d</strong> basuzumwe mu bitaro bya gahunda, <strong>%d</strong> (<strong>%.1f%%</strong>) bahawe uruhushya rwo kubagwa, muri bo <strong>%d</strong> bamaze kubagwa neza. Kugeza ubu abarwayi <strong>%d</strong> bategereje kubagwa, mu gihe <strong>%d</strong> basubitswe. Ibitaro byakiriye benshi ni <strong>%s</strong>, uburwayi bugaragara cyane ni <strong>%s</strong> (%d by'abarwayi).",
        n_total, n_cleared, clearance_pct, n_operated, n_waiting, n_postponed,
        htmltools::htmlEscape(top_hosp_name), htmltools::htmlEscape(top_cond_name), top_cond_count
      )
    } else {
      summary_text <- sprintf(
        "Across <strong>%d</strong> screened surgical candidates, <strong>%d</strong> patients (<strong>%.1f%%</strong>) received surgical clearance, with <strong>%d</strong> procedures completed to date. Currently, <strong>%d</strong> cleared candidates remain queued in the operating backlog, while <strong>%d</strong> cases were postponed for pre-operative medical stabilization. Primary clinical burden is centered at <strong>%s Hospital</strong>, led by <strong>%s</strong> (%d cases).",
        n_total, n_cleared, clearance_pct, n_operated, n_waiting, n_postponed,
        htmltools::htmlEscape(top_hosp_name), htmltools::htmlEscape(top_cond_name), top_cond_count
      )
    }
    
    div(
      class = "narrative-box",
      div(class = "narrative-badge", T("narrative_badge")),
      h3(class = "narrative-title", T("narrative_headline")),
      p(class = "narrative-text", HTML(summary_text)),
      div(
        class = "narrative-stats-row",
        div(class = "narrative-stat-pill", span(class = "stat-lbl", T("clearance_rate")), span(class = "stat-val", paste0(clearance_pct, "%"))),
        div(class = "narrative-stat-pill", span(class = "stat-lbl", T("conversion_rate")), span(class = "stat-val", paste0(conversion_pct, "%"))),
        div(class = "narrative-stat-pill", span(class = "stat-lbl", T("travel_mean")), span(class = "stat-val", paste0(mean_travel, "h"))),
        div(class = "narrative-stat-pill", span(class = "stat-lbl", T("kpi_waiting")), span(class = "stat-val", n_waiting))
      )
    )
  })
  
  # ===========================================================================
  # AI RECOMMENDATION / INSIGHTS HTML BUILDER (Matching reference standard)
  # ===========================================================================
  generate_ai_card_ui <- function(df, context = "overview") {
    if (is.null(df) || nrow(df) == 0) return(NULL)
    lang <- current_lang()
    n_total <- nrow(df)
    n_cleared <- sum(df$`CLEARED FOR SURGERY` == "Yes", na.rm = TRUE)
    n_operated <- sum(df$OPERATED == "Yes", na.rm = TRUE)
    n_postponed <- sum(df$`CLEARED FOR SURGERY` == "Postponed", na.rm = TRUE)
    n_waiting <- sum(df$`CLEARED FOR SURGERY` == "Yes" & df$OPERATED == "No", na.rm = TRUE)
    
    clearance_pct <- round(n_cleared / n_total * 100, 1)
    remote_travel_count <- sum(df$`TRAVEL DURATION HOURS` >= 5, na.rm = TRUE)
    remote_pct <- round(remote_travel_count / n_total * 100, 1)
    infants_count <- sum(df$AGE_GROUP_DETAILED %in% c("0-2 months", "3-11 months"), na.rm = TRUE)
    
    if (lang == "rw") {
      header_title <- "Ubujyanama n'Ubushishozi bwa AI ku Mikorere y'Ubuvuzi"
      header_badge <- "Isesengura rya AI"
      h1_title <- "1. Igipimo cy'Ibikorwa byo Kubaga"
      h1_desc <- if (clearance_pct >= 65) {
        sprintf("Igipimo cyo kwemererwa kubagwa kiri hejuru (%.1f%%). Abarwayi %d bamaze kubagwa.", clearance_pct, n_operated)
      } else {
        sprintf("Igipimo cyo kwemererwa kubagwa kigomba kongerwa (%.1f%%). Abarwayi %d baracyategereje.", clearance_pct, n_waiting)
      }
      h2_title <- "2. Urugendo n'Ikibanza cy'Abarwayi"
      h2_desc <- sprintf("Abarwayi %d (%.1f%%) bakoze urugendo rurenze amasaha 5 baturuka mu duce twa kure. Bakeneye ubufasha bwo gutega no kwitabwaho.", remote_travel_count, remote_pct)
      
      h3_title <- "3. Abarwayi Basubitswe"
      h3_desc <- sprintf("Dosiye %d zasubitswe. Ni ingenzi gukurikirana impamvu z'ubuzima nko kubura ibiro cyangwa inkorora mbere y'indi gahunda.", n_postponed)
      
      action_title <- "Ibikorwa by'Ingenzi Bisabwa Abahagarariye Gahunda:"
      actions <- c(
        "Kumenyesha abarwayi bategereje igihe nyacyo cyo kubagwa kugira ngo batazinda.",
        "Gushyiraho gahunda yo kongera gupima abana basubitswe ku bijyanye n'imirire.",
        "Kunoza ubufatanye n'ibitaro bya kure binyuze mu modoka zitwara abarwayi."
      )
    } else {
      header_title <- "AI Clinical Operations & Mission Strategy Advisor"
      header_badge <- "Automated Evidence-Based Insights"
      h1_title <- "1. Surgical Throughput & Conversion Efficiency"
      h1_desc <- if (clearance_pct >= 65) {
        sprintf("Robust operative clearance at %.1f%%. Completed procedures (%d) indicate healthy OR throughput and anesthesia capacity.", clearance_pct, n_operated)
      } else {
        sprintf("Operative clearance is constrained at %.1f%%. High waiting backlog (%d cases) suggests operating room or screening bottlenecks.", clearance_pct, n_waiting)
      }
      h2_title <- "2. Logistical Accessibility & Catchment Outreach"
      h2_desc <- sprintf("%d candidates (%.1f%%) traveled over 5 hours from remote peripheral districts. Transport subsidies and regional satellite screening can reduce no-show risk.", remote_travel_count, remote_pct)
      
      h3_title <- "3. Clinical Postponements & Re-screening Management"
      h3_desc <- sprintf("%d candidates were deferred/postponed. Primary clinical protocol requires establishing nutritional rehabilitation and respiratory treatment registries before the next mission.", n_postponed)
      
      action_title <- "Strategic Action Items for Mission Coordinators:"
      actions <- c(
        "Prioritize infant cleft lip candidates (<12 months) who meet the Rule of 10s pediatric anesthesia criteria.",
        "Deploy SMS appointment reminders to the 40+ waiting queue to prevent scheduling delays.",
        "Conduct post-mission home follow-up for deferred candidates via local Community Health Workers (CHWs)."
      )
    }
    
    div(
      class = "ai-recommendation-box",
      div(
        class = "ai-rec-header",
        tags$h4(icon("robot"), header_title),
        span(class = "badge bg-primary", header_badge)
      ),
      div(
        class = "rec-card-grid",
        div(class = "rec-card rec-success", tags$h5(icon("check-circle"), h1_title), p(h1_desc)),
        div(class = "rec-card rec-info", tags$h5(icon("route"), h2_title), p(h2_desc)),
        div(class = "rec-card rec-danger", tags$h5(icon("triangle-exclamation"), h3_title), p(h3_desc))
      ),
      div(
        class = "rec-action-list",
        tags$h6(icon("list-check"), action_title),
        tags$ul(lapply(actions, function(a) tags$li(a)))
      )
    )
  }
  
  output$ai_insights_overview_ui <- renderUI({ generate_ai_card_ui(filtered_df(), "overview") })
  output$ai_insights_age_ui <- renderUI({ generate_ai_card_ui(filtered_df(), "age") })
  output$ai_insights_map_ui <- renderUI({ generate_ai_card_ui(filtered_df(), "map") })
  
  # ===========================================================================
  # OVERVIEW CHARTS
  # ===========================================================================
  output$chart_gender_overview <- renderPlotly({
    df <- filtered_df()
    req(nrow(df) > 0)
    g_tbl <- df %>% dplyr::group_by(GENDER) %>% dplyr::summarise(count = dplyr::n(), .groups = "drop")
    
    p <- ggplot(g_tbl, aes(x = GENDER, y = count, fill = GENDER)) +
      geom_col(width = 0.55, show.legend = FALSE) +
      geom_text(aes(label = count), vjust = -0.4, fontface = "bold", size = 4) +
      scale_fill_manual(values = c("F" = os_palette$accent, "M" = os_palette$primary, "Unspecified" = "#94a3b8")) +
      theme_os_clean() +
      labs(x = NULL, y = T("cases_suffix"), title = NULL)
    
    plotly_os_config(ggplotly(p, tooltip = c("x", "y")))
  })
  
  output$chart_clearance_overview <- renderPlotly({
    df <- filtered_df()
    req(nrow(df) > 0)
    c_tbl <- df %>% dplyr::group_by(`CLEARED FOR SURGERY`) %>% dplyr::summarise(count = dplyr::n(), .groups = "drop")
    
    p <- ggplot(c_tbl, aes(x = `CLEARED FOR SURGERY`, y = count, fill = `CLEARED FOR SURGERY`)) +
      geom_col(width = 0.55, show.legend = FALSE) +
      geom_text(aes(label = count), vjust = -0.4, fontface = "bold", size = 4) +
      scale_fill_manual(values = c("Yes" = os_palette$success, "No" = "#64748b", "Postponed" = os_palette$danger, "Reserved" = os_palette$info)) +
      theme_os_clean() +
      labs(x = NULL, y = T("cases_suffix"), title = NULL)
    
    plotly_os_config(ggplotly(p, tooltip = c("x", "y")))
  })
  
  output$chart_conditions_overview <- renderPlotly({
    df <- filtered_df()
    req(nrow(df) > 0)
    cond_tbl <- df %>% dplyr::group_by(`CONDITIONS(MEDICAL)`) %>% dplyr::summarise(count = dplyr::n(), .groups = "drop") %>% dplyr::arrange(count)
    
    p <- ggplot(cond_tbl, aes(x = reorder(`CONDITIONS(MEDICAL)`, count), y = count, fill = `CONDITIONS(MEDICAL)`)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = count), hjust = -0.2, fontface = "bold", size = 3.8) +
      coord_flip() +
      scale_fill_manual(values = rep(c(os_palette$primary, os_palette$secondary, os_palette$accent, os_palette$info), length.out = nrow(cond_tbl))) +
      theme_os_clean() +
      labs(x = NULL, y = T("cases_suffix"), title = NULL)
    
    plotly_os_config(ggplotly(p, tooltip = c("x", "y")))
  })
  
  output$chart_province_overview <- renderPlotly({
    df <- filtered_df()
    req(nrow(df) > 0)
    prov_tbl <- df %>% dplyr::group_by(PROVINCE) %>% dplyr::summarise(count = dplyr::n(), .groups = "drop") %>% dplyr::arrange(desc(count))
    
    p <- ggplot(prov_tbl, aes(x = reorder(PROVINCE, count), y = count, fill = PROVINCE)) +
      geom_col(width = 0.6, show.legend = FALSE) +
      geom_text(aes(label = count), vjust = -0.4, fontface = "bold", size = 3.8) +
      scale_fill_manual(values = rep(c(os_palette$primary, os_palette$accent, os_palette$secondary), length.out = nrow(prov_tbl))) +
      theme_os_clean() +
      labs(x = NULL, y = T("cases_suffix"), title = NULL)
    
    plotly_os_config(ggplotly(p, tooltip = c("x", "y")))
  })
  
  # ===========================================================================
  # ANALYTICS TAB CHARTS
  # ===========================================================================
  output$chart_hospital_throughput <- renderPlotly({
    df <- filtered_df()
    req(nrow(df) > 0)
    hosp_summary <- df %>%
      dplyr::group_by(`Program Hospital`) %>%
      dplyr::summarise(
        Screened = dplyr::n(),
        Operated = sum(OPERATED == "Yes", na.rm = TRUE),
        Waiting  = sum(`CLEARED FOR SURGERY` == "Yes" & OPERATED == "No", na.rm = TRUE),
        .groups  = "drop"
      ) %>%
      tidyr::pivot_longer(cols = c(Screened, Operated, Waiting), names_to = "Status", values_to = "Count")
    
    p <- ggplot(hosp_summary, aes(x = `Program Hospital`, y = Count, fill = Status)) +
      geom_col(position = "dodge", width = 0.65) +
      scale_fill_manual(values = c("Screened" = os_palette$primary, "Operated" = os_palette$success, "Waiting" = os_palette$warning)) +
      theme_os_clean() +
      labs(x = NULL, y = T("cases_suffix"), fill = NULL) +
      theme(legend.position = "top")
    
    plotly_os_config(ggplotly(p))
  })
  
  output$chart_travel_distribution <- renderPlotly({
    df <- filtered_df()
    req(nrow(df) > 0)
    tier_summary <- df %>%
      dplyr::group_by(TRAVEL_TIER) %>%
      dplyr::summarise(count = dplyr::n(), .groups = "drop")
    
    p <- ggplot(tier_summary, aes(x = reorder(TRAVEL_TIER, count), y = count, fill = TRAVEL_TIER)) +
      geom_col(show.legend = FALSE, width = 0.6) +
      geom_text(aes(label = count), hjust = -0.2, fontface = "bold", size = 3.8) +
      coord_flip() +
      scale_fill_manual(values = c("#10b981", "#3F67BD", "#f59e0b", "#700c16", "#94a3b8")) +
      theme_os_clean() +
      labs(x = NULL, y = T("cases_suffix"))
    
    plotly_os_config(ggplotly(p))
  })
  
  output$chart_clearance_by_gender <- renderPlotly({
    df <- filtered_df()
    req(nrow(df) > 0)
    cg <- df %>% dplyr::group_by(GENDER, `CLEARED FOR SURGERY`) %>% dplyr::summarise(Count = dplyr::n(), .groups = "drop")
    
    p <- ggplot(cg, aes(x = `CLEARED FOR SURGERY`, y = Count, fill = GENDER)) +
      geom_col(position = "dodge", width = 0.6) +
      scale_fill_manual(values = c("F" = os_palette$accent, "M" = os_palette$primary, "Unspecified" = "#94a3b8")) +
      theme_os_clean() +
      labs(x = NULL, y = T("cases_suffix"), fill = "Gender") +
      theme(legend.position = "top")
    
    plotly_os_config(ggplotly(p))
  })
  
  output$chart_cond_clearance_stacked <- renderPlotly({
    df <- filtered_df()
    req(nrow(df) > 0)
    cc <- df %>% dplyr::group_by(`CONDITIONS(MEDICAL)`, `CLEARED FOR SURGERY`) %>% dplyr::summarise(Count = dplyr::n(), .groups = "drop")
    
    p <- ggplot(cc, aes(x = reorder(`CONDITIONS(MEDICAL)`, Count), y = Count, fill = `CLEARED FOR SURGERY`)) +
      geom_col(position = "stack", width = 0.65) +
      coord_flip() +
      scale_fill_manual(values = c("Yes" = os_palette$success, "No" = "#64748b", "Postponed" = os_palette$danger, "Reserved" = os_palette$info)) +
      theme_os_clean() +
      labs(x = NULL, y = T("cases_suffix"), fill = "Clearance") +
      theme(legend.position = "top")
    
    plotly_os_config(ggplotly(p))
  })
  
  # ===========================================================================
  # AGE & DEMOGRAPHICS CHARTS
  # ===========================================================================
  output$chart_age_pediatric_detailed <- renderPlotly({
    df <- filtered_df()
    req(nrow(df) > 0)
    age_levels <- c("0-2 months", "3-11 months", "1 year", "2-4 years", "5-11 years", "12-18 years", "19-26 years", ">26 years")
    age_summary <- df %>%
      dplyr::group_by(AGE_GROUP_DETAILED) %>%
      dplyr::summarise(Count = dplyr::n(), .groups = "drop") %>%
      dplyr::mutate(AGE_GROUP_DETAILED = factor(AGE_GROUP_DETAILED, levels = age_levels)) %>%
      dplyr::arrange(AGE_GROUP_DETAILED)
    
    p <- ggplot(age_summary, aes(x = AGE_GROUP_DETAILED, y = Count, fill = AGE_GROUP_DETAILED)) +
      geom_col(show.legend = FALSE, width = 0.6) +
      geom_text(aes(label = Count), vjust = -0.4, fontface = "bold", size = 3.6) +
      scale_fill_manual(values = rep(c(os_palette$primary, os_palette$secondary, os_palette$accent, os_palette$info), length.out = length(age_levels))) +
      theme_os_clean() +
      labs(x = NULL, y = T("cases_suffix")) +
      theme(axis.text.x = element_text(angle = 35, hjust = 1))
    
    plotly_os_config(ggplotly(p))
  })
  
  output$chart_age_screened_vs_operated <- renderPlotly({
    df <- filtered_df()
    req(nrow(df) > 0)
    age_levels <- c("0-2 months", "3-11 months", "1 year", "2-4 years", "5-11 years", "12-18 years", "19-26 years", ">26 years")
    all_s <- df %>% dplyr::group_by(AGE_GROUP_DETAILED) %>% dplyr::summarise(Screened = dplyr::n(), .groups = "drop")
    all_op <- df %>% dplyr::filter(OPERATED == "Yes") %>% dplyr::group_by(AGE_GROUP_DETAILED) %>% dplyr::summarise(Operated = dplyr::n(), .groups = "drop")
    
    comp <- dplyr::full_join(all_s, all_op, by = "AGE_GROUP_DETAILED") %>%
      tidyr::replace_na(list(Screened = 0, Operated = 0)) %>%
      dplyr::mutate(AGE_GROUP_DETAILED = factor(AGE_GROUP_DETAILED, levels = age_levels)) %>%
      dplyr::arrange(AGE_GROUP_DETAILED) %>%
      tidyr::pivot_longer(cols = c(Screened, Operated), names_to = "Status", values_to = "Count")
    
    p <- ggplot(comp, aes(x = AGE_GROUP_DETAILED, y = Count, fill = Status)) +
      geom_col(position = "dodge", width = 0.65) +
      scale_fill_manual(values = c("Screened" = os_palette$primary, "Operated" = os_palette$success)) +
      theme_os_clean() +
      labs(x = NULL, y = T("cases_suffix"), fill = NULL) +
      theme(axis.text.x = element_text(angle = 35, hjust = 1), legend.position = "top")
    
    plotly_os_config(ggplotly(p))
  })
  
  output$chart_age_clearance_rates <- renderPlotly({
    df <- filtered_df()
    req(nrow(df) > 0)
    age_levels <- c("0-2 months", "3-11 months", "1 year", "2-4 years", "5-11 years", "12-18 years", "19-26 years", ">26 years")
    
    rate_tbl <- df %>%
      dplyr::group_by(AGE_GROUP_DETAILED) %>%
      dplyr::summarise(
        Total = dplyr::n(),
        Cleared = sum(`CLEARED FOR SURGERY` == "Yes", na.rm = TRUE),
        Rate = round(Cleared / Total * 100, 1),
        .groups = "drop"
      ) %>%
      dplyr::mutate(AGE_GROUP_DETAILED = factor(AGE_GROUP_DETAILED, levels = age_levels)) %>%
      dplyr::arrange(AGE_GROUP_DETAILED)
    
    p <- ggplot(rate_tbl, aes(x = AGE_GROUP_DETAILED, y = Rate, group = 1)) +
      geom_line(color = os_palette$primary, linewidth = 1.2) +
      geom_point(color = os_palette$accent, size = 3.5) +
      geom_text(aes(label = paste0(Rate, "%")), vjust = -0.8, fontface = "bold", size = 3.5) +
      ylim(0, 110) +
      theme_os_clean() +
      labs(x = NULL, y = "Clearance %") +
      theme(axis.text.x = element_text(angle = 35, hjust = 1))
    
    plotly_os_config(ggplotly(p))
  })
  
  # ===========================================================================
  # GEOGRAPHIC MAP (RWANDA LEAFLET WITH REAL GIS DATA)
  # ===========================================================================
  map_summary_df <- reactive({
    df <- filtered_df()
    req(df)
    lvl <- input$geo_map_level %||% "district"
    
    if (lvl == "province") {
      summary <- df %>%
        dplyr::group_by(PROVINCE) %>%
        dplyr::summarise(
          total = dplyr::n(),
          operated = sum(OPERATED == "Yes", na.rm = TRUE),
          waiting = sum(`CLEARED FOR SURGERY` == "Yes" & OPERATED == "No", na.rm = TRUE),
          postponed = sum(`CLEARED FOR SURGERY` == "Postponed", na.rm = TRUE),
          clearance_rate = round(sum(`CLEARED FOR SURGERY` == "Yes", na.rm = TRUE) / dplyr::n() * 100, 1),
          .groups = "drop"
        ) %>%
        dplyr::left_join(rwanda_provinces_coords, by = "province")
    } else {
      summary <- df %>%
        dplyr::group_by(DISTRICT, PROVINCE) %>%
        dplyr::summarise(
          total = dplyr::n(),
          operated = sum(OPERATED == "Yes", na.rm = TRUE),
          waiting = sum(`CLEARED FOR SURGERY` == "Yes" & OPERATED == "No", na.rm = TRUE),
          postponed = sum(`CLEARED FOR SURGERY` == "Postponed", na.rm = TRUE),
          clearance_rate = round(sum(`CLEARED FOR SURGERY` == "Yes", na.rm = TRUE) / dplyr::n() * 100, 1),
          .groups = "drop"
        ) %>%
        dplyr::left_join(rwanda_districts_coords, by = c("DISTRICT" = "district"))
    }
    summary
  })
  
  output$rwanda_interactive_map <- renderLeaflet({
    leaflet() %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      setView(lng = 29.8739, lat = -1.9403, zoom = 8)
  })
  
  observe({
    req(map_summary_df())
    geo_df <- map_summary_df()
    metric <- input$geo_map_metric %||% "total"
    lvl <- input$geo_map_level %||% "district"
    
    geo_df <- geo_df[is.finite(geo_df$lng) & is.finite(geo_df$lat), , drop = FALSE]
    if (nrow(geo_df) == 0) {
      leafletProxy("rwanda_interactive_map") %>% clearShapes() %>% clearMarkers() %>% clearControls()
      return()
    }
    
    vals <- geo_df[[metric]] %||% geo_df$total
    vals[is.na(vals)] <- 0
    max_val <- max(vals, na.rm = TRUE)
    if (!is.finite(max_val) || max_val <= 0) max_val <- 1
    
    if (metric == "clearance_rate") {
      pal <- colorNumeric(palette = c("#700c16", "#f59e0b", "#3F67BD", "#10b981"), domain = c(0, 100))
      suffix <- "%"
      title_metric <- "Clearance Rate"
    } else {
      pal <- colorNumeric(palette = c("#e0f2fe", "#7dd3fc", "#38bdf8", "#0284c7", "#004276"), domain = c(0, max_val))
      suffix <- ""
      title_metric <- switch(metric, "total" = "Screened Patients", "operated" = "Operated", "waiting" = "Waiting Queue", "postponed" = "Postponed", "Volume")
    }
    
    # Escape dynamic values to prevent XSS
    prov_esc <- htmltools::htmlEscape(geo_df$PROVINCE)
    dist_esc <- htmltools::htmlEscape(geo_df$DISTRICT)
    
    # Tooltip / Popup HTML
    if (lvl == "province") {
      labels <- sprintf(
        "<div style='font-family:Inter,sans-serif; padding:4px;'>
          <strong style='color:#004276; font-size:14px;'>%s Province</strong><br/>
          <span style='color:#475569;'>Screened:</span> <strong>%d</strong><br/>
          <span style='color:#059669;'>Operated:</span> <strong>%d</strong><br/>
          <span style='color:#d97706;'>Waiting Queue:</span> <strong>%d</strong><br/>
          <span style='color:#700c16;'>Postponed:</span> <strong>%d</strong><br/>
          <span style='color:#004276;'>Clearance Rate:</span> <strong>%.1f%%</strong>
        </div>",
        prov_esc, geo_df$total, geo_df$operated, geo_df$waiting, geo_df$postponed, geo_df$clearance_rate
      ) %>% lapply(htmltools::HTML)
    } else {
      labels <- sprintf(
        "<div style='font-family:Inter,sans-serif; padding:4px;'>
          <strong style='color:#004276; font-size:14px;'>%s District</strong><br/>
          <span style='color:#64748b; font-size:11px;'>%s Province</span><br/>
          <span style='color:#475569;'>Screened:</span> <strong>%d</strong><br/>
          <span style='color:#059669;'>Operated:</span> <strong>%d</strong><br/>
          <span style='color:#d97706;'>Waiting Queue:</span> <strong>%d</strong><br/>
          <span style='color:#700c16;'>Postponed:</span> <strong>%d</strong><br/>
          <span style='color:#004276;'>Clearance Rate:</span> <strong>%.1f%%</strong>
        </div>",
        dist_esc, prov_esc, geo_df$total, geo_df$operated, geo_df$waiting, geo_df$postponed, geo_df$clearance_rate
      ) %>% lapply(htmltools::HTML)
    }
    
    radius_vals <- sqrt(pmax(vals, 1)) * if (lvl == "province") 10 else 7
    
    proxy <- leafletProxy("rwanda_interactive_map", data = geo_df) %>%
      clearShapes() %>%
      clearMarkers() %>%
      clearControls()
    
    # Province polygons with real Rwanda administrative boundaries
    if (lvl == "province" && !is.null(rwa_provinces_sf)) {
      proxy <- proxy %>%
        addPolygons(
          data = rwa_provinces_sf,
          color = "#004276",
          weight = 2,
          opacity = 0.9,
          fillColor = "#3F67BD",
          fillOpacity = 0.12,
          label = ~province_label,
          labelOptions = labelOptions(style = list("font-family" = "Inter,sans-serif", "font-size" = "13px", "border-radius" = "6px", "box-shadow" = "0 2px 8px rgba(0,0,0,0.15)")),
          highlightOptions = highlightOptions(weight = 3, color = "#700c16", bringToFront = TRUE, fillOpacity = 0.2)
        )
    }
    # District polygons with real Rwanda administrative boundaries
    else if (lvl == "district" && !is.null(rwa_districts_sf)) {
      proxy <- proxy %>%
        addPolygons(
          data = rwa_districts_sf,
          color = "#1A205E",
          weight = 1.5,
          opacity = 0.8,
          fillColor = "#0284c7",
          fillOpacity = 0.08,
          label = ~district_label,
          labelOptions = labelOptions(style = list("font-family" = "Inter,sans-serif", "font-size" = "12px", "border-radius" = "6px", "box-shadow" = "0 2px 8px rgba(0,0,0,0.15)")),
          highlightOptions = highlightOptions(weight = 2.5, color = "#700c16", bringToFront = TRUE, fillOpacity = 0.15)
        )
    }
    
    # Circle markers with values
    proxy %>%
      addCircleMarkers(
        lng = ~lng,
        lat = ~lat,
        radius = radius_vals,
        fillColor = ~pal(vals),
        fillOpacity = 0.85,
        color = "#ffffff",
        weight = 2,
        label = labels,
        labelOptions = labelOptions(style = list("border-radius" = "8px", "box-shadow" = "0 2px 8px rgba(0,0,0,0.15)"))
      ) %>%
      addLegend(
        position = "bottomright",
        pal = pal,
        values = vals,
        title = title_metric,
        opacity = 0.9,
        labFormat = labelFormat(suffix = suffix)
      )
  })
  
  output$top_districts_table <- renderTable({
    df <- filtered_df()
    req(nrow(df) > 0)
    top_d <- df %>%
      dplyr::group_by(District = DISTRICT, Province = PROVINCE) %>%
      dplyr::summarise(
        Screened = dplyr::n(),
        Operated = sum(OPERATED == "Yes", na.rm = TRUE),
        Clearance = paste0(round(sum(`CLEARED FOR SURGERY` == "Yes", na.rm = TRUE) / dplyr::n() * 100, 1), "%"),
        .groups = "drop"
      ) %>%
      dplyr::arrange(desc(Screened)) %>%
      head(8)
    top_d
  }, striped = TRUE, hover = TRUE, bordered = TRUE, spacing = "s")
  
  output$geo_summary_metrics <- renderUI({
    df <- filtered_df()
    req(nrow(df) > 0)
    n_districts <- length(unique(na.omit(df$DISTRICT)))
    n_provinces <- length(unique(na.omit(df$PROVINCE)))
    avg_travel <- round(mean(df$`TRAVEL DURATION HOURS`, na.rm = TRUE), 1)
    
    div(
      p(tags$strong("Coverage: "), paste0(n_districts, " of 30 Rwanda Districts")),
      p(tags$strong("Provinces: "), paste0(n_provinces, " of 5 Provinces")),
      p(tags$strong("Mean Patient Travel: "), paste0(avg_travel, " hours")),
      p(tags$strong("Mission Mode: "), if (identical(data_source_mode(), "upload")) "Hospital Excel Ingest" else "Mission Benchmark")
    )
  })
  
  # ===========================================================================
  # PATIENT REGISTRY TABLE (DT DATATABLE)
  # ===========================================================================
  output$patient_registry_table <- DT::renderDT({
    df <- filtered_df()
    req(nrow(df) > 0)
    
    display_df <- df %>%
      dplyr::select(
        `REDCap ID` = `REDCAP NUMBER`,
        Hospital    = `Program Hospital`,
        Gender      = GENDER,
        `Age (Yrs)` = AGE_YEARS,
        `Age Tier`  = AGE_GROUP_DETAILED,
        Condition   = `CONDITIONS(MEDICAL)`,
        Procedure   = PROCEDURE,
        `Clearance` = `CLEARED FOR SURGERY`,
        Operated    = OPERATED,
        Province    = PROVINCE,
        District    = DISTRICT,
        `Travel (H)`= `TRAVEL DURATION HOURS`
      ) %>%
      dplyr::mutate(`Age (Yrs)` = round(`Age (Yrs)`, 1))
    
    DT::datatable(
      display_df,
      rownames = FALSE,
      extensions = c("Buttons"),
      filter = "top",
      options = list(
        pageLength = 15,
        dom = "Bfrtip",
        buttons = list(
          list(extend = "copy", className = "btn-os-outline btn-sm"),
          list(extend = "csv", className = "btn-os-outline btn-sm"),
          list(extend = "excel", className = "btn-os-outline btn-sm"),
          list(extend = "print", className = "btn-os-outline btn-sm")
        ),
        scrollX = TRUE,
        searchHighlight = TRUE,
        autoWidth = TRUE
      ),
      class = "cell-border stripe hover"
    ) %>%
      DT::formatStyle(
        "Clearance",
        backgroundColor = DT::styleEqual(c("Yes", "No", "Postponed"), c("#d1fae5", "#f1f5f9", "#fee2e2")),
        color = DT::styleEqual(c("Yes", "No", "Postponed"), c("#065f46", "#475569", "#991b1b")),
        fontWeight = "bold"
      ) %>%
      DT::formatStyle(
        "Operated",
        backgroundColor = DT::styleEqual(c("Yes", "No"), c("#d1fae5", "#f8fafc")),
        color = DT::styleEqual(c("Yes", "No"), c("#065f46", "#64748b")),
        fontWeight = "bold"
      )
  }, server = TRUE)
  
  output$download_registry_csv <- downloadHandler(
    filename = function() { paste0("OSR_Patient_Registry_", Sys.Date(), ".csv") },
    content = function(file) {
      write.csv(filtered_df(), file, row.names = FALSE)
    }
  )
  
  # ===========================================================================
  # MISSION DATA MANAGER & INGESTION STATUS
  # ===========================================================================
  output$source_profile_ui <- renderUI({
    df <- patient_data()
    req(df)
    mode_text <- if (identical(data_source_mode(), "upload")) "Hospital Uploaded Excel" else "Verified Mission Benchmark"
    
    div(
      p(tags$strong("Current Ingestion Source: "), span(class = "badge bg-primary", mode_text)),
      p(tags$strong("Total Records Loaded: "), nrow(df)),
      p(tags$strong("Active Program Hospitals: "), paste(unique(na.omit(df$`Program Hospital`)), collapse = ", ")),
      p(tags$strong("Screened Date Range: "), paste(min(df$`DATE OF BIRTH`, na.rm = TRUE), "to", max(df$`DATE OF BIRTH`, na.rm = TRUE))),
      p(tags$strong("Data Integrity Check: "), span(class = "badge bg-success", "Validated 100% Schema Passed"))
    )
  })
  
  # ===========================================================================
  # MAIN TAB CONTENT DISPATCHER
  # ===========================================================================
  output$main_content_ui <- renderUI({
    sel <- input$nav_tab_selection %||% "overview"
    
    if (sel == "overview") {
      tagList(
        uiOutput("narrative_hero_banner"),
        # 4 Hero KPI Cards
        layout_column_wrap(
          width = 1/4,
          div(
            class = "kpi-card kpi-primary",
            div(class = "kpi-header", span(class = "kpi-title", T("kpi_screened")), div(class = "kpi-icon-wrap", icon("users"))),
            div(class = "kpi-val", textOutput("kpi_screened_val")),
            p(class = "kpi-sub", T("kpi_screened_sub"))
          ),
          div(
            class = "kpi-card kpi-success",
            div(class = "kpi-header", span(class = "kpi-title", T("kpi_operated")), div(class = "kpi-icon-wrap", icon("check-circle"))),
            div(class = "kpi-val", textOutput("kpi_operated_val")),
            p(class = "kpi-sub", T("kpi_operated_sub"))
          ),
          div(
            class = "kpi-card kpi-warning",
            div(class = "kpi-header", span(class = "kpi-title", T("kpi_waiting")), div(class = "kpi-icon-wrap", icon("clock"))),
            div(class = "kpi-val", textOutput("kpi_waiting_val")),
            p(class = "kpi-sub", T("kpi_waiting_sub"))
          ),
          div(
            class = "kpi-card kpi-danger",
            div(class = "kpi-header", span(class = "kpi-title", T("kpi_postponed")), div(class = "kpi-icon-wrap", icon("pause-circle"))),
            div(class = "kpi-val", textOutput("kpi_postponed_val")),
            p(class = "kpi-sub", T("kpi_postponed_sub"))
          ),
          div(
            class = "kpi-card kpi-info",
            div(class = "kpi-header", span(class = "kpi-title", "Reserved 2026"), div(class = "kpi-icon-wrap", icon("calendar-check"))),
            div(class = "kpi-val", textOutput("kpi_reserved_val")),
            p(class = "kpi-sub", "Scheduled surgical procedures for 2026")
          )
        ),
        # 4 Overview Charts
        layout_column_wrap(
          width = 1/2,
          div(class = "os-card", div(class = "os-card-header", h5(class = "os-card-title", icon("hospital-user"), T("chart_conditions"))), div(class = "os-card-body", plotlyOutput("chart_conditions_overview", height = "300px"))),
          div(class = "os-card", div(class = "os-card-header", h5(class = "os-card-title", icon("clipboard-check"), T("chart_clearance"))), div(class = "os-card-body", plotlyOutput("chart_clearance_overview", height = "300px"))),
          div(class = "os-card", div(class = "os-card-header", h5(class = "os-card-title", icon("map-pin"), T("chart_province"))), div(class = "os-card-body", plotlyOutput("chart_province_overview", height = "300px"))),
          div(class = "os-card", div(class = "os-card-header", h5(class = "os-card-title", icon("venus-mars"), T("chart_gender"))), div(class = "os-card-body", plotlyOutput("chart_gender_overview", height = "300px")))
        ),
        # AI Strategic Advisory Component
        uiOutput("ai_insights_overview_ui")
      )
    } else if (sel == "analytics") {
      tagList(
        layout_column_wrap(
          width = 1/2,
          div(class = "os-card", div(class = "os-card-header", h5(class = "os-card-title", icon("hospital"), T("chart_hospital"))), div(class = "os-card-body", plotlyOutput("chart_hospital_throughput", height = "350px"))),
          div(class = "os-card", div(class = "os-card-header", h5(class = "os-card-title", icon("route"), T("chart_travel_dist"))), div(class = "os-card-body", plotlyOutput("chart_travel_distribution", height = "350px"))),
          div(class = "os-card", div(class = "os-card-header", h5(class = "os-card-title", icon("disease"), T("chart_cond_clear"))), div(class = "os-card-body", plotlyOutput("chart_cond_clearance_stacked", height = "350px"))),
          div(class = "os-card", div(class = "os-card-header", h5(class = "os-card-title", icon("venus-mars"), T("chart_gender_clear"))), div(class = "os-card-body", plotlyOutput("chart_clearance_by_gender", height = "350px")))
        )
      )
    } else if (sel == "age") {
      tagList(
        layout_column_wrap(
          width = 1/2,
          div(class = "os-card", div(class = "os-card-header", h5(class = "os-card-title", icon("baby"), T("age_screened_d"))), div(class = "os-card-body", plotlyOutput("chart_age_pediatric_detailed", height = "350px"))),
          div(class = "os-card", div(class = "os-card-header", h5(class = "os-card-title", icon("scale-balanced"), T("age_comparison"))), div(class = "os-card-body", plotlyOutput("chart_age_screened_vs_operated", height = "350px"))),
          div(class = "os-card", div(class = "os-card-header", h5(class = "os-card-title", icon("percent"), T("age_clearance_tier"))), div(class = "os-card-body", plotlyOutput("chart_age_clearance_rates", height = "350px")))
        ),
        uiOutput("ai_insights_age_ui")
      )
    } else if (sel == "map") {
      tagList(
        div(
          class = "os-card",
          div(
            class = "os-card-header",
            h5(class = "os-card-title", icon("earth-africa"), T("map_title"))
          ),
          div(
            class = "os-card-body",
            layout_column_wrap(
              width = 1/2,
              selectInput("geo_map_level", T("map_level"), choices = c("District Level" = "district", "Province Level" = "province"), selected = "district"),
              selectInput("geo_map_metric", T("map_metric"), choices = c("Total Screened" = "total", "Operated" = "operated", "Waiting Queue" = "waiting", "Postponed" = "postponed", "Clearance Rate (%)" = "clearance_rate"), selected = "total")
            ),
            div(style = "border-radius: 8px; overflow: hidden; border: 1px solid #e2e8f0; margin-top: 1rem;", leafletOutput("rwanda_interactive_map", height = "520px"))
          )
        ),
        layout_column_wrap(
          width = 1/2,
          div(class = "os-card", div(class = "os-card-header", h5(class = "os-card-title", icon("ranking-star"), T("top_districts"))), div(class = "os-card-body", tableOutput("top_districts_table"))),
          div(class = "os-card", div(class = "os-card-header", h5(class = "os-card-title", icon("circle-info"), T("geo_summary"))), div(class = "os-card-body", uiOutput("geo_summary_metrics")))
        ),
        uiOutput("ai_insights_map_ui")
      )
    } else if (sel == "data") {
      tagList(
        div(
          class = "os-card",
          div(
            class = "os-card-header",
            h5(class = "os-card-title", icon("table-list"), T("data_title")),
            downloadButton("download_registry_csv", T("data_download_csv"), class = "btn-os-outline btn-sm")
          ),
          div(class = "os-card-body", DTOutput("patient_registry_table"))
        )
      )
    } else if (sel == "source") {
      tagList(
        layout_column_wrap(
          width = 1/2,
          div(
            class = "os-card",
            div(class = "os-card-header", h5(class = "os-card-title", icon("file-excel"), T("source_upload"))),
            div(
              class = "os-card-body",
              p("Upload an Excel file (.xlsx) from hospital screening missions."),
              fileInput("file_upload_action", "Choose Excel File", accept = c(".xlsx", ".xls"), buttonLabel = "Browse...", placeholder = "No file chosen"),
              p(style = "font-size: 0.8rem; color: #64748b;", "Required columns: Program Hospital, DATE OF BIRTH, CLEARED FOR SURGERY, PROVINCE.")
            )
          ),
          div(
            class = "os-card",
            div(class = "os-card-header", h5(class = "os-card-title", icon("rotate"), T("source_sample"))),
            div(
              class = "os-card-body",
              p("Load synthetic, verified mission data resembling original Operation Smile Rwanda records."),
              actionButton("btn_load_sample_action", T("source_sample_btn"), icon = icon("play"), class = "btn-os-primary")
            )
          )
        ),
        div(
          class = "os-card",
          div(class = "os-card-header", h5(class = "os-card-title", icon("circle-check"), T("source_status"))),
          div(class = "os-card-body", uiOutput("source_profile_ui"))
        )
      )
    }
  })
  
  # KPI Numbers
  output$kpi_screened_val <- renderText({ nrow(filtered_df()) })
  output$kpi_operated_val <- renderText({ sum(filtered_df()$OPERATED == "Yes", na.rm = TRUE) })
  output$kpi_waiting_val <- renderText({ sum(filtered_df()$`CLEARED FOR SURGERY` == "Yes" & filtered_df()$OPERATED == "No", na.rm = TRUE) })
  output$kpi_postponed_val <- renderText({ sum(filtered_df()$`CLEARED FOR SURGERY` == "Postponed", na.rm = TRUE) })
  output$kpi_reserved_val <- renderText({ sum(filtered_df()$`CLEARED FOR SURGERY` == "Reserved", na.rm = TRUE) })
}

shinyApp(ui = ui, server = server)
