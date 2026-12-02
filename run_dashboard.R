# ==========================================
# Operation Smile Rwanda - Dashboard Launcher
# Usage:
#   Rscript --vanilla run_dashboard.R
#   or in R / RStudio: source("run_dashboard.R")
# ==========================================

user_lib <- Sys.getenv("R_LIBS_USER")
if (nzchar(user_lib) && dir.exists(user_lib)) {
  .libPaths(unique(c(.libPaths(), user_lib)))
}

required_pkgs <- c(
  "shiny", "shinydashboard", "readxl", "dplyr",
  "ggplot2", "plotly", "DT", "lubridate", "scales", "htmltools"
)

missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop(
    "Missing required R packages: ", paste(missing_pkgs, collapse = ", "),
    "\nInstall them with: install.packages(c(",
    paste(sprintf("'%s'", missing_pkgs), collapse = ", "), "))"
  )
}

port <- as.integer(Sys.getenv("SHINY_PORT", unset = "3838"))
if (is.na(port) || port <= 0) port <- 3838L

launch_browser <- interactive() || tolower(Sys.getenv("SHINY_LAUNCH_BROWSER", unset = "true")) == "true"

message("Starting Operation Smile Rwanda Health Operations Dashboard on http://127.0.0.1:", port)
shiny::runApp(
  appDir = ".",
  host = "127.0.0.1",
  port = port,
  launch.browser = launch_browser
)
