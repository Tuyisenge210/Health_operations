```bash
```bash
setwd("d:/USER/Programming projects/Visibles/Rwanda health operation metrics dashboard/Health_operations")
renv::restore()
shiny::runApp(".")
```
This app runs when this command is used after restoring environment where necessary
```bash
shiny::runApp(".")
```
# Health_operations — README

This repository contains the `Operation Smile Rwanda` Shiny dashboard. Below are instructions to run the app and a full changelog recording the modifications made during the current update (Feb 4, 2026).

## Quick run (local)
1. Open R or RStudio in the project root:

```r
setwd("d:/USER/Programming projects/Visibles/Rwanda health operation metrics dashboard/Health_operations")
renv::restore()   # restore project packages
shiny::runApp('.') # run the Shiny app
```

If `renv::restore()` fails due to system libraries (common for spatial packages like `sf`, `raster`, `terra`), install the required system dependencies (GDAL/PROJ) or remove those packages and reinstall.

## Vercel static deployment
The `vercel/` folder contains the static files used for deploying a snapshot of the dashboard to Vercel. Vercel cannot host R Shiny apps — this folder is a static HTML/CSS/JS snapshot for visualization only.

Files prepared for Vercel:
- `vercel/index.html` — main static page
- `vercel/styles.css` — site styles
- `vercel/logo.png` — copy your logo here for branding (not included)
- `vercel/vercel.json` — small config with routes and headers

To deploy, follow the steps in `vercel/README.md`.

## Files added or modified (summary of changes)

- Modified: `app.R`
	- Replaced an invalid UI output id in the Data Source tab (`you may see them here.` → `upload_notes`).
	- Fixed Data View rendering: consolidated into a robust `DT::renderDT()` output that ensures a plain `data.frame` is passed to DT and enabled server-side processing.
	- Added an in-server helper `generate_insights()` to produce short AI-style recommendations.
	- Added per-tab AI insights outputs and UI boxes: `insights_summary`, `insights_dashboard`, `insights_age`, `insights_map`, `insights_data`.
	- Harmonized layouts for visual consistency:
		- Summary tab: three equal columns for charts (width=4 each).
		- Dashboard tab: two-column rows (width=6) for charts; insights full-width.
		- Age Analysis tab: two-column rows for paired charts and full-width comparison chart.
	- Hardened Geographic Map update logic to guard against empty/NA metrics, invalid palette domains, and wrapped `leafletProxy` calls in `tryCatch()` to avoid crashing the app.

- Added: `vercel/index.html`, `vercel/styles.css`, `vercel/vercel.json` — static snapshot prepared for Vercel hosting.

## Where to place the logo
- For the R Markdown template: place the logo at `publish/www/logo.png` (or update the path in the Rmd).
- For the Shiny app, place the logo at `www/logo.png` (create `www/` in the app root) and update the header if you want it in-app.

## Changelog (detailed, Feb 4, 2026)

- Inspected and reviewed `app.R` to locate issues preventing startup.
- Fixed an invalid `verbatimTextOutput()` id used in the Data Source UI which prevented the help box from rendering correctly.
- Reworked Data Table rendering to use `DT::renderDT(..., server = TRUE)` and ensured the display dataset is explicitly converted to a `data.frame()` — this resolves cases where DT failed to display filtered results.
- Implemented `generate_insights()` to produce concise, contextual recommendations based on currently loaded/filtered data; hooked outputs into several tabs and added matching UI boxes.
- Harmonized UI layout sizes across `Summary`, `Dashboard`, and `Age Analysis` tabs so charts and cards align and are visually consistent.
- Hardened map update logic in `app.R`:
	- Skip updates when map data is empty.
	- Safely handle missing metric columns and NA values.
	- Ensure legend palettes have non-zero domains.
	- Wrapped `leafletProxy` in `tryCatch()` to avoid app crashes and show a non-fatal notification on failure.
- Added `vercel/export_dashboard.R` to produce a static HTML snapshot for Vercel static hosting.
- Added `publish/Operation_Smile_Rwanda_presentation.Rmd` with a larger header, logo placement, CSS and footer for publishing-ready presentation.

## Next recommended actions
1. Run `renv::restore()` and if it fails, paste the console error here so I can diagnose (common issues: missing system libs for `sf`/`raster`).
2. Place your official logo at `publish/www/logo.png` or `www/logo.png` as noted above.

Cleanup before publishing to Vercel
---------------------------------
To prepare a minimal repo for Vercel (static site only), run the cleanup script which removes large or developer-only files:

PowerShell (from project root):
```
./scripts/clean_repo.ps1
```

The script will prompt for confirmation and then remove `renv/`, `publish/`, local R artifacts, sample data files, and other non-required items.
3. If you want a live public dashboard (not static), consider deploying to `shinyapps.io` or Posit Connect; I can prepare deployment steps.

If you'd like, I can update the `app.R` header to include the logo within the Shiny UI (replace `dashboardHeader()` with a custom header) and provide the exact snippet.

----
Generated: 2026-02-04