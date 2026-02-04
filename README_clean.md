# Health_operations — README

Overview
--------

This repository contains the `Operation Smile Rwanda` Shiny dashboard (R runtime) and a static snapshot prepared for Vercel (static hosting). The Shiny app runs locally in R; the `vercel/` folder contains static assets (HTML/CSS/JS) you can deploy to Vercel for visualizing a snapshot of the dashboard.

Quick run (local)
------------------

Open R or RStudio in the project root and run:

```r
setwd("d:/USER/Programming projects/Visibles/Rwanda health operation metrics dashboard/Health_operations")
renv::restore()   # restore project packages
shiny::runApp('.') # run the Shiny app
```

If `renv::restore()` fails due to system libraries (common for spatial packages like `sf`, `raster`, `terra`), install the required system dependencies (GDAL/PROJ) or remove those packages and reinstall.

Vercel static deployment
------------------------

The `vercel/` folder contains the static files used for deploying a snapshot of the dashboard to Vercel. Vercel cannot run R Shiny apps — this folder is a static HTML/CSS/JS snapshot for visualization only.

Files prepared for Vercel:

- `vercel/index.html` — main static page
- `vercel/styles.css` — site styles
- `vercel/logo.svg` — placeholder logo included (replace with your official `logo.png` or `logo.svg` for branding)
- `vercel/vercel.json` — small config with routes and headers

To deploy, follow the steps in `vercel/README.md`.

Files changed / removed
----------------------

- Modified: `app.R`
  - Header updated to include a prominent logo and larger title (uses `www/logo.svg` or `www/logo.png`).
  - Fixed data-table rendering with a robust `DT::renderDT()` implementation.
  - Added `generate_insights()` and per-tab `insights_*` outputs to show quick recommendations.
  - Harmonized layouts for Summary, Dashboard and Age Analysis tabs for visual consistency.
  - Hardened map update logic to avoid crashes on empty/NA data.

- Removed: R export artifacts and publishing Rmd to keep the repo focused on the app and the Vercel snapshot.

Where to place the logo
----------------------

- For the Shiny app (local): place the official logo at `www/logo.png` (or `www/logo.svg`). A placeholder `www/logo.svg` was added; replace with the real asset.
- For the static Vercel site: replace `vercel/logo.svg` with your official `logo.png` or `logo.svg`.

Changelog (high-level)
----------------------

- Inspected and updated `app.R` to improve robustness and layout.
- Added AI-style insights displayed per tab.
- Created a static snapshot suitable for Vercel hosting and added configuration `vercel/vercel.json`.
- Removed unneeded R exporter and publishing files.

Next steps (recommended)
------------------------

1. Replace placeholder logos:
   - `www/logo.svg` (for the Shiny app header)
   - `vercel/logo.svg` (for the static site)
2. To publish a static snapshot on Vercel, push the `vercel/` folder contents to a Git repo and point Vercel to that folder (see `vercel/README.md`).
3. If you want a live Shiny-hosted dashboard (not static), consider deploying the app to `shinyapps.io` or Posit Connect; I can prepare deployment steps.

If you want, I can now:

- Replace the placeholder logos with your uploaded images.
- Prepare a short deploy checklist for Vercel and optionally create a `vercel.json` ruleset (already added).
- Help troubleshoot `renv::restore()` errors if they appear when you run it locally.

Generated: 2026-02-04
