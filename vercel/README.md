Deploying to Vercel

This folder contains a static snapshot of the Operation Smile Rwanda dashboard suitable for deploying to Vercel.

Files:
- `index.html` — main static HTML page (includes Plotly charts and a Leaflet map populated with sample data in JavaScript).
- `styles.css` — styling used by `index.html`.
- `logo.png` — please copy your official logo into this folder (file name: `logo.png`).

To deploy:
1. Copy the entire `vercel/` folder to the root of a Git repo (or point Vercel to this folder as the publish directory).
2. Ensure `logo.png` is present.
3. On Vercel, create a new project and point the project to the repository (or drag & drop the `vercel` folder in the Dashboard).
4. Set the root/publish directory to `/` (if deploying only the `vercel` folder) or to `vercel` if repository root contains other files.

Notes:
- This is a static snapshot using sample data. For live R interactivity, deploy the original Shiny app to a Shiny host (shinyapps.io or Posit Connect). Vercel cannot run R apps.
