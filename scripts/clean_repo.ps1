# Clean repo for Vercel deployment
# Run this in PowerShell from the repository root to remove large/unneeded R artifacts
# Usage: Open PowerShell as the project user and run:
#   ./scripts/clean_repo.ps1

$items = @(
  "renv",
  "renv.lock",
  "publish",
  ".Rhistory",
  ".Rprofile",
  ".Rproj.user",
  "sample_health_data.xlsx",
  "Sample_OSR_data.xlsx",
  "vercel/export_dashboard.R",
  "README_clean.md"
)

Write-Host "The following items will be removed:" -ForegroundColor Yellow
$items | ForEach-Object { Write-Host " - $_" }

$confirm = Read-Host "Type 'yes' to proceed and delete these files/folders"
if ($confirm -ne 'yes') {
  Write-Host "Aborting. No files were removed." -ForegroundColor Cyan
  exit 0
}

foreach ($it in $items) {
  if (Test-Path $it) {
    try {
      Remove-Item -Path $it -Recurse -Force -ErrorAction Stop
      Write-Host "Deleted: $it" -ForegroundColor Green
    } catch {
      Write-Host "Failed to delete: $it - $_" -ForegroundColor Red
    }
  } else {
    Write-Host "Not found (skipped): $it" -ForegroundColor DarkYellow
  }
}

Write-Host "Cleanup complete. Verify and commit changes as needed." -ForegroundColor Green
