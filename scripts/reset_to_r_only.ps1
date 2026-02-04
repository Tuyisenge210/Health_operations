<#
Reset repository to R-only files.
This script will delete non-R files/folders and keep core R project files:
- Kept: app.R, Health_operations.Rproj, renv/, renv.lock, www/, r-backend/, publish/ (if present)
- Removed: .github/, vercel/, scripts/ (except this script), .vscode/, .Rhistory, .Rprofile, .Rproj.user/, README_clean.md, sample_health_data.xlsx, Sample_OSR_data.xlsx

Run from project root in PowerShell:
  ./scripts/reset_to_r_only.ps1

Type 'yes' when prompted to proceed.
#>

$items = @(
  '.github',
  'vercel',
  'scripts',
  '.vscode',
  '.Rhistory',
  '.Rprofile',
  '.Rproj.user',
  'README_clean.md',
  'sample_health_data.xlsx',
  'Sample_OSR_data.xlsx'
)

Write-Host "This will remove non-R files/folders to leave a minimal R project:" -ForegroundColor Yellow
$items | ForEach-Object { Write-Host " - $_" }

$confirm = Read-Host "Type 'yes' to proceed"
if ($confirm -ne 'yes') {
  Write-Host "Aborting. No changes made." -ForegroundColor Cyan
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

Write-Host "Cleanup finished. Review remaining files and commit changes if satisfied." -ForegroundColor Green
