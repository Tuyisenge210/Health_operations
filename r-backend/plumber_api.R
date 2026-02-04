# plumber_api.R
# Example Plumber API exposing R analysis endpoints.
# Note: Vercel cannot host Plumber. Host this on a server (DigitalOcean, Heroku, Posit, etc.)

# Install plumber package if needed:
# install.packages('plumber')

library(plumber)
library(jsonlite)

#* Return full patients dataset (generated file)
#* @get /patients
function(req, res){
  data_file <- 'vercel/data/patients.json'
  if (!file.exists(data_file)) {
    res$status <- 404
    return(list(error = 'Patients data not found. Run generate_sample_data.R first.'))
  }
  readLines(data_file, warn = FALSE) %>% paste(collapse = '\n')
}

#* Return summary by province
#* @get /summary/province
function(req, res){
  data_file <- 'vercel/data/summary_by_province.json'
  if (!file.exists(data_file)) {
    res$status <- 404
    return(list(error = 'Summary file not found.'))
  }
  readLines(data_file, warn = FALSE) %>% paste(collapse = '\n')
}

# To run: R -e "pr <- plumber::plumb('r-backend/plumber_api.R'); pr$run(port=8000, host='0.0.0.0')"
