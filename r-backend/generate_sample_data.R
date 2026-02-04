# generate_sample_data.R
# Generates sample datasets and writes JSON files into vercel/data/

# Install dependencies if missing (uncomment to run interactively)
# install.packages(c('jsonlite','dplyr','lubridate'))

library(jsonlite)
library(dplyr)
library(lubridate)

set.seed(123)

n <- 150
provinces <- c("Kigali", "Northern", "Southern", "Eastern", "Western")
hospitals <- c("BUSHENGE", "KIBUYE", "RWINKWAVU", "BUTARO", "KIREHE")
conditions <- c("Contracture", "Cleft", "Mass Excision", "Keloids", "Other")
procedures <- c("Cleft Lip Repair", "Contracture Release", "Mass Excision","Keloid Excision", "Scar Revision")

sample_df <- data.frame(
  program_hospital = sample(hospitals, n, replace = TRUE),
  redcap = paste0("RDC", sprintf("%05d", 1:n)),
  first_name = paste0("Patient_", 1:n),
  last_name = paste0("Last_", 1:n),
  gender = sample(c("F", "M"), n, replace = TRUE, prob = c(0.42, 0.58)),
  cleared = sample(c("Yes","No","Postponed"), n, replace = TRUE, prob = c(0.6,0.25,0.15)),
  dob = sample(seq(as.Date('1960-01-01'), as.Date('2024-12-31'), by = 'day'), n, replace = TRUE),
  province = sample(provinces, n, replace = TRUE),
  weight = round(runif(n,45,95),1),
  height = round(runif(n,150,185),1),
  condition = sample(conditions, n, replace = TRUE),
  procedure = sample(procedures, n, replace = TRUE),
  procedure_date = sample(seq(as.Date('2023-01-01'), as.Date('2025-01-15'), by = 'day'), n, replace = TRUE),
  travel_hours = round(runif(n,0.5,12),1),
  stringsAsFactors = FALSE
)

# Derived fields
sample_df <- sample_df %>%
  mutate(age_years = as.numeric(difftime(Sys.Date(), dob, units = 'days'))/365.25,
         age_group = case_when(
           age_years < 5 ~ '0-4',
           age_years < 15 ~ '5-14',
           age_years < 25 ~ '15-24',
           TRUE ~ '25+'
         ),
         operated = ifelse(cleared == 'Yes' & !is.na(procedure_date), 'Yes', 'No')
  )

# Summaries
summary_by_province <- sample_df %>%
  group_by(province) %>%
  summarise(patients = n(), operated = sum(operated == 'Yes')) %>%
  arrange(desc(patients))

condition_counts <- sample_df %>% count(condition) %>% arrange(desc(n))

# Ensure vercel/data exists
dir.create('vercel/data', recursive = TRUE, showWarnings = FALSE)

write_json(sample_df, path = 'vercel/data/patients.json', pretty = TRUE, auto_unbox = TRUE)
write_json(summary_by_province, path = 'vercel/data/summary_by_province.json', pretty = TRUE, auto_unbox = TRUE)
write_json(condition_counts, path = 'vercel/data/condition_counts.json', pretty = TRUE, auto_unbox = TRUE)

cat('Wrote vercel/data/patients.json, summary_by_province.json, condition_counts.json\n')
