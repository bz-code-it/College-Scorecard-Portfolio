# ---- 0. Header: purpose, data source + release, date ----
# License: http://www.opendefinition.org/licenses/cc-by, public
# Published: September 1, 2026
# Publisher: U.S. Department of Education
# Source: https://catalog.data.gov/dataset/college-scorecard
# Accessed: December 10, 2026

# ---- 1. Libraries ----
library(tidyverse)

# ---- 2. Read institution file ----
inst_cols <- c('UNITID', 'INSTNM', 'CITY', 'STABBR', 'LATITUDE', 'LONGITUDE', 'CONTROL', 
               'PREDDEG', 'UGDS', 'PCTPELL', 'MD_EARN_WNE_P10', 'GRAD_DEBT_MDN', 'TUITIONFEE_IN')

na_markers <- c('NULL', 'PS', 'PrivacySuppressed', 'NA')

inst_data <- read_csv('data-raw/Most-Recent-Cohorts-Institution.csv',
                      na = na_markers,
                      col_select = all_of(inst_cols))
glimpse(inst_data)

# ---- 3. Read field-of-study file ----
field_of_study_cols <- c('UNITID', 'CIPCODE', 'CIPDESC', 'CREDLEV', 
                         'CREDDESC', 'EARN_MDN_1YR', 'EARN_COUNT_WNE_1YR')

field_of_study_data <- read_csv('data-raw/Most-Recent-Cohorts-Field-of-Study.csv',
                                na = na_markers,
                                col_select = all_of(field_of_study_cols),
                                col_types = cols(CIPCODE = col_character()))

glimpse(field_of_study_data)

# ---- 4. Clean & recode ----
inst_data <- inst_data |>
  mutate(degree_awarded = case_when(
           PREDDEG == 0 ~ 'Not Classified',
           PREDDEG == 1 ~ 'Certificate',
           PREDDEG == 2 ~ "Associate's",
           PREDDEG == 3 ~ "Bachelor's",
           PREDDEG == 4 ~ 'Graduate Only'),
         school_type = case_when(
           CONTROL == 1 ~ 'Public',
           CONTROL == 2 ~ 'Private Nonprofit',
           CONTROL == 3 ~ 'Private For-Profit'),
         debt_vs_earning = GRAD_DEBT_MDN / MD_EARN_WNE_P10)

inst_filtered <- inst_data |>
  drop_na(GRAD_DEBT_MDN, MD_EARN_WNE_P10)

nrow(inst_data)
nrow(inst_filtered)
count(inst_filtered, degree_awarded)
count(inst_filtered, school_type)

field_of_study_data <- field_of_study_data |>
  mutate(CIPDESC = str_remove(CIPDESC, '\\.$')) |>
  drop_na(EARN_MDN_1YR)

nrow(field_of_study_data)
glimpse(field_of_study_data)

# ---- 5. Join ----
inst_data_cols <- inst_data |>
  select(UNITID, INSTNM, CITY, STABBR, LATITUDE, LONGITUDE, school_type)

programs <- left_join(field_of_study_data, inst_data_cols, by = 'UNITID')

nrow(programs)
count(programs, is.na(LATITUDE))
programs |> filter(CREDDESC == "Bachelor's Degree" & !is.na(LATITUDE))

# ---- 6. Write cleaned file(s) to dashboard/data/ ----
write_csv(inst_filtered, 'dashboard/data/institutions_cleaned.csv')
write_csv(programs, 'dashboard/data/programs_cleaned.csv')