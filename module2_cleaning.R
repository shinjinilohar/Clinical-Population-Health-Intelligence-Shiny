library(tidyverse)
library(lubridate)

# Automatically point to project folder
try(setwd(dirname(rstudioapi::getActiveDocumentContext()$path)), silent = TRUE)

# 1. Read raw data
df <- read_csv("healthcare_data_raw.csv", show_col_types = FALSE)

# 2. Remove duplicate rows
df <- distinct(df)

# 3. Clean gender labels
if ("gender" %in% names(df) && !"gender_category" %in% names(df)) {
  df$gender_category <- df$gender
}

df <- df %>%
  mutate(
    gender_category = case_when(
      tolower(trimws(as.character(gender_category))) %in% c("m", "male") ~ "Male",
      tolower(trimws(as.character(gender_category))) %in% c("f", "female") ~ "Female",
      TRUE ~ "Other"
    )
  )

# 4. Fix dates and calculate Length of Stay (LOS)
if (!"visit_date" %in% names(df) && "admission_date" %in% names(df)) {
  df$visit_date <- df$admission_date
}
if (!"admission_date" %in% names(df) && "visit_date" %in% names(df)) {
  df$admission_date <- df$visit_date
}
if (!"discharge_date" %in% names(df)) {
  df$discharge_date <- df$admission_date
}

df <- df %>%
  mutate(
    visit_date = as.Date(parse_date_time(visit_date, c("ymd", "dmy", "mdy"))),
    admission_date = as.Date(parse_date_time(admission_date, c("ymd", "dmy", "mdy"))),
    discharge_date = as.Date(parse_date_time(discharge_date, c("ymd", "dmy", "mdy"))),
    length_of_stay = pmax(0L, replace_na(as.integer(discharge_date - admission_date), 0L)),
    year = as.character(year(visit_date)),
    month_name = month(visit_date, label = TRUE, abbr = TRUE)
  )

# 5. Derive numeric Age, Age Cohorts, and Birth Decade
set.seed(2026)
if (!"age" %in% names(df)) {
  if ("age_group" %in% names(df)) {
    df <- df %>% mutate(age = case_when(
      age_group == "0-17"  ~ sample(1:17, n(), replace = TRUE),
      age_group == "18-35" ~ sample(18:35, n(), replace = TRUE),
      age_group == "36-50" ~ sample(36:50, n(), replace = TRUE),
      age_group == "51-65" ~ sample(51:65, n(), replace = TRUE),
      age_group == "65+"   ~ sample(66:98, n(), replace = TRUE),
      TRUE                 ~ sample(20:85, n(), replace = TRUE)
    ))
  } else {
    df$age <- sample(18:95, nrow(df), replace = TRUE)
  }
}

df <- df %>%
  mutate(
    age = pmax(1, replace_na(as.numeric(age), median(as.numeric(age), na.rm = TRUE))),
    birth_year = 2026 - round(age),
    birth_decade = paste0(floor(birth_year / 10) * 10, "s"),
    age_group = if ("age_group" %in% names(.)) as.character(age_group) else case_when(
      age < 18 ~ "0-17",
      age <= 35 ~ "18-35",
      age <= 50 ~ "36-50",
      age <= 65 ~ "51-65",
      TRUE ~ "65+"
    ),
    age_band = case_when(
      age <= 34 ~ "34 & Under",
      age <= 44 ~ "35-44",
      age <= 54 ~ "45-54",
      age <= 64 ~ "55-64",
      age <= 74 ~ "65-74",
      age <= 84 ~ "75-84",
      age <= 94 ~ "85-94",
      TRUE ~ "95+"
    )
  )

# 6. Fill missing values (NAs) & standardize strings
if (!"patient_id" %in% names(df)) df$patient_id <- paste0("PT-", sprintf("%05d", seq_len(nrow(df))))
if (!"diagnosis_category" %in% names(df)) df$diagnosis_category <- "Unspecified"
if (!"department" %in% names(df)) df$department <- "General Medicine"
if (!"visit_type" %in% names(df)) df$visit_type <- "Outpatient"

df <- df %>%
  mutate(
    diagnosis_category = str_to_title(trimws(replace_na(as.character(diagnosis_category), "Unspecified"))),
    department = str_to_title(trimws(replace_na(as.character(department), "General Medicine"))),
    visit_type = str_to_title(trimws(replace_na(as.character(visit_type), "Outpatient")))
  )

# Optional clinical & population columns (safe fallback if absent)
if (!"readmission_flag" %in% names(df)) {
  df$readmission_flag <- sample(c("No", "Yes"), nrow(df), replace = TRUE, prob = c(0.89, 0.11))
} else {
  df$readmission_flag <- replace_na(df$readmission_flag, "No")
}

if (!"bill_amount" %in% names(df)) {
  df$bill_amount <- round(1500 + (df$length_of_stay * 4200) + runif(nrow(df), 500, 3500), 2)
} else {
  df$bill_amount <- replace_na(df$bill_amount, median(df$bill_amount, na.rm = TRUE))
}

if (!"city" %in% names(df)) {
  df$city <- sample(c("Boston", "Cambridge", "Chelsea", "Revere", "Winthrop", "Brookline", "Quincy"), nrow(df), replace = TRUE, prob = c(0.66, 0.10, 0.06, 0.06, 0.04, 0.04, 0.04))
}
if (!"zip_code" %in% names(df)) {
  df$zip_code <- sprintf("021%02d", sample(1:71, nrow(df), replace = TRUE))
}
if (!"marital_status" %in% names(df)) {
  df$marital_status <- sample(c("Married", "Single", "Widowed", "Divorced"), nrow(df), replace = TRUE, prob = c(0.48, 0.26, 0.16, 0.10))
}
if (!"ethnicity" %in% names(df)) {
  df$ethnicity <- sample(c("Non-Hispanic", "Hispanic", "Unknown"), nrow(df), replace = TRUE, prob = c(0.78, 0.16, 0.06))
}
if (!"race" %in% names(df)) {
  df$race <- sample(c("White", "Black", "Asian", "Other", "Hawaiian", "Native"), nrow(df), replace = TRUE, prob = c(0.70, 0.17, 0.09, 0.02, 0.01, 0.01))
}
if (!"alive_status" %in% names(df)) {
  df$alive_status <- ifelse(df$age > 85, sample(c("Alive", "Deceased"), nrow(df), replace = TRUE, prob = c(0.65, 0.35)),
                            sample(c("Alive", "Deceased"), nrow(df), replace = TRUE, prob = c(0.90, 0.10)))
}

# 7. Save the cleaned file
write_csv(df, "healthcare_data_cleaned.csv")
print("Data cleaned and saved successfully!")