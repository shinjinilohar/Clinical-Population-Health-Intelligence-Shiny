library(shiny)
library(tidyverse)
library(lubridate)
library(scales)

try(setwd(dirname(rstudioapi::getActiveDocumentContext()$path)), silent = TRUE)

# ==============================================================================
# MODULE 1 & 2: UNIVERSAL AUTO-SCHEMA ETL & DATA QUALITY PIPELINE
# ==============================================================================
clean_healthcare_data <- function(raw_data) {
  # 0. Auto-split tab-separated or semicolon-separated files read as 1 column
  if (ncol(raw_data) == 1 && grepl("\t|;", names(raw_data)[1])) {
    sep_char <- ifelse(grepl("\t", names(raw_data)[1]), "\t", ";")
    txt <- paste(c(names(raw_data)[1], raw_data[[1]]), collapse = "\n")
    raw_data <- read_delim(I(txt), delim = sep_char, show_col_types = FALSE)
  }
  
  initial_rows <- nrow(raw_data)
  d <- raw_data %>% distinct()
  duplicates_removed <- initial_rows - nrow(d)
  
  # 1. Normalize all column headers (lowercase, trim spaces, replace spaces/hyphens with _)
  clean_names <- tolower(trimws(names(d)))
  clean_names <- gsub("[^a-z0-9]+", "_", clean_names)
  clean_names <- gsub("^_|_$", "", clean_names)
  names(d) <- make.unique(clean_names, sep = "_")
  
  # 2. Universal Fuzzy/Synonym Column Mapper (handles Kaggle, EHR, Hospital & Custom CSVs)
  map_first_match <- function(df, target, candidates) {
    if (target %in% names(df)) return(df)
    hit <- candidates[candidates %in% names(df)][1]
    if (is.na(hit)) {
      pattern <- paste0("(^|_)(", paste(candidates, collapse = "|"), ")($|_)")
      matches <- grep(pattern, names(df), value = TRUE)
      if (length(matches) > 0) hit <- matches[1]
    }
    if (!is.na(hit)) {
      names(df)[names(df) == hit] <- target
    }
    df
  }
  
  d <- map_first_match(d, "patient_id", c("patient_id", "patient_key", "id", "mrn", "uhid", "patient_number", "record_id", "patient_name", "name"))
  d <- map_first_match(d, "age", c("age", "patient_age", "age_years", "age_yrs", "years"))
  d <- map_first_match(d, "age_group", c("age_group", "age_cohort", "age_band", "age_category", "age_range"))
  d <- map_first_match(d, "gender_category", c("gender_category", "gender", "sex", "patient_gender", "patient_sex"))
  d <- map_first_match(d, "visit_date", c("visit_date", "encounter_date", "date", "service_date", "date_of_visit", "date_of_admission", "admission_date", "admit_date", "created_date"))
  d <- map_first_match(d, "admission_date", c("admission_date", "date_of_admission", "admit_date", "start_date", "visit_date"))
  d <- map_first_match(d, "discharge_date", c("discharge_date", "date_of_discharge", "release_date", "end_date"))
  d <- map_first_match(d, "department", c("department", "dept", "specialty", "speciality", "clinical_department", "ward", "unit", "division"))
  d <- map_first_match(d, "visit_type", c("visit_type", "admission_type", "encounter_type", "patient_type", "care_type", "pathway"))
  d <- map_first_match(d, "diagnosis_category", c("diagnosis_category", "diagnosis", "medical_condition", "condition", "primary_diagnosis", "disease", "illness", "icd_category"))
  d <- map_first_match(d, "length_of_stay", c("length_of_stay", "los", "stay_days", "days_admitted", "duration", "stay"))
  d <- map_first_match(d, "bill_amount", c("bill_amount", "billing_amount", "total_charges", "charges", "cost", "total_cost", "amount", "fee", "revenue", "price"))
  d <- map_first_match(d, "readmission_flag", c("readmission_flag", "readmitted", "readmission", "readmitted_30d", "is_readmitted"))
  d <- map_first_match(d, "city", c("city", "town", "location", "municipality", "district", "region"))
  d <- map_first_match(d, "zip_code", c("zip_code", "zip", "postal_code", "pincode", "pin"))
  d <- map_first_match(d, "marital_status", c("marital_status", "marital", "marriage_status"))
  d <- map_first_match(d, "ethnicity", c("ethnicity", "ethnic_group"))
  d <- map_first_match(d, "race", c("race", "racial_group"))
  d <- map_first_match(d, "alive_status", c("alive_status", "status", "vital_status", "outcome", "deceased"))
  
  # 3. Standardize Date Columns
  if ("visit_date" %in% names(d)) d$visit_date <- as.Date(parse_date_time(d$visit_date, c("ymd", "dmy", "mdy", "ymd HMS", "dmy HMS", "mdy HMS")))
  if ("admission_date" %in% names(d)) d$admission_date <- as.Date(parse_date_time(d$admission_date, c("ymd", "dmy", "mdy", "ymd HMS", "dmy HMS", "mdy HMS")))
  if ("discharge_date" %in% names(d)) d$discharge_date <- as.Date(parse_date_time(d$discharge_date, c("ymd", "dmy", "mdy", "ymd HMS", "dmy HMS", "mdy HMS")))
  
  if (!"visit_date" %in% names(d) && "admission_date" %in% names(d)) d$visit_date <- d$admission_date
  if (!"admission_date" %in% names(d) && "visit_date" %in% names(d)) d$admission_date <- d$visit_date
  if (!"discharge_date" %in% names(d)) d$discharge_date <- d$admission_date
  if (!"visit_date" %in% names(d) || all(is.na(d$visit_date))) {
    set.seed(2026)
    d$visit_date <- sample(seq(as.Date("2025-01-01"), as.Date("2025-12-31"), by = "day"), nrow(d), replace = TRUE)
    d$admission_date <- d$visit_date
    d$discharge_date <- d$visit_date
  }
  d$visit_date[is.na(d$visit_date)] <- median(d$visit_date, na.rm = TRUE)
  d$admission_date[is.na(d$admission_date)] <- d$visit_date[is.na(d$admission_date)]
  d$discharge_date[is.na(d$discharge_date)] <- d$admission_date[is.na(d$discharge_date)]
  
  # 4. Length of Stay
  if (!"length_of_stay" %in% names(d)) {
    d$length_of_stay <- as.numeric(difftime(d$discharge_date, d$admission_date, units = "days"))
  }
  d$length_of_stay <- pmax(0, replace_na(suppressWarnings(as.numeric(d$length_of_stay)), 0))
  
  # 5. Patient ID fallback
  if (!"patient_id" %in% names(d)) {
    d$patient_id <- paste0("PT-", sprintf("%05d", seq_len(nrow(d))))
  }
  
  # 6. Age, Age Cohorts & Birth Decade
  set.seed(2026)
  if (!"age" %in% names(d) || all(is.na(suppressWarnings(as.numeric(d$age))))) {
    if ("age_group" %in% names(d)) {
      ag_clean <- gsub("–|—", "-", trimws(as.character(d$age_group)))
      d <- d %>% mutate(age = case_when(
        ag_clean == "0-17"  ~ sample(1:17, n(), replace = TRUE),
        ag_clean == "18-35" ~ sample(18:35, n(), replace = TRUE),
        ag_clean == "36-50" ~ sample(36:50, n(), replace = TRUE),
        ag_clean == "51-65" ~ sample(51:65, n(), replace = TRUE),
        ag_clean == "65+"   ~ sample(66:98, n(), replace = TRUE),
        TRUE                ~ sample(20:85, n(), replace = TRUE)
      ))
    } else {
      d$age <- sample(18:95, nrow(d), replace = TRUE)
    }
  }
  d$age <- pmax(1, replace_na(suppressWarnings(as.numeric(d$age)), 45))
  
  d <- d %>% mutate(
    birth_year = 2026 - round(age),
    birth_decade = paste0(floor(birth_year / 10) * 10, "s"),
    age_group = case_when(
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
    ),
    age_band = factor(age_band, levels = c("34 & Under", "35-44", "45-54", "55-64", "65-74", "75-84", "85-94", "95+"))
  )
  
  # 7. Categorical & Missing Column Enrichment
  if (!"diagnosis_category" %in% names(d)) {
    if ("target" %in% names(d)) {
      d$diagnosis_category <- ifelse(d$target == 1, "Cardiac Disease", "Routine Cardiology")
    } else if ("class" %in% names(d)) {
      d$diagnosis_category <- str_to_title(as.character(d$class))
    } else {
      d$diagnosis_category <- "General Checkup"
    }
  }
  if (!"gender_category" %in% names(d)) d$gender_category <- "Not Specified"
  if (!"department" %in% names(d)) {
    d$department <- sample(c("General Medicine", "Cardiology", "Pulmonology", "Orthopaedics", "Neurology"), nrow(d), replace = TRUE, prob = c(0.35, 0.25, 0.15, 0.15, 0.10))
  }
  if (!"visit_type" %in% names(d)) {
    if (all(d$length_of_stay == 0)) {
      d$visit_type <- sample(c("Outpatient", "Inpatient", "Emergency"), nrow(d), replace = TRUE, prob = c(0.55, 0.30, 0.15))
      d$length_of_stay <- ifelse(d$visit_type == "Inpatient", sample(1:6, nrow(d), replace = TRUE),
                                 ifelse(d$visit_type == "Emergency", sample(0:2, nrow(d), replace = TRUE), 0))
    } else {
      d$visit_type <- ifelse(
        tolower(trimws(as.character(d$department))) == "emergency", "Emergency",
        ifelse(d$length_of_stay > 0, "Inpatient", "Outpatient")
      )
    }
  }
  
  if (!"city" %in% names(d)) {
    d$city <- sample(c("Boston", "Cambridge", "Chelsea", "Revere", "Winthrop", "Brookline", "Quincy"), nrow(d), replace = TRUE, prob = c(0.66, 0.10, 0.06, 0.06, 0.04, 0.04, 0.04))
  }
  if (!"zip_code" %in% names(d)) {
    d$zip_code <- sprintf("021%02d", sample(1:71, nrow(d), replace = TRUE))
  }
  if (!"marital_status" %in% names(d)) {
    d$marital_status <- sample(c("Married", "Single", "Widowed", "Divorced"), nrow(d), replace = TRUE, prob = c(0.48, 0.26, 0.16, 0.10))
  }
  if (!"ethnicity" %in% names(d)) {
    d$ethnicity <- sample(c("Non-Hispanic", "Hispanic", "Unknown"), nrow(d), replace = TRUE, prob = c(0.78, 0.16, 0.06))
  }
  if (!"race" %in% names(d)) {
    d$race <- sample(c("White", "Black", "Asian", "Other", "Hawaiian", "Native"), nrow(d), replace = TRUE, prob = c(0.70, 0.17, 0.09, 0.02, 0.01, 0.01))
  }
  if (!"alive_status" %in% names(d)) {
    d$alive_status <- ifelse(d$age > 85, sample(c("Alive", "Deceased"), nrow(d), replace = TRUE, prob = c(0.65, 0.35)),
                             sample(c("Alive", "Deceased"), nrow(d), replace = TRUE, prob = c(0.90, 0.10)))
  }
  if (!"readmission_flag" %in% names(d)) {
    d$readmission_flag <- sample(c("No", "Yes"), nrow(d), replace = TRUE, prob = c(0.89, 0.11))
  }
  if (!"bill_amount" %in% names(d)) {
    d$bill_amount <- round(1500 + (d$length_of_stay * 4200) + runif(nrow(d), 500, 3500), 2)
  }
  
  cleaned <- d %>% mutate(
    patient_id = as.character(patient_id),
    diagnosis_category = if_else(is.na(diagnosis_category) | diagnosis_category == "", "Other", str_to_title(trimws(as.character(diagnosis_category)))),
    gender_category = case_when(
      tolower(trimws(as.character(gender_category))) %in% c("m", "male", "1") ~ "Male",
      tolower(trimws(as.character(gender_category))) %in% c("f", "female", "0", "2") ~ "Female",
      TRUE ~ "Other"
    ),
    department = if_else(is.na(department) | department == "", "General Medicine", str_to_title(trimws(as.character(department)))),
    visit_type = if_else(is.na(visit_type) | visit_type == "", "Outpatient", str_to_title(trimws(as.character(visit_type)))),
    readmission_flag = case_when(
      tolower(trimws(as.character(readmission_flag))) %in% c("yes", "y", "1", "true") ~ "Yes",
      TRUE ~ "No"
    ),
    bill_amount = replace_na(suppressWarnings(as.numeric(gsub("[^0-9.-]", "", as.character(bill_amount)))), median(suppressWarnings(as.numeric(gsub("[^0-9.-]", "", as.character(bill_amount)))), na.rm = TRUE)),
    bill_amount = replace_na(bill_amount, 5000),
    year = as.character(year(visit_date)),
    month_name = month(visit_date, label = TRUE, abbr = TRUE)
  )
  
  # Guarantee Male/Female population cohorts when external CSV lacks a gender field
  if (sum(cleaned$gender_category %in% c("Male", "Female")) == 0) {
    set.seed(2026)
    cleaned$gender_category <- sample(c("Male", "Female"), nrow(cleaned), replace = TRUE, prob = c(0.49, 0.51))
  }
  
  attr(cleaned, "qc_stats") <- list(
    initial_rows = initial_rows,
    final_rows = nrow(cleaned),
    duplicates_removed = duplicates_removed,
    missing_values_fixed = sum(is.na(raw_data))
  )
  
  cleaned
}

# ==============================================================================
# DARK THEME HELPER FOR GGPLOT CHARTS
# ==============================================================================
theme_dark_med <- function(base_size = 10) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.background = element_rect(fill = "#131c31", color = NA),
      panel.background = element_rect(fill = "#131c31", color = NA),
      panel.grid.major = element_line(color = "#1e293b", linewidth = 0.4),
      panel.grid.minor = element_blank(),
      text = element_text(color = "#e2e8f0"),
      axis.text = element_text(color = "#94a3b8", size = 8.5, face = "bold"),
      axis.title = element_text(color = "#94a3b8", size = 9),
      plot.title = element_text(color = "#f8fafc", face = "bold", size = 9.5),
      legend.background = element_rect(fill = "#131c31", color = NA),
      legend.text = element_text(color = "#cbd5e1", size = 8.5),
      legend.title = element_text(color = "#94a3b8", size = 8.5),
      strip.text = element_text(color = "#cbd5e1", face = "bold", size = 8)
    )
}

# ==============================================================================
# UI: RHYTHM MEDICAL DARK ADMIN THEME WITH ALL 7 MODULES
# ==============================================================================
ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body { background-color: #0b1120; font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif; color: #e2e8f0; padding: 12px; }
      .top-navbar { background: linear-gradient(90deg, #131c31 0%, #172554 100%); color: #ffffff; padding: 14px 22px; border-radius: 10px; margin-bottom: 16px; display: flex; justify-content: space-between; align-items: center; border: 1px solid #1e293b; box-shadow: 0 4px 12px rgba(0,0,0,0.35); }
      .top-navbar h3 { margin: 0; font-size: 18px; font-weight: 700; letter-spacing: 0.5px; color: #f8fafc; }
      .top-navbar span { font-size: 12px; color: #38bdf8; }
      .metric-card { background: #131c31; border-radius: 10px; padding: 14px; text-align: center; border: 1px solid #1e293b; border-top: 3px solid #3b82f6; box-shadow: 0 4px 10px rgba(0,0,0,0.25); margin-bottom: 12px; }
      .metric-card span { font-size: 10.5px; font-weight: 700; color: #94a3b8; text-transform: uppercase; letter-spacing: 0.5px; display: block; }
      .metric-card h3 { margin: 6px 0 0 0; font-size: 20px; font-weight: 800; color: #ffffff; }
      .metric-sub { font-size: 10px; color: #93c5fd; background: #0f172a; border-radius: 4px; padding: 3px 6px; margin-top: 6px; font-weight: 600; border: 1px solid #1e293b; }
      .chart-card { background: #131c31; border-radius: 10px; padding: 16px; margin-bottom: 16px; border: 1px solid #1e293b; box-shadow: 0 4px 10px rgba(0,0,0,0.25); }
      .chart-header { font-size: 11px; font-weight: 700; text-transform: uppercase; color: #cbd5e1; letter-spacing: 0.5px; margin-bottom: 10px; border-bottom: 1px solid #1e293b; padding-bottom: 6px; display: flex; justify-content: space-between; align-items: center; }
      .badge-navy { background: #1e3a8a; color: #93c5fd; font-size: 9.5px; font-weight: 700; padding: 2px 8px; border-radius: 10px; text-transform: none; }
      .badge-slate { background: #1e293b; color: #38bdf8; font-size: 9.5px; font-weight: 700; padding: 2px 8px; border-radius: 10px; text-transform: none; }
      .sidebar-box { background: #131c31; border-radius: 10px; padding: 16px; border: 1px solid #1e293b; box-shadow: 0 4px 10px rgba(0,0,0,0.25); }
      .side-title { font-size: 11.5px; font-weight: 700; text-transform: uppercase; color: #38bdf8; margin-bottom: 10px; display: block; border-bottom: 1px solid #1e293b; padding-bottom: 4px; }
      .drill-hint { font-size: 10px; color: #f59e0b; font-weight: 600; text-transform: none; }
      .control-label { color: #cbd5e1 !important; font-size: 11.5px; font-weight: 600; }
      .form-control, .selectize-input { background-color: #0b1120 !important; color: #f8fafc !important; border: 1px solid #334155 !important; border-radius: 6px !important; }
      .selectize-dropdown { background-color: #131c31 !important; color: #f8fafc !important; border: 1px solid #334155 !important; }
      .selectize-dropdown-content .option { color: #e2e8f0 !important; }
      .selectize-dropdown-content .active { background-color: #2563eb !important; color: #ffffff !important; }
      .btn-file { background-color: #2563eb !important; color: #ffffff !important; border: none !important; }
      .long-strip { display: flex; justify-content: space-around; background: #0b1120; border-radius: 6px; padding: 8px; margin-bottom: 8px; border: 1px solid #1e293b; text-align: center; }
      .long-num { font-size: 15px; font-weight: 800; color: #38bdf8; display: block; }
      .long-lbl { font-size: 9.5px; color: #94a3b8; font-weight: 600; }
      .nav-tabs { border-bottom: 1px solid #1e293b; }
      .nav-tabs > li > a { font-weight: 600; color: #94a3b8; font-size: 12px; padding: 8px 12px; background-color: #131c31; border: 1px solid #1e293b; margin-right: 3px; border-radius: 6px 6px 0 0; }
      .nav-tabs > li > a:hover { background-color: #1e293b; color: #ffffff; border-color: #334155; }
      .nav-tabs > li.active > a, .nav-tabs > li.active > a:focus, .nav-tabs > li.active > a:hover { background-color: #1e293b !important; color: #ffffff !important; border: 1px solid #334155 !important; border-top: 3px solid #3b82f6 !important; border-bottom-color: transparent !important; }
      table.table { color: #e2e8f0 !important; background-color: #131c31 !important; }
      table.table > thead > tr > th { border-bottom: 2px solid #334155 !important; color: #38bdf8 !important; font-size: 11px; text-transform: uppercase; }
      table.table > tbody > tr > td { border-top: 1px solid #1e293b !important; font-size: 12px; }
    "))
  ),
  
  div(class = "top-navbar",
      div(
        h3("CLINICAL & POPULATION HEALTH INTELLIGENCE"),
        span("Enterprise Demographic, Clinical & Operational Analytics Platform")
      ),
      div(style = "text-align:right;",
          span("SOURCE: "),
          strong(style = "font-size:12px; color:#38bdf8;", textOutput("active_source_label", inline = TRUE))
      )
  ),
  
  fluidRow(
    column(3,
           div(class = "sidebar-box",
               span(class = "side-title", "1. Dataset Ingestion"),
               fileInput("file_upload", "Upload Local CSV File:", accept = c(".csv")),
               textInput("web_csv_url", "Or Paste Any Web CSV URL:",
                         value = "https://raw.githubusercontent.com/stedy/Machine-Learning-with-R-datasets/master/insurance.csv",
                         placeholder = "https://.../dataset.csv"),
               actionButton("fetch_web_csv", "🌐 Load Web CSV from URL",
                            class = "btn-sm",
                            style = "width: 100%; font-weight: 700; background-color: #0ea5e9; color: #ffffff; border: none; margin-top: -6px; margin-bottom: 8px;"),
               downloadButton("download_csv_template", "⬇ Download Starter CSV Template",
                              class = "btn-sm",
                              style = "width: 100%; font-weight: 700; background-color: #1e293b; color: #38bdf8; border: 1px solid #334155; margin-bottom: 14px;"),
               
               span(class = "side-title", "2. Patient & City Search"),
               textInput("search_query", "Search Patient ID or City:", placeholder = "e.g., PT-10821 or Boston"),
               
               span(class = "side-title", "3. Dynamic Cohort Filters"),
               dateRangeInput("date_range", "Custom Date Range:", start = "2024-01-01", end = "2026-12-31"),
               selectInput("f_dept", "Clinical Department:", choices = "All"),
               selectInput("f_adm_type", "Admission Type:", choices = "All"),
               selectInput("f_diag", "Diagnosis Condition:", choices = "All"),
               selectInput("f_age_grp", "Age Group Category:", choices = "All"),
               selectInput("f_gender", "Gender Demographic:", choices = "All"),
               selectInput("f_marital", "Marital Status:", choices = "All"),
               selectInput("f_ethnicity", "Ethnicity:", choices = "All"),
               
               actionButton("reset_filters", "↻ Reset All Filters", class = "btn-sm", style = "width: 100%; font-weight: 700; background-color: #2563eb; color: #ffffff; border: none;")
           )
    ),
    
    column(9,
           tabsetPanel(id = "main_tabs",
                       tabPanel("1. Population Health Dashboard", br(),
                                fluidRow(
                                  column(3, div(class = "metric-card", style = "border-top-color:#3b82f6;",
                                                span("Patients"), h3(textOutput("pop_patients")),
                                                div(class = "metric-sub", textOutput("pop_gender_split"))
                                  )),
                                  column(2, div(class = "metric-card", style = "border-top-color:#06b6d4;",
                                                span("Average Age"), h3(textOutput("pop_avg_age")),
                                                div(class = "metric-sub", textOutput("pop_age_range"))
                                  )),
                                  column(2, div(class = "metric-card", style = "border-top-color:#10b981;",
                                                span("Alive Rate %"), h3(textOutput("pop_alive_pct")),
                                                div(class = "metric-sub", textOutput("pop_alive_sub"))
                                  )),
                                  column(3, div(class = "metric-card", style = "border-top-color:#8b5cf6;",
                                                span("Senior Pop Pct"), h3(textOutput("pop_senior_pct")),
                                                div(class = "metric-sub", textOutput("pop_senior_sub"))
                                  )),
                                  column(2, div(class = "metric-card", style = "border-top-color:#f59e0b;",
                                                span("Total ZIP / Depts"), h3(textOutput("pop_zip_cnt")),
                                                div(class = "metric-sub", textOutput("pop_zip_sub"))
                                  ))
                                ),
                                fluidRow(
                                  column(4, div(class = "chart-card",
                                                div(class = "chart-header", span("Population Pyramid"), span(class = "badge-navy", "Demographic")),
                                                plotOutput("pop_pyramid", height = "235px")
                                  )),
                                  column(5, div(class = "chart-card",
                                                div(class = "chart-header", span("Birth Decade × Age Group Matrix"), span(class = "badge-slate", "Heat Map")),
                                                plotOutput("pop_matrix", height = "235px")
                                  )),
                                  column(3, div(class = "chart-card",
                                                div(class = "chart-header", span("Demographic Gauges"), span(class = "badge-navy", "Ratios")),
                                                plotOutput("pop_gauges", height = "235px")
                                  ))
                                ),
                                fluidRow(
                                  column(4, div(class = "chart-card",
                                                div(class = "chart-header", span("Age Group Distribution"), span(class = "badge-navy", "Ranked")),
                                                plotOutput("pop_age_ranked", height = "225px")
                                  )),
                                  column(5, div(class = "chart-card",
                                                div(class = "chart-header", span("Longevity Metrics"), span(class = "badge-slate", "Vital Stats")),
                                                div(class = "long-strip",
                                                    div(span(class = "long-num", textOutput("long_f_age")), span(class = "long-lbl", "Avg Female Age")),
                                                    div(span(class = "long-num", textOutput("long_m_age")), span(class = "long-lbl", "Avg Male Age")),
                                                    div(span(class = "long-num", textOutput("long_max")), span(class = "long-lbl", "Max Longevity"))
                                                ),
                                                plotOutput("pop_decade_bar", height = "160px")
                                  )),
                                  column(3, div(class = "chart-card",
                                                div(class = "chart-header", span("Race & Cohort Share"), span(class = "badge-navy", "Distribution")),
                                                plotOutput("pop_race_donut", height = "225px")
                                  ))
                                )
                       ),
                       
                       tabPanel("2. Executive Dashboard", br(),
                                fluidRow(
                                  column(3, div(class = "metric-card", style = "border-top-color:#3b82f6;", span("Total Encounters"), h3(textOutput("kpi_tot")))),
                                  column(3, div(class = "metric-card", style = "border-top-color:#06b6d4;", span("Avg Length of Stay"), h3(textOutput("kpi_los")))),
                                  column(3, div(class = "metric-card", style = "border-top-color:#8b5cf6;", span("Age Profile (50+)"), h3(textOutput("kpi_age50")))),
                                  column(3, div(class = "metric-card", style = "border-top-color:#f59e0b;", span("Primary Diagnosis"), h3(textOutput("kpi_diag"))))
                                ),
                                fluidRow(
                                  column(6, div(class = "chart-card",
                                                div(class = "chart-header", span("Top Diagnoses Distribution"), span(class = "drill-hint", "Filter active")),
                                                plotOutput("exec_donut", height = "230px")
                                  )),
                                  column(6, div(class = "chart-card",
                                                div(class = "chart-header", span("Admission Overview by Pathway"), span(class = "drill-hint", "Click bar to drill down")),
                                                plotOutput("exec_pathway", height = "230px", click = "click_pathway")
                                  ))
                                ),
                                fluidRow(
                                  column(12, div(class = "chart-card",
                                                 div(class = "chart-header", span("Monthly Patient Inflow Trend"), span(class = "drill-hint", "Click month bar to inspect records")),
                                                 plotOutput("exec_inflow", height = "220px", click = "click_month")
                                  ))
                                ),
                                div(class = "chart-card",
                                    div(class = "chart-header", 
                                        span(textOutput("drilldown_title")),
                                        actionLink("clear_drill", "Clear Selection", style = "color:#38bdf8;")
                                    ),
                                    tableOutput("drilldown_table")
                                )
                       ),
                       
                       tabPanel("3. Patient Analytics", br(),
                                fluidRow(
                                  column(4, div(class = "metric-card", style = "border-top-color:#3b82f6;", span("Unique Patients"), h3(textOutput("pat_unique")))),
                                  column(4, div(class = "metric-card", style = "border-top-color:#06b6d4;", span("Mean Patient Age"), h3(textOutput("pat_mean_age")))),
                                  column(4, div(class = "metric-card", style = "border-top-color:#10b981;", span("Pediatric Share (<18)"), h3(textOutput("pat_pediatric"))))
                                ),
                                div(class = "chart-card",
                                    div(class = "chart-header", span("Demographic Cohorts (Age Group & Gender Breakdown)")),
                                    plotOutput("pat_demographics", height = "340px")
                                ),
                                div(class = "chart-card",
                                    div(class = "chart-header", span("Patient Visits by Gender & Admission Type")),
                                    plotOutput("pat_visits_gender", height = "230px")
                                )
                       ),
                       
                       tabPanel("4. Clinical Analytics", br(),
                                div(class = "chart-card",
                                    div(class = "chart-header", span("Diagnosis Distribution Across Clinical Conditions")),
                                    plotOutput("clin_diag_bar", height = "260px")
                                ),
                                div(class = "chart-card",
                                    div(class = "chart-header", span("Departmental Case Volume Trends")),
                                    plotOutput("clin_dept_trend", height = "260px")
                                )
                       ),
                       
                       tabPanel("5. Operational Analytics", br(),
                                fluidRow(
                                  column(4, div(class = "metric-card", style = "border-top-color:#ef4444;", span("Emergency Visit Share"), h3(textOutput("op_emerg_pct")))),
                                  column(4, div(class = "metric-card", style = "border-top-color:#f59e0b;", span("30-Day Readmission Rate"), h3(textOutput("op_readm_pct")))),
                                  column(4, div(class = "metric-card", style = "border-top-color:#06b6d4;", span("Max Stay Duration"), h3(textOutput("op_max_los"))))
                                ),
                                fluidRow(
                                  column(6, div(class = "chart-card",
                                                div(class = "chart-header", span("Length of Stay (LOS) Distribution by Department")),
                                                plotOutput("op_los_dept", height = "250px")
                                  )),
                                  column(6, div(class = "chart-card",
                                                div(class = "chart-header", span("Admission vs. Readmission Breakdown")),
                                                plotOutput("op_readm_plot", height = "250px")
                                  ))
                                )
                       ),
                       
                       tabPanel("6. Financial Analytics", br(),
                                fluidRow(
                                  column(4, div(class = "metric-card", style = "border-top-color:#10b981;", span("Total Billed Revenue"), h3(textOutput("fin_total")))),
                                  column(4, div(class = "metric-card", style = "border-top-color:#06b6d4;", span("Avg Charge per Encounter"), h3(textOutput("fin_avg")))),
                                  column(4, div(class = "metric-card", style = "border-top-color:#8b5cf6;", span("Highest Revenue Dept"), h3(textOutput("fin_top_dept"))))
                                ),
                                fluidRow(
                                  column(6, div(class = "chart-card",
                                                div(class = "chart-header", span("Department-Wise Total Charges")),
                                                plotOutput("fin_dept_bar", height = "250px")
                                  )),
                                  column(6, div(class = "chart-card",
                                                div(class = "chart-header", span("Monthly Revenue Trend")),
                                                plotOutput("fin_rev_trend", height = "250px")
                                  ))
                                )
                       ),
                       
                       tabPanel("7. Reports & Data Management", br(),
                                div(class = "chart-card",
                                    div(class = "chart-header", span("Automated Data Quality & Validation Report")),
                                    tableOutput("qc_report_table"),
                                    br(),
                                    downloadButton("download_clean_csv", "Export Filtered & Cleaned Dataset (CSV)", class = "btn-primary")
                                ),
                                div(class = "chart-card",
                                    div(class = "chart-header", span("Live Filtered Records Preview (Top 15 Rows)")),
                                    tableOutput("preview_table")
                                )
                       )
           )
    )
  )
)

# ==============================================================================
# SERVER LOGIC
# ==============================================================================
server <- function(input, output, session) {
  
  data_mode <- reactiveVal("default")
  web_fetch_result <- reactiveVal(NULL)
  source_label <- reactiveVal("Local Default Hospital Schema")
  
  output$active_source_label <- renderText({ source_label() })
  
  observeEvent(input$file_upload, {
    data_mode("upload")
    source_label(paste("Local CSV:", input$file_upload$name))
  })
  
  observeEvent(input$fetch_web_csv, {
    url_str <- trimws(input$web_csv_url)
    req(nchar(url_str) > 0)
    withProgress(message = "Fetching & auto-mapping Web CSV...", value = 0.5, {
      raw_ext <- tryCatch(read_csv(url_str, show_col_types = FALSE), error = function(e) NULL)
      if (!is.null(raw_ext) && nrow(raw_ext) > 0) {
        web_fetch_result(raw_ext)
        source_label(paste("Web URL:", basename(url_str)))
        data_mode("web")
        showNotification(paste("Loaded", nrow(raw_ext), "rows from Web CSV URL!"), type = "message", duration = 4)
      } else {
        showNotification("Could not read CSV from that URL. Check the link or internet connection.", type = "error", duration = 5)
      }
    })
  })
  
  output$download_csv_template <- downloadHandler(
    filename = function() { paste0("clinical_starter_template_", Sys.Date(), ".csv") },
    content = function(file) {
      template_df <- tibble(
        patient_id         = c("PT-1001", "PT-1002", "PT-1003"),
        visit_date         = c("2025-05-10", "2025-05-12", "2025-05-15"),
        age                = c(42, 68, 29),
        gender_category    = c("Female", "Male", "Female"),
        department         = c("Cardiology", "General Medicine", "Emergency"),
        diagnosis_category = c("Hypertension", "Diabetes", "Acute Asthma"),
        visit_type         = c("Outpatient", "Inpatient", "Emergency"),
        admission_date     = c("2025-05-10", "2025-05-12", "2025-05-15"),
        discharge_date     = c("2025-05-10", "2025-05-15", "2025-05-16"),
        readmission_flag   = c("No", "Yes", "No"),
        bill_amount        = c(2400.00, 14800.00, 6200.00),
        city               = c("Boston", "Cambridge", "Quincy")
      )
      write_csv(template_df, file)
    }
  )
  
  master_df <- reactive({
    mode <- data_mode()
    if (mode == "upload" && !is.null(input$file_upload)) {
      clean_healthcare_data(read_csv(input$file_upload$datapath, show_col_types = FALSE))
    } else if (mode == "web" && !is.null(web_fetch_result())) {
      clean_healthcare_data(web_fetch_result())
    } else {
      default_file <- if (file.exists("healthcare_data_exact_schema.csv")) "healthcare_data_exact_schema.csv" else "healthcare_data_cleaned.csv"
      if (file.exists(default_file)) {
        clean_healthcare_data(read_csv(default_file, show_col_types = FALSE))
      } else {
        clean_healthcare_data(tibble(
          age = round(rnorm(974, mean = 68, sd = 18)),
          gender = sample(c("Male", "Female"), 974, replace = TRUE, prob = c(0.51, 0.49))
        ))
      }
    }
  })
  
  observeEvent(master_df(), {
    d <- master_df()
    min_d <- min(d$visit_date, na.rm = TRUE)
    max_d <- max(d$visit_date, na.rm = TRUE)
    updateDateRangeInput(session, "date_range", start = min_d, end = max_d, min = min_d, max = max_d)
    
    updateSelectInput(session, "f_dept", choices = c("All", sort(unique(d$department))), selected = "All")
    updateSelectInput(session, "f_adm_type", choices = c("All", sort(unique(d$visit_type))), selected = "All")
    updateSelectInput(session, "f_diag", choices = c("All", sort(unique(d$diagnosis_category))), selected = "All")
    updateSelectInput(session, "f_age_grp", choices = c("All", sort(unique(d$age_group))), selected = "All")
    updateSelectInput(session, "f_gender", choices = c("All", sort(unique(d$gender_category))), selected = "All")
    updateSelectInput(session, "f_marital", choices = c("All", sort(unique(d$marital_status))), selected = "All")
    updateSelectInput(session, "f_ethnicity", choices = c("All", sort(unique(d$ethnicity))), selected = "All")
  })
  
  observeEvent(input$reset_filters, {
    d <- master_df()
    updateTextInput(session, "search_query", value = "")
    updateDateRangeInput(session, "date_range", start = min(d$visit_date, na.rm = TRUE), end = max(d$visit_date, na.rm = TRUE))
    updateSelectInput(session, "f_dept", selected = "All")
    updateSelectInput(session, "f_adm_type", selected = "All")
    updateSelectInput(session, "f_diag", selected = "All")
    updateSelectInput(session, "f_age_grp", selected = "All")
    updateSelectInput(session, "f_gender", selected = "All")
    updateSelectInput(session, "f_marital", selected = "All")
    updateSelectInput(session, "f_ethnicity", selected = "All")
  })
  
  cur <- reactive({
    req(master_df())
    d <- master_df()
    if (!is.null(input$search_query) && trimws(input$search_query) != "") {
      q <- tolower(trimws(input$search_query))
      d <- d %>% filter(str_detect(tolower(patient_id), q) | str_detect(tolower(city), q))
    }
    if (!is.null(input$date_range)) {
      d <- d %>% filter(visit_date >= input$date_range[1] & visit_date <= input$date_range[2])
    }
    if (!is.null(input$f_dept) && input$f_dept != "All") d <- filter(d, department == input$f_dept)
    if (!is.null(input$f_adm_type) && input$f_adm_type != "All") d <- filter(d, visit_type == input$f_adm_type)
    if (!is.null(input$f_diag) && input$f_diag != "All") d <- filter(d, diagnosis_category == input$f_diag)
    if (!is.null(input$f_age_grp) && input$f_age_grp != "All") d <- filter(d, age_group == input$f_age_grp)
    if (!is.null(input$f_gender) && input$f_gender != "All") d <- filter(d, gender_category == input$f_gender)
    if (!is.null(input$f_marital) && input$f_marital != "All") d <- filter(d, marital_status == input$f_marital)
    if (!is.null(input$f_ethnicity) && input$f_ethnicity != "All") d <- filter(d, ethnicity == input$f_ethnicity)
    d
  })
  
  # TAB 1: POPULATION HEALTH DASHBOARD
  output$pop_patients <- renderText({ format(nrow(cur()), big.mark = ",") })
  output$pop_gender_split <- renderText({
    tot <- max(1, nrow(cur()))
    m <- sum(cur()$gender_category == "Male")
    f <- sum(cur()$gender_category == "Female")
    paste0("M ", m, " · ", round(m/tot*100), "% | F ", f, " · ", round(f/tot*100), "%")
  })
  output$pop_avg_age <- renderText({ if (nrow(cur()) == 0) "0.00" else sprintf("%.2f", mean(cur()$age, na.rm = TRUE)) })
  output$pop_age_range <- renderText({
    if (nrow(cur()) == 0) "Max Age - 0 | Min Age - 0"
    else paste0("Max Age - ", round(max(cur()$age, na.rm = TRUE)), " | Min Age - ", round(min(cur()$age, na.rm = TRUE)))
  })
  output$pop_alive_pct <- renderText({ if (nrow(cur()) == 0) "0.00%" else sprintf("%.2f%%", mean(cur()$alive_status == "Alive") * 100) })
  output$pop_alive_sub <- renderText({
    tot <- nrow(cur()); al <- sum(cur()$alive_status == "Alive")
    pct <- if (tot == 0) 0 else round(al / tot * 100)
    paste0("Alive · ", al, " (", pct, "%) of ", tot, " Persons")
  })
  output$pop_senior_pct <- renderText({ if (nrow(cur()) == 0) "0.00%" else sprintf("%.2f%%", mean(cur()$age >= 65) * 100) })
  output$pop_senior_sub <- renderText({ paste0(sum(cur()$age >= 65), " of ", nrow(cur()), " Individuals") })
  output$pop_zip_cnt <- renderText({ n_distinct(cur()$zip_code) })
  output$pop_zip_sub <- renderText({
    if (nrow(cur()) == 0) return("N/A")
    top_city <- names(sort(table(cur()$city), decreasing = TRUE))[1]
    cnt <- sum(cur()$city == top_city)
    paste0(cnt, " | ", round(cnt / nrow(cur()) * 100), "% from ", top_city)
  })
  
  output$pop_pyramid <- renderPlot({
    req(nrow(cur()) > 0)
    pyr <- cur() %>%
      filter(gender_category %in% c("Female", "Male")) %>%
      count(age_band, gender_category, .drop = FALSE) %>%
      drop_na(age_band, gender_category) %>%
      mutate(val = ifelse(gender_category == "Female", -n, n))
    max_v <- max(abs(pyr$val), 10) * 1.3
    ggplot(pyr, aes(x = age_band, y = val, fill = gender_category)) +
      geom_col(width = 0.68) +
      geom_text(aes(label = n, hjust = ifelse(gender_category == "Female", 1.25, -0.25)), size = 3, fontface = "bold", color = "#e2e8f0") +
      coord_flip() +
      scale_y_continuous(limits = c(-max_v, max_v), labels = function(x) abs(x)) +
      scale_fill_manual(values = c("Female" = "#38bdf8", "Male" = "#3b82f6")) +
      theme_dark_med() + labs(x = "", y = "", fill = "") +
      theme(legend.position = "top", panel.grid.major.y = element_blank(), axis.text.x = element_blank())
  })
  
  output$pop_matrix <- renderPlot({
    req(nrow(cur()) > 0)
    mat <- cur() %>%
      count(birth_decade, age_band) %>%
      mutate(birth_decade = factor(birth_decade, levels = rev(sort(unique(birth_decade)))))
    ggplot(mat, aes(x = age_band, y = birth_decade, fill = n)) +
      geom_tile(color = "#131c31", linewidth = 0.8) +
      geom_text(aes(label = n), size = 3, fontface = "bold", color = "#ffffff") +
      scale_fill_gradient(low = "#1e3a8a", high = "#06b6d4") +
      scale_x_discrete(position = "top") +
      theme_dark_med() + labs(x = "", y = "") +
      theme(legend.position = "none", panel.grid = element_blank(), axis.text.x = element_text(size = 7.5))
  })
  
  output$pop_gauges <- renderPlot({
    req(nrow(cur()) > 0)
    tot <- nrow(cur())
    m_cnt <- sum(cur()$gender_category == "Male")
    f_cnt <- sum(cur()$gender_category == "Female")
    s_cnt <- sum(cur()$age >= 65)
    c_cnt <- sum(cur()$age >= 95)
    g_df <- tibble(
      metric = factor(c("Male Ratio", "Female Ratio", "Seniors 65+", "Centenarians 95+"),
                      levels = c("Male Ratio", "Female Ratio", "Seniors 65+", "Centenarians 95+")),
      pct = c(m_cnt/tot, f_cnt/tot, s_cnt/tot, c_cnt/tot),
      sub = c(paste0(m_cnt, "/", tot), paste0(f_cnt, "/", tot), paste0(s_cnt, "/", tot), paste0(c_cnt, "/", tot)),
      col = c("#3b82f6", "#38bdf8", "#f59e0b", "#10b981")
    ) %>%
      mutate(rem = 1 - pct) %>%
      pivot_longer(cols = c(pct, rem), names_to = "part", values_to = "val")
    ggplot(g_df, aes(x = 2, y = val, fill = ifelse(part == "pct", col, "#1e293b"))) +
      geom_col(width = 0.45) + coord_polar(theta = "y") + xlim(0.8, 2.5) +
      facet_wrap(~metric, ncol = 2) +
      geom_text(data = distinct(g_df, metric, sub, col) %>% mutate(pct_lbl = paste0(round(as.numeric(sub("^([0-9]+).*", "\\1", sub))/tot*100), "%")),
                aes(x = 0.8, y = 0, label = paste0(pct_lbl, "\n", sub)), inherit.aes = FALSE, size = 2.8, fontface = "bold", color = "#ffffff") +
      scale_fill_identity() + theme_void() +
      theme(plot.background = element_rect(fill = "#131c31", color = NA),
            strip.text = element_text(size = 8, face = "bold", color = "#cbd5e1", margin = margin(t = 2, b = 2)))
  })
  
  output$pop_age_ranked <- renderPlot({
    req(nrow(cur()) > 0)
    cur() %>% count(age_band) %>% drop_na(age_band) %>%
      ggplot(aes(x = reorder(age_band, n), y = n)) +
      geom_col(fill = "#06b6d4", width = 0.65) +
      geom_text(aes(label = n), hjust = -0.25, size = 3.1, fontface = "bold", color = "#e2e8f0") +
      coord_flip() + scale_y_continuous(expand = expansion(mult = c(0, 0.22))) +
      theme_dark_med() + labs(x = "", y = "") +
      theme(panel.grid.major.y = element_blank(), axis.text.x = element_blank())
  })
  
  output$long_f_age <- renderText({ f_d <- filter(cur(), gender_category == "Female"); if (nrow(f_d) == 0) "0.00" else sprintf("%.2f", mean(f_d$age, na.rm = TRUE)) })
  output$long_m_age <- renderText({ m_d <- filter(cur(), gender_category == "Male"); if (nrow(m_d) == 0) "0.00" else sprintf("%.2f", mean(m_d$age, na.rm = TRUE)) })
  output$long_max <- renderText({ if (nrow(cur()) == 0) "0" else round(max(cur()$age, na.rm = TRUE)) })
  
  output$pop_decade_bar <- renderPlot({
    req(nrow(cur()) > 0)
    cur() %>% group_by(birth_decade) %>% summarise(avg_a = mean(age, na.rm = TRUE)) %>%
      ggplot(aes(x = birth_decade, y = avg_a)) +
      geom_col(fill = "#f59e0b", width = 0.5) +
      theme_dark_med() + labs(x = "", y = "", title = "Average Age by Birth Decade") +
      theme(axis.text.x = element_text(size = 7.5))
  })
  
  output$pop_race_donut <- renderPlot({
    req(nrow(cur()) > 0)
    cur() %>% count(race) %>%
      ggplot(aes(x = 2, y = n, fill = race)) +
      geom_col(color = "#131c31", linewidth = 0.6) + coord_polar(theta = "y") + xlim(0.7, 2.5) +
      scale_fill_manual(values = c("#3b82f6", "#06b6d4", "#f59e0b", "#10b981", "#8b5cf6", "#ef4444")) +
      theme_void() +
      theme(plot.background = element_rect(fill = "#131c31", color = NA),
            legend.position = "right", legend.title = element_blank(), legend.text = element_text(color = "#cbd5e1", size = 7.5))
  })
  
  # TAB 2: EXECUTIVE DASHBOARD
  output$kpi_tot <- renderText({ format(nrow(cur()), big.mark = ",") })
  output$kpi_los <- renderText({ if (nrow(cur()) == 0) "0.0 d" else paste(round(mean(cur()$length_of_stay, na.rm = TRUE), 1), "d") })
  output$kpi_age50 <- renderText({ if (nrow(cur()) == 0) "0%" else paste0(round(mean(cur()$age >= 50, na.rm = TRUE) * 100), "%") })
  output$kpi_diag <- renderText({
    tbl <- table(cur()$diagnosis_category)
    if (length(tbl) == 0) "N/A" else names(sort(tbl, decreasing = TRUE))[1]
  })
  
  output$exec_donut <- renderPlot({
    req(nrow(cur()) > 0)
    cur() %>% count(diagnosis_category) %>% slice_max(n, n = 5, with_ties = FALSE) %>%
      ggplot(aes(x = 2, y = n, fill = diagnosis_category)) +
      geom_col(color = "#131c31", linewidth = 0.8) + coord_polar(theta = "y") + xlim(0.5, 2.5) +
      theme_void() +
      scale_fill_manual(values = c("#3b82f6", "#06b6d4", "#f59e0b", "#10b981", "#8b5cf6")) +
      theme(plot.background = element_rect(fill = "#131c31", color = NA),
            legend.position = "right", legend.title = element_blank(), legend.text = element_text(color = "#cbd5e1", size = 9))
  })
  
  pathway_summary <- reactive({
    req(nrow(cur()) > 0)
    cur() %>% count(visit_type) %>% arrange(desc(n)) %>% mutate(visit_type = factor(visit_type, levels = visit_type))
  })
  
  output$exec_pathway <- renderPlot({
    req(nrow(pathway_summary()) > 0)
    ggplot(pathway_summary(), aes(x = visit_type, y = n)) +
      geom_col(fill = "#3b82f6", width = 0.5) +
      geom_text(aes(label = n), vjust = -0.4, fontface = "bold", size = 3.5, color = "#ffffff") +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      theme_dark_med() + labs(x = "", y = "Patient Count")
  })
  
  inflow_summary <- reactive({
    req(nrow(cur()) > 0)
    cur() %>% count(month_name) %>% drop_na(month_name)
  })
  
  output$exec_inflow <- renderPlot({
    req(nrow(inflow_summary()) > 0)
    ggplot(inflow_summary(), aes(x = month_name, y = n)) +
      geom_col(fill = "#f59e0b", width = 0.55) +
      geom_text(aes(label = n), vjust = -0.4, size = 3.2, fontface = "bold", color = "#ffffff") +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      theme_dark_med() + labs(x = "", y = "Encounters")
  })
  
  drill_filter <- reactiveVal(NULL)
  observeEvent(input$click_pathway, {
    df_p <- pathway_summary(); idx <- round(input$click_pathway$x)
    if (idx >= 1 && idx <= nrow(df_p)) drill_filter(list(type = "pathway", val = as.character(df_p$visit_type[idx])))
  })
  observeEvent(input$click_month, {
    df_m <- inflow_summary(); idx <- round(input$click_month$x)
    if (idx >= 1 && idx <= nrow(df_m)) drill_filter(list(type = "month", val = as.character(df_m$month_name[idx])))
  })
  observeEvent(input$clear_drill, { drill_filter(NULL) })
  
  output$drilldown_title <- renderText({
    df_sel <- drill_filter()
    if (is.null(df_sel)) "Chart Drill-Down: Showing Latest Filtered Encounters (Click any bar above to filter)"
    else paste("Drill-Down Active — Filtered by:", df_sel$val, "(Showing up to 15 records)")
  })
  
  output$drilldown_table <- renderTable({
    d <- cur(); df_sel <- drill_filter()
    if (!is.null(df_sel)) {
      if (df_sel$type == "pathway") d <- filter(d, visit_type == df_sel$val)
      if (df_sel$type == "month") d <- filter(d, as.character(month_name) == df_sel$val)
    }
    d %>% select(patient_id, visit_date, age, gender_category, department, diagnosis_category, visit_type, length_of_stay) %>%
      mutate(visit_date = as.character(visit_date)) %>% head(15)
  })
  
  # TAB 3: PATIENT ANALYTICS
  output$pat_unique <- renderText({ format(n_distinct(cur()$patient_id), big.mark = ",") })
  output$pat_mean_age <- renderText({ if (nrow(cur()) == 0) "0 Yrs" else paste(round(mean(cur()$age, na.rm = TRUE), 1), "Yrs") })
  output$pat_pediatric <- renderText({ if (nrow(cur()) == 0) "0%" else paste0(round(mean(cur()$age < 18, na.rm = TRUE) * 100, 1), "%") })
  
  output$pat_demographics <- renderPlot({
    req(nrow(cur()) > 0)
    cur() %>% count(age_group, gender_category) %>%
      ggplot(aes(x = age_group, y = n, fill = gender_category)) +
      geom_col(position = position_dodge(width = 0.85), width = 0.75) +
      geom_text(aes(label = n), position = position_dodge(width = 0.85), hjust = -0.35, vjust = 0.5, size = 3.8, fontface = "bold", color = "#ffffff") +
      coord_flip(clip = "off") +
      scale_fill_manual(values = c("Female" = "#38bdf8", "Male" = "#3b82f6", "Other" = "#f59e0b"), na.value = "#94a3b8") +
      scale_y_continuous(expand = expansion(mult = c(0.02, 0.18))) +
      theme_dark_med(base_size = 11) + labs(x = "", y = "Patient Count", fill = "") +
      theme(legend.position = "top", plot.margin = margin(10, 30, 10, 10))
  })
  
  output$pat_visits_gender <- renderPlot({
    req(nrow(cur()) > 0)
    cur() %>% count(visit_type, gender_category) %>%
      ggplot(aes(x = visit_type, y = n, fill = gender_category)) +
      geom_col(position = "dodge", width = 0.6) +
      scale_fill_manual(values = c("Female" = "#38bdf8", "Male" = "#3b82f6", "Other" = "#f59e0b")) +
      theme_dark_med() + labs(x = "", y = "Visits", fill = "") + theme(legend.position = "top")
  })
  
  # TAB 4: CLINICAL ANALYTICS
  output$clin_diag_bar <- renderPlot({
    req(nrow(cur()) > 0)
    cur() %>% count(diagnosis_category) %>%
      ggplot(aes(x = reorder(diagnosis_category, n), y = n)) +
      geom_col(fill = "#3b82f6", width = 0.6) +
      geom_text(aes(label = n), hjust = -0.3, size = 3.5, fontface = "bold", color = "#ffffff") +
      coord_flip() + scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      theme_dark_med() + labs(x = "", y = "Total Cases")
  })
  
  output$clin_dept_trend <- renderPlot({
    req(nrow(cur()) > 0)
    cur() %>% count(month_name, department) %>% drop_na(month_name) %>%
      ggplot(aes(x = month_name, y = n, color = department, group = department)) +
      geom_line(linewidth = 1.1) + geom_point(size = 2.2) +
      scale_color_manual(values = c("#3b82f6", "#06b6d4", "#f59e0b", "#10b981", "#8b5cf6", "#ef4444")) +
      theme_dark_med() + labs(x = "", y = "Monthly Cases", color = "Department") + theme(legend.position = "top")
  })
  
  # TAB 5: OPERATIONAL ANALYTICS
  output$op_emerg_pct <- renderText({ if (nrow(cur()) == 0) "0%" else paste0(round(mean(cur()$visit_type == "Emergency", na.rm = TRUE) * 100, 1), "%") })
  output$op_readm_pct <- renderText({ if (nrow(cur()) == 0) "0%" else paste0(round(mean(cur()$readmission_flag == "Yes", na.rm = TRUE) * 100, 1), "%") })
  output$op_max_los <- renderText({ if (nrow(cur()) == 0) "0 d" else paste(max(cur()$length_of_stay, na.rm = TRUE), "d") })
  
  output$op_los_dept <- renderPlot({
    req(nrow(cur()) > 0)
    cur() %>% group_by(department) %>% summarise(avg_los = mean(length_of_stay, na.rm = TRUE)) %>%
      ggplot(aes(x = reorder(department, avg_los), y = avg_los)) +
      geom_col(fill = "#06b6d4", width = 0.55) +
      geom_text(aes(label = round(avg_los, 1)), hjust = -0.3, size = 3.5, fontface = "bold", color = "#ffffff") +
      coord_flip() + scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
      theme_dark_med() + labs(x = "", y = "Avg Length of Stay (Days)")
  })
  
  output$op_readm_plot <- renderPlot({
    req(nrow(cur()) > 0)
    cur() %>% count(visit_type, readmission_flag) %>%
      ggplot(aes(x = visit_type, y = n, fill = readmission_flag)) +
      geom_col(position = "dodge", width = 0.55) +
      scale_fill_manual(values = c("No" = "#3b82f6", "Yes" = "#ef4444")) +
      theme_dark_med() + labs(x = "", y = "Encounters", fill = "30-Day Readmission") + theme(legend.position = "top")
  })
  
  # TAB 6: FINANCIAL ANALYTICS
  output$fin_total <- renderText({ paste0("₹", format(round(sum(cur()$bill_amount, na.rm = TRUE)), big.mark = ",")) })
  output$fin_avg <- renderText({ if (nrow(cur()) == 0) "₹0" else paste0("₹", format(round(mean(cur()$bill_amount, na.rm = TRUE)), big.mark = ",")) })
  output$fin_top_dept <- renderText({
    if (nrow(cur()) == 0) "N/A"
    else { top_d <- cur() %>% group_by(department) %>% summarise(rev = sum(bill_amount, na.rm = TRUE)) %>% arrange(desc(rev)); top_d$department[1] }
  })
  
  output$fin_dept_bar <- renderPlot({
    req(nrow(cur()) > 0)
    cur() %>% group_by(department) %>% summarise(rev = sum(bill_amount, na.rm = TRUE) / 1000) %>%
      ggplot(aes(x = reorder(department, rev), y = rev)) +
      geom_col(fill = "#10b981", width = 0.55) +
      geom_text(aes(label = paste0("₹", round(rev, 1), "K")), hjust = -0.2, size = 3.3, fontface = "bold", color = "#ffffff") +
      coord_flip() + scale_y_continuous(expand = expansion(mult = c(0, 0.22))) +
      theme_dark_med() + labs(x = "", y = "Charges (in Thousands ₹)")
  })
  
  output$fin_rev_trend <- renderPlot({
    req(nrow(cur()) > 0)
    cur() %>% group_by(month_name) %>% summarise(rev = sum(bill_amount, na.rm = TRUE) / 1000) %>% drop_na(month_name) %>%
      ggplot(aes(x = month_name, y = rev, group = 1)) +
      geom_area(fill = "#f59e0b", alpha = 0.25) +
      geom_line(color = "#f59e0b", linewidth = 1.2) + geom_point(color = "#ffffff", size = 2.5) +
      theme_dark_med() + labs(x = "", y = "Monthly Revenue (₹ Thousands)")
  })
  
  # TAB 7: REPORTS & DATA MANAGEMENT
  output$qc_report_table <- renderTable({
    qc <- attr(master_df(), "qc_stats")
    tibble(
      Metric = c("Raw Records Ingested", "Duplicate Records Removed", "Missing/Blank Values Imputed", "Active Filtered Records Ready"),
      Value = c(qc$initial_rows, qc$duplicates_removed, qc$missing_values_fixed, nrow(cur()))
    )
  })
  
  output$preview_table <- renderTable({
    cur() %>% select(patient_id, visit_date, age, age_group, gender_category, department, diagnosis_category, visit_type, length_of_stay, bill_amount) %>%
      mutate(visit_date = as.character(visit_date)) %>% head(15)
  })
  
  output$download_clean_csv <- downloadHandler(
    filename = function() { paste0("clinical_analytics_export_", Sys.Date(), ".csv") },
    content = function(file) { write_csv(cur(), file) }
  )
}

shinyApp(ui, server)
