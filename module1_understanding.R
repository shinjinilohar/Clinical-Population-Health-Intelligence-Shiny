# Load libraries
library(tidyverse)

# 1. Read raw CSV
df_raw <- read_csv("healthcare_data_raw.csv")

# 2. Check dimensions and column structures
cat("Dataset Dimensions:\n")
dim(df_raw)

cat("\nColumn Types and Preview:\n")
glimpse(df_raw)

# 3. Initial Data Understanding (Module 1 Checks)
cat("\nTotal Rows:", nrow(df_raw), "\n")
cat("Total Unique Patients:", n_distinct(df_raw$patient_key), "\n")
cat("Duplicate Records Count:", sum(duplicated(df_raw)), "\n")

cat("\nMissing Values by Field:\n")
print(colSums(is.na(df_raw)))

cat("\nDepartment Frequency:\n")
print(table(df_raw$department))

cat("\nVisit Types Found:\n")
print(table(df_raw$visit_type))