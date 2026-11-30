library(tidyverse)

# 1. Load cleaned data
df <- read_csv("healthcare_data_cleaned.csv")

# 2. Rank frequently recorded diagnosis categories (Requirement 1)
df %>%
  count(diagnosis_category, sort = TRUE) %>%
  print()

# Horizontal Bar Chart: Ranked Diagnoses
ggplot(df, aes(y = reorder(diagnosis_category, diagnosis_category, length))) +
  geom_bar(fill = "steelblue") +
  labs(title = "Ranked Diagnosis Categories", x = "Count", y = "Diagnosis") +
  theme_minimal()

# 3. Compare diagnosis counts across departments (Requirement 2)
ggplot(df, aes(x = department, fill = diagnosis_category)) +
  geom_bar(position = "fill") +
  coord_flip() +
  labs(title = "Diagnosis Distribution Across Departments", 
       x = "Department", y = "Proportion", fill = "Diagnosis") +
  theme_minimal()

# Cross-tabulation table
table(df$department, df$diagnosis_category)

# 4. Explore repeated condition patterns for multi-visit patients (Requirement 3)
df %>%
  group_by(patient_key) %>%
  filter(n() > 1) %>%
  summarise(diagnoses = paste(unique(diagnosis_category), collapse = " + ")) %>%
  count(diagnoses, sort = TRUE) %>%
  head(10) %>%
  print()