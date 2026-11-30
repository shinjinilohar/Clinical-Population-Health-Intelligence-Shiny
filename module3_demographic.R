library(tidyverse)

# 1. Load cleaned data
df <- read_csv("healthcare_data_cleaned.csv")

# 2. Table: Patient count by Age Group & Gender
table(df$age_group, df$gender_category)

# 3. Bar Chart: Age Group & Gender
ggplot(df, aes(x = age_group, fill = gender_category)) +
  geom_bar(position = "dodge") +
  theme_minimal() +
  labs(title = "Patients by Age and Gender", x = "Age Group", y = "Count")

# 4. Box Plot: Length of Stay (Admitted Patients)
ggplot(df %>% filter(visit_type == "Inpatient"), aes(x = age_group, y = length_of_stay)) +
  geom_boxplot(fill = "lightblue") +
  theme_minimal() +
  labs(title = "Length of Stay by Age Group", x = "Age Group", y = "Days")