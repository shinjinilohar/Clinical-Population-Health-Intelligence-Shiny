library(tidyverse)

# 1. Load data
df <- read_csv("healthcare_data_cleaned.csv")

# 2. Average Length of Stay (LOS) by Department
df %>%
  filter(visit_type == "Inpatient") %>%
  group_by(department) %>%
  summarise(avg_los = round(mean(length_of_stay), 1))

# 3. Bar Chart: Average LOS by Department
df %>%
  filter(visit_type == "Inpatient") %>%
  group_by(department) %>%
  summarise(mean_los = mean(length_of_stay)) %>%
  ggplot(aes(x = department, y = mean_los)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = "Average Inpatient LOS by Department", y = "Days", x = "Department")

# 4. Readmission Count Chart
ggplot(df %>% filter(visit_type == "Inpatient"), aes(x = department, fill = readmission_flag)) +
  geom_bar(position = "dodge") +
  labs(title = "Readmissions by Department", x = "Department", y = "Count")