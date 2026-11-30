library(tidyverse)
library(lubridate)

# 1. Load data & extract time features
df <- read_csv("healthcare_data_cleaned.csv") %>%
  mutate(month = floor_date(visit_date, "month"),
         weekday = wday(visit_date, label = TRUE))

# 2. Monthly Trend Line (Inpatient vs Outpatient vs Emergency)
df %>%
  count(month, visit_type) %>%
  ggplot(aes(x = month, y = n, color = visit_type)) +
  geom_line() +
  labs(title = "Monthly Visits by Care Type", x = "Month", y = "Visits")

# 3. Department Workload Bar Chart
ggplot(df, aes(y = department, fill = visit_type)) +
  geom_bar() +
  labs(title = "Department Workload", x = "Visits", y = "Department")

# 4. Weekly Peak Pattern (for staffing)
ggplot(df, aes(x = weekday)) +
  geom_bar(fill = "steelblue") +
  labs(title = "Visits by Day of Week", x = "Day", y = "Visits")

# 5. Workload Summary Table
table(df$department, df$visit_type)