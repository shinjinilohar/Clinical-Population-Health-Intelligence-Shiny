library(tidyverse)

# 1. Load data
df <- read_csv("healthcare_data_cleaned.csv")

# 2. Total, Average & Median Bill
df %>%
  summarise(total = sum(bill_amount),
            mean = mean(bill_amount),
            median = median(bill_amount))

# 3. Bar Chart: Average Bill by Department & Visit Type
ggplot(df, aes(x = department, y = bill_amount, fill = visit_type)) +
  stat_summary(fun = "mean", geom = "bar", position = "dodge") +
  coord_flip() +
  labs(title = "Average Bill by Department", y = "Average INR", x = "Department")

# 4. Outlier Count (IQR Method)
iqr <- IQR(df$bill_amount)
q1 <- quantile(df$bill_amount, 0.25)
q3 <- quantile(df$bill_amount, 0.75)
outliers <- df %>% filter(bill_amount < q1 - 1.5 * iqr | bill_amount > q3 + 1.5 * iqr)
cat("Outliers count:", nrow(outliers))