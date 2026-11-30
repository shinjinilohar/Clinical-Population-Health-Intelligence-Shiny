library(tidyverse)

# 1. Load data
df <- read_csv("healthcare_data_cleaned.csv")

# 2. Descriptive Statistics (Billing and Length of Stay)
summary(df %>% select(bill_amount, length_of_stay))

df %>%
  summarise(
    bill_mean = mean(bill_amount),
    bill_sd = sd(bill_amount),
    los_mean = mean(length_of_stay),
    los_sd = sd(length_of_stay)
  )

# 3. Correlation: Length of Stay vs. Bill Amount
cor.test(df$length_of_stay, df$bill_amount)

# Scatter plot showing association
ggplot(df, aes(x = length_of_stay, y = bill_amount)) +
  geom_point(alpha = 0.5, color = "steelblue") +
  geom_smooth(method = "lm", color = "darkred") +
  labs(title = "Length of Stay vs Bill Amount", x = "Length of Stay (Days)", y = "Bill Amount (INR)")

# 4. Hypothesis Test (ANOVA): Does bill amount differ significantly by Visit Type?
anova_model <- aov(bill_amount ~ visit_type, data = df)
summary(anova_model)