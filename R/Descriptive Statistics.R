# Age table 
age_table <- cleaned_df %>%
  summarise(
    N = n(),
    Mean = mean(age),
    SD = sd(age),
    Median = median(age),
    Q1 = quantile(age, 0.25),
    Q3 = quantile(age, 0.75),
    Minimum = min(age),
    Maximum = max(age)
  )

knitr::kable(age_table, digits = 2, caption = "Age distribution")

# 
