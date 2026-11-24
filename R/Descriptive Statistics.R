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

# Smoking Status table
smoking_table <- cleaned_df %>%
  count(smoking_status, name = "N") %>%
  mutate(Percent = 100 * N / sum(N))

knitr::kable(smoking_table, digits = 2, caption = "Smoking status")

# Gender table 
sex_table <- cleaned_df %>%
  count(gender, name = "N") %>%
  mutate(Percent = 100 * N / sum(N))

knitr::kable(sex_table, digits = 2, caption = "Sex distribution")

# Stoke History tbale 
stroke_table <- cleaned_df %>%
  mutate(Stroke_history = ifelse(stroke == 1, "Yes", "No")) %>%
  count(Stroke_history, name = "N") %>%
  mutate(Percent = 100 * N / sum(N))

knitr::kable(stroke_table, digits = 2, caption = "Stroke history")

# Stroke History and Age by Smoking Status
smoking_stroke_table <- cleaned_df %>%
  group_by(smoking_status) %>%
  summarise(
    N = n(),
    Stroke_cases = sum(stroke == 1),
    Stroke_percent = 100 * mean(stroke == 1),
    Mean_age = mean(age),
    .groups = "drop"
  )

knitr::kable(
  smoking_stroke_table,
  digits = 2,
  caption = "Stroke history by smoking status"
)
