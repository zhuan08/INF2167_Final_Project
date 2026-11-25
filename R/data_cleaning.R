library(tidyverse)

# Load the data
stroke_df <- read_csv("data/stroke_dataset.csv")
head(stroke_df)

# Cleaned data for descriptive statistics
cleaned_df <- stroke_df %>% select(gender, age, stroke, smoking_status) %>% drop_na() %>%
  mutate(
    smoking_status = factor(
      smoking_status,
      levels = c("Never Smoked", "Former Smoker", "Current Smoker")
    ),
    gender = factor(gender, levels = c("Male", "Female")),
    stroke = factor(
      stroke,
      levels = c(0, 1),
      labels = c("No", "Yes")
    )
  )
