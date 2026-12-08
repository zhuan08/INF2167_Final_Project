######## Packages ########
library(tidyverse) # For data manipulation
library(knitr) # For visualizing tables
library(kknn) # For k-nearest neighbors (Minkowski) classification
library(caret) # For confusion matrix and model evaluation

######## Data Cleaning ########

# Load the data
stroke_df <- read_csv("data/stroke_dataset.csv")

# Cleaned data for descriptive statistics
cleaned_df <- stroke_df %>% select(gender, age, stroke, smoking_status) %>% drop_na() %>%
  mutate(
    smoking_status = factor(
      smoking_status,
      levels = c("Never Smoked", "Former Smoker", "Current Smoker")
    ),
    gender = factor(
      gender, 
      levels = c("Male", "Female")),
    stroke = factor(
      stroke,
      levels = c(0, 1),
      labels = c("No", "Yes")
    )
)

stroke_df %>% 
  count(stroke)

cleaned_df %>% 
  count(stroke)

# After cleaning, we keep all of the "Yes" responses to stroke, and lose 4 "No" reponses to stroke

######## Descriptive Statistics (EDA) ########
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

# Table 1. Age distribution
knitr::kable(age_table, digits = 2, caption = "Age distribution")
# The average age of the patients is 53 years, with a standard deviation of 17 years. 
# The median age is 57 years, with the first quartile (Q1) at 39 years and the third quartile (Q3) at 68 years. 
# The minimum age is 20 years, and the maximum age is 80 years.

# Smoking Status table
smoking_table <- cleaned_df %>%
  count(smoking_status, name = "N") %>%
  mutate(Percent = 100 * N / sum(N))

# Table 2. Smoking status
knitr::kable(smoking_table, digits = 2, caption = "Smoking status")
# The majority of patients (56.12%) have never smoked, followed by former smokers (22.95%) and current smokers (20.93%).

# Gender table 
sex_table <- cleaned_df %>%
  count(gender, name = "N") %>%
  mutate(Percent = 100 * N / sum(N))

# Table 3. Sex distribution
knitr::kable(sex_table, digits = 2, caption = "Sex distribution")
# The dataset consists of 55.17% female patients and 44.83% male patients.

# Stroke History table 
stroke_table <- cleaned_df %>% 
  count(stroke, name = "N") %>% 
  rename(Stroke_history = stroke) %>% 
  mutate(Percent = 100 * N / sum(N))

# Table 4. Stroke history
knitr::kable(stroke_table, digits = 2, caption = "Stroke history")
# The majority of patients (95.37%) have no history of stroke, while 4.63% have a history of stroke.

# Stroke History by Smoking Status and Gender 
sex_smoking_summary <- cleaned_df %>%
  group_by(smoking_status, gender) %>%
  summarise(
    N = n(),
    Stroke_cases = sum(stroke == "Yes"),
    Stroke_percent = 100 * mean(stroke == "Yes")
  )

# Table 5. Stroke history by smoking status and sex
knitr::kable(
  sex_smoking_summary,
  digits = 2,
  caption = "Stroke history by smoking status and sex"
)

# Table 6. Age and stroke history by smoking status and sex
summary_table <- cleaned_df %>%
  group_by(smoking_status, gender) %>%
  summarise(
    N = n(),
    Mean_age = mean(age, na.rm = TRUE),
    SD_age = sd(age, na.rm = TRUE),
    Stroke_cases = sum(stroke == "Yes"),
    Stroke_percent = 100 * mean(stroke == "Yes"),
    .groups = "drop"
  )

knitr::kable(
  summary_table,
  digits = 2,
  col.names = c(
    "Smoking status", "Sex", "N",
    "Mean age", "SD age", "Stroke cases", "Stroke (%)"
  ),
  caption = "Age and stroke history by smoking status and sex"

# Bar plot of Stroke History by Smoking Status and Gender
ggplot(
  sex_smoking_summary,
  aes(x = smoking_status, y = Stroke_percent, fill = gender)
) +
  geom_col(
    position = position_dodge(width = 0.75),
    width = 0.65
  ) +
  geom_text(
    aes(label = paste0(round(Stroke_percent, 1), "%")),
    position = position_dodge(width = 0.75),
    vjust = -0.5,
    size = 3.5
  ) +
  scale_fill_manual(
    values = c("Male" = "#4682B4", "Female" = "#E9A66B")
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Stroke History by Smoking Status and Sex",
    subtitle = "Percentages within each smoking-status and sex group",
    x = "Smoking status",
    y = "Participants reporting stroke (%)",
    fill = "Sex"
  ) +
  theme_minimal(base_size = 12)

######## KKNN Model ########
set.seed(123)

cleaned_df$stroke <- relevel(cleaned_df$stroke, ref = "Yes") # Set "No" as the reference level for stroke
cleaned_df$stroke
train_index <- createDataPartition(cleaned_df$stroke, p = 0.70, list = FALSE)

df_train <- cleaned_df[train_index, ]
df_test <- cleaned_df[-train_index, ]

#Cross Validation 
parameter_grid <- expand.grid(
  kmax = 1:20,
  distance = c(2,1),
  kernel = "optimal"
)

kknn_model <- train(
  stroke ~ smoking_status + age + gender,
  data = df_train,
  method = "kknn",
  trControl = trainControl(method = "cv", number = 10, sampling = 'down'),
  tuneGrid = parameter_grid,
  metric = "Recall",
  scale = TRUE
)

# Show the final settings
kknn_model$finalModel$best.parameters

# Show results
kknn_model$results

X_test <- df_test[, c("smoking_status", "age", "gender")]
y_test <- df_test$stroke
y_pred <- predict(kknn_model, newdata = X_test)

#Accuracy
test_accuracy <- mean(y_pred == y_test)
test_accuracy

# Confusion Matrix
confusion_matrix <- caret::confusionMatrix(
  data = y_pred, 
  reference = y_test)

# Display Confusion Matrix
confusion_matrix$table

#Precision and recall
confusion_matrix$byClass[c("Precision", "Recall")]

