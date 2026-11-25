set.seed(123)

train_index <- createDataPartition(cleaned_df$stroke, p = 0.75, list = FALSE)

df_train <- cleaned_df[train_index, ]
df_test <- cleaned_df[-train_index, ]

#CROSS Validaiton 
set.seed(123)

train_index <- createDataPartition(cleaned_df$stroke, p = 0.75, list = FALSE)

df_train <- cleaned_df[train_index, ]
df_test <- cleaned_df[-train_index, ]

parameter_grid <- expand.grid(
  kmax = 1:20,
  distance = 2,
  kernel = "optimal"
)


kknn_model <- train(
  stroke ~ smoking_status + age + gender,
  data = df_train,
  method = "kknn",
  trControl = trainControl(method = "cv", number = 10),
  tuneGrid = parameter_grid,
  metric = "Accuracy",
  scale = TRUE
)

# Show the final settings
kknn_model$finalModel$best.parameters

# Show results
kknn_model$results
