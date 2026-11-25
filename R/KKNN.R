```{r}
set.seed(123)

train_index <- createDataPartition(cleaned_df$stroke, p = 0.75, list = FALSE)

df_train <- cleaned_df[train_index, ]
df_test <- cleaned_df[-train_index, ]
```

#CROSS VLaidaiton 
```{r}
set.seed(123)

parameter_grid <- expand.grid(
  kmax = 1:20,
  distance = 2,
  kernel = "optimal"
)

kknn_model <- train(
  kknn_recipe,
  data = df_train,
  method = "kknn",
  trControl = control,
  tuneGrid = parameter_grid,
  metric = "ROC",
  scale = FALSE
)

# Show settings
kknn_model$bestTune

# Show the final settings
kknn_model$finalModel$best.parameters

# Show results
kknn_model$results