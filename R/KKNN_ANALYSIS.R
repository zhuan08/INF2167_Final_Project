set.seed(123)

train_index <- createDataPartition(cleaned_df$stroke, p = 0.75, list = FALSE)

df_train <- cleaned_df[train_index, ]
df_test <- cleaned_df[-train_index, ]
