#Connor Manning 12/9/2024 ANLY 3341

library(readr)
library(caret)
library(tidyverse)

getwd()

data <- read.csv("Life-Expectancy-Data-Averaged-2.csv")

str(data)
dim(data)
summary(data)
data <- na.omit(data)
str(data_clean)


non_zero_sd <- sapply(numerical_vars, sd, na.rm = TRUE) > 0
valid_vars <- numerical_vars[, non_zero_sd]
cor_matrix <- cor(valid_vars, use = "pairwise.complete.obs")
print(cor_matrix)

#School, Deseise immunization, and GDP all have an impact on life expectancy

set.seed(123)
n <- nrow(data)
train_index <- sample(seq_len(n), size = 0.7 * n)
train_data <- data[train_index, ]
test_data <- data[-train_index, ]
model <- lm(Life_expectancy ~ ., data = train_data)
test_data$Country <- factor(test_data$Country, levels = levels(train_data$Country))
predictions <- predict(model, newdata = test_data)
print(predictions)
actual_values <- test_data$Life_expectancy
squared_errors <- (predictions - actual_values)^2
MSE <- mean(squared_errors, na.rm = TRUE)
print(MSE)


set.seed(123)
n_bootstraps <- 500
bootstrap_mse <- numeric(n_bootstraps)

# Convert Country to character
data$Country <- as.character(data$Country)

# Select only numeric columns for the model
numeric_cols <- sapply(data, is.numeric)
data_numeric <- data[, numeric_cols]

for (i in 1:n_bootstraps) {
  # Resample the dataset with replacement
  bootstrap_sample <- data_numeric[sample(nrow(data_numeric), replace = TRUE), ]
  
  # Split the resampled dataset
  train_index <- sample(seq_len(nrow(bootstrap_sample)), size = 0.7 * nrow(bootstrap_sample))
  boot_train <- bootstrap_sample[train_index, ]
  boot_test <- bootstrap_sample[-train_index, ]
  
  # Build model and make predictions
  boot_model <- lm(Life_expectancy ~ ., data = boot_train)
  boot_predictions <- predict(boot_model, newdata = boot_test)
  
  # Calculate MSE
  boot_mse <- mean((boot_test$Life_expectancy - boot_predictions)^2, na.rm = TRUE)
  bootstrap_mse[i] <- boot_mse
}

# Calculate average MSE from bootstrap
avg_bootstrap_mse <- mean(bootstrap_mse, na.rm = TRUE)
print(paste("Average Bootstrap MSE:", avg_bootstrap_mse))

