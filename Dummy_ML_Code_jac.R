# Sea Lion Foraging Machine Learning Analysis
# Analysis of animal-borne video and tracking data with accelerometry

# Load required libraries
library(dplyr)
library(ggplot2)
library(randomForest)
library(caret)
library(e1071)
library(xgboost)
library(lubridate)
library(geosphere)
library(signal)
library(cluster)
library(factoextra)

# Set seed for reproducibility
set.seed(123)

# ============================================================================
# DATA LOADING AND PREPROCESSING
# ============================================================================

# Function to load and preprocess tracking data
load_tracking_data <- function(file_path) {
  # Load GPS/dive data (assuming CSV format)
  # Expected columns: datetime, lat, lon, depth, temperature, individual_id
  data <- read.csv(file_path)
  
  # Convert datetime
  data$datetime <- as.POSIXct(data$datetime, tz = "UTC")
  
  # Sort by individual and time
  data <- data %>%
    arrange(individual_id, datetime)
  
  return(data)
}

# Function to load accelerometry data
load_accelerometry_data <- function(file_path) {
  # Load accelerometry data
  # Expected columns: datetime, acc_x, acc_y, acc_z, individual_id
  acc_data <- read.csv(file_path)
  
  # Convert datetime
  acc_data$datetime <- as.POSIXct(acc_data$datetime, tz = "UTC")
  
  # Calculate overall dynamic body acceleration (ODBA)
  acc_data$odba <- sqrt(acc_data$acc_x^2 + acc_data$acc_y^2 + acc_data$acc_z^2)
  
  # Sort by individual and time
  acc_data <- acc_data %>%
    arrange(individual_id, datetime)
  
  return(acc_data)
}

# Function to load video-derived foraging labels
load_foraging_labels <- function(file_path) {
  # Load foraging behavior labels from video analysis
  # Expected columns: datetime_start, datetime_end, behavior, individual_id
  # Behaviors: "foraging", "traveling", "resting", "diving"
  labels <- read.csv(file_path)
  
  labels$datetime_start <- as.POSIXct(labels$datetime_start, tz = "UTC")
  labels$datetime_end <- as.POSIXct(labels$datetime_end, tz = "UTC")
  
  return(labels)
}

# ============================================================================
# FEATURE ENGINEERING
# ============================================================================

# Function to calculate movement metrics
calculate_movement_features <- function(tracking_data) {
  tracking_data %>%
    group_by(individual_id) %>%
    arrange(datetime) %>%
    mutate(
      # Time differences
      time_diff = as.numeric(difftime(datetime, lag(datetime), units = "secs")),
      
      # Distance calculations
      distance = ifelse(is.na(lag(lat)), 0, 
                        distHaversine(cbind(lag(lon), lag(lat)), 
                                      cbind(lon, lat))),
      
      # Speed (m/s)
      speed = ifelse(time_diff > 0, distance / time_diff, 0),
      
      # Bearing changes
      bearing = ifelse(is.na(lag(lat)), 0,
                       bearing(cbind(lag(lon), lag(lat)), 
                               cbind(lon, lat))),
      
      # Turn angles
      turn_angle = abs(bearing - lag(bearing, default = 0)),
      turn_angle = ifelse(turn_angle > 180, 360 - turn_angle, turn_angle),
      
      # Dive metrics
      dive_depth = pmax(0, -depth), # Assuming depth is negative underwater
      dive_duration = ifelse(dive_depth > 1, 1, 0), # Binary diving indicator
      
      # Sinuosity (path tortuosity)
      straight_distance = ifelse(row_number() >= 3,
                                 distHaversine(cbind(lag(lon, 2), lag(lat, 2)),
                                               cbind(lon, lat)), 0),
      path_distance = distance + lag(distance, default = 0),
      sinuosity = ifelse(straight_distance > 0, path_distance / straight_distance, 1)
    ) %>%
    ungroup()
}

# Function to calculate accelerometry features
calculate_acc_features <- function(acc_data, window_size = 60) {
  # Calculate features over sliding windows
  acc_features <- acc_data %>%
    group_by(individual_id) %>%
    arrange(datetime) %>%
    mutate(
      # Rolling statistics for ODBA
      odba_mean = zoo::rollmean(odba, k = window_size, fill = NA, align = "center"),
      odba_sd = zoo::rollapply(odba, width = window_size, FUN = sd, 
                               fill = NA, align = "center"),
      odba_max = zoo::rollapply(odba, width = window_size, FUN = max, 
                                fill = NA, align = "center"),
      
      # Acceleration variability
      acc_var_x = zoo::rollapply(acc_x, width = window_size, FUN = var, 
                                 fill = NA, align = "center"),
      acc_var_y = zoo::rollapply(acc_y, width = window_size, FUN = var, 
                                 fill = NA, align = "center"),
      acc_var_z = zoo::rollapply(acc_z, width = window_size, FUN = var, 
                                 fill = NA, align = "center"),
      
      # Pitch and roll estimates
      pitch = atan2(acc_x, sqrt(acc_y^2 + acc_z^2)) * 180/pi,
      roll = atan2(acc_y, sqrt(acc_x^2 + acc_z^2)) * 180/pi,
      
      # Activity level indicators
      activity_count = zoo::rollapply(odba, width = window_size, 
                                      FUN = function(x) sum(x > quantile(x, 0.75, na.rm = TRUE)),
                                      fill = NA, align = "center")
    ) %>%
    ungroup()
  
  return(acc_features)
}

# Function to extract time-based features
extract_temporal_features <- function(data) {
  data %>%
    mutate(
      hour = hour(datetime),
      day_of_year = yday(datetime),
      
      # Circadian features
      hour_sin = sin(2 * pi * hour / 24),
      hour_cos = cos(2 * pi * hour / 24),
      
      # Seasonal features
      day_sin = sin(2 * pi * day_of_year / 365),
      day_cos = cos(2 * pi * day_of_year / 365),
      
      # Time of day categories
      time_period = case_when(
        hour >= 6 & hour < 12 ~ "morning",
        hour >= 12 & hour < 18 ~ "afternoon", 
        hour >= 18 & hour < 24 ~ "evening",
        TRUE ~ "night"
      )
    )
}

# Function to create foraging labels for training data
create_foraging_labels <- function(tracking_data, video_labels) {
  # Create a binary foraging label for each tracking point
  tracking_labeled <- tracking_data %>%
    rowwise() %>%
    mutate(
      foraging = any(sapply(1:nrow(video_labels), function(i) {
        label <- video_labels[i, ]
        return(label$individual_id == individual_id & 
                 datetime >= label$datetime_start & 
                 datetime <= label$datetime_end & 
                 label$behavior == "foraging")
      }))
    ) %>%
    ungroup()
  
  return(tracking_labeled)
}

# ============================================================================
# DATA INTEGRATION AND PREPARATION
# ============================================================================

# Function to integrate all data sources
integrate_data <- function(tracking_file, acc_file, labels_file) {
  # Load data
  tracking <- load_tracking_data(tracking_file)
  acc_data <- load_accelerometry_data(acc_file)
  video_labels <- load_foraging_labels(labels_file)
  
  # Calculate features
  tracking_features <- tracking %>%
    calculate_movement_features() %>%
    extract_temporal_features()
  
  acc_features <- calculate_acc_features(acc_data)
  
  # Merge tracking and accelerometry data
  combined_data <- tracking_features %>%
    left_join(acc_features, by = c("individual_id", "datetime"))
  
  # Add foraging labels
  final_data <- create_foraging_labels(combined_data, video_labels)
  
  # Remove rows with missing critical features
  final_data <- final_data %>%
    filter(!is.na(speed), !is.na(odba_mean), !is.na(dive_depth))
  
  return(final_data)
}

# ============================================================================
# MACHINE LEARNING MODELS
# ============================================================================

# Function to prepare data for ML
prepare_ml_data <- function(integrated_data) {
  # Select features for modeling
  feature_cols <- c("speed", "turn_angle", "dive_depth", "sinuosity",
                    "odba_mean", "odba_sd", "odba_max", 
                    "acc_var_x", "acc_var_y", "acc_var_z",
                    "pitch", "roll", "activity_count",
                    "hour_sin", "hour_cos", "day_sin", "day_cos")
  
  ml_data <- integrated_data %>%
    select(all_of(feature_cols), foraging, individual_id) %>%
    na.omit()
  
  # Convert foraging to factor
  ml_data$foraging <- as.factor(ml_data$foraging)
  
  return(ml_data)
}

# Function to train Random Forest model
train_random_forest <- function(train_data) {
  # Remove individual_id from features
  features <- train_data %>% select(-foraging, -individual_id)
  
  rf_model <- randomForest(
    x = features,
    y = train_data$foraging,
    ntree = 500,
    mtry = sqrt(ncol(features)),
    importance = TRUE,
    do.trace = 100
  )
  
  return(rf_model)
}

# Function to train SVM model
train_svm <- function(train_data) {
  # Remove individual_id from features
  features <- train_data %>% select(-individual_id)
  
  # Scale features
  scaled_features <- scale(features %>% select(-foraging))
  
  svm_model <- svm(
    foraging ~ .,
    data = data.frame(scaled_features, foraging = features$foraging),
    kernel = "radial",
    cost = 1,
    gamma = 0.1,
    probability = TRUE
  )
  
  return(list(model = svm_model, scaler = attributes(scaled_features)))
}

# Function to train XGBoost model
train_xgboost <- function(train_data) {
  # Prepare data for XGBoost
  features <- train_data %>% select(-foraging, -individual_id)
  
  # Convert factors to numeric
  y_numeric <- as.numeric(train_data$foraging) - 1  # 0 for FALSE, 1 for TRUE
  
  dtrain <- xgb.DMatrix(data = as.matrix(features), label = y_numeric)
  
  xgb_model <- xgb.train(
    params = list(
      objective = "binary:logistic",
      eval_metric = "auc",
      max_depth = 6,
      eta = 0.1,
      subsample = 0.8,
      colsample_bytree = 0.8
    ),
    data = dtrain,
    nrounds = 100,
    verbose = 1
  )
  
  return(xgb_model)
}

# ============================================================================
# MODEL EVALUATION
# ============================================================================

# Function to evaluate models
evaluate_models <- function(models, test_data) {
  results <- list()
  
  # Prepare test data
  test_features <- test_data %>% select(-foraging, -individual_id)
  true_labels <- test_data$foraging
  
  # Random Forest evaluation
  rf_pred <- predict(models$rf, test_features, type = "prob")[,2]
  rf_pred_class <- predict(models$rf, test_features)
  
  results$rf <- list(
    auc = pROC::auc(pROC::roc(true_labels, rf_pred)),
    accuracy = mean(rf_pred_class == true_labels),
    confusion_matrix = confusionMatrix(rf_pred_class, true_labels)
  )
  
  # SVM evaluation (if available)
  if (!is.null(models$svm)) {
    # Scale test features using training scaler
    test_scaled <- scale(test_features, 
                         center = models$svm$scaler$`scaled:center`,
                         scale = models$svm$scaler$`scaled:scale`)
    
    svm_pred <- predict(models$svm$model, test_scaled, probability = TRUE)
    svm_prob <- attr(svm_pred, "probabilities")[,2]
    
    results$svm <- list(
      auc = pROC::auc(pROC::roc(true_labels, svm_prob)),
      accuracy = mean(svm_pred == true_labels),
      confusion_matrix = confusionMatrix(svm_pred, true_labels)
    )
  }
  
  # XGBoost evaluation
  if (!is.null(models$xgb)) {
    dtest <- xgb.DMatrix(data = as.matrix(test_features))
    xgb_pred <- predict(models$xgb, dtest)
    xgb_pred_class <- as.factor(ifelse(xgb_pred > 0.5, "TRUE", "FALSE"))
    
    results$xgb <- list(
      auc = pROC::auc(pROC::roc(true_labels, xgb_pred)),
      accuracy = mean(xgb_pred_class == true_labels),
      confusion_matrix = confusionMatrix(xgb_pred_class, true_labels)
    )
  }
  
  return(results)
}

# Function to plot feature importance
plot_feature_importance <- function(rf_model) {
  # Extract importance
  importance_df <- data.frame(
    Feature = rownames(importance(rf_model)),
    Importance = importance(rf_model)[, "MeanDecreaseGini"]
  ) %>%
    arrange(desc(Importance))
  
  # Plot
  ggplot(importance_df, aes(x = reorder(Feature, Importance), y = Importance)) +
    geom_col(fill = "steelblue") +
    coord_flip() +
    labs(
      title = "Feature Importance for Foraging Prediction",
      x = "Features",
      y = "Mean Decrease in Gini"
    ) +
    theme_minimal()
}

# ============================================================================
# MAIN ANALYSIS WORKFLOW
# ============================================================================

# Example usage (uncomment and modify file paths as needed)
main_analysis <- function() {
  # # Load and integrate data
  # data <- integrate_data(
  #   tracking_file = "tracking_data.csv",
  #   acc_file = "accelerometry_data.csv", 
  #   labels_file = "video_labels.csv"
  # )
  # 
  # # Prepare ML data
  # ml_data <- prepare_ml_data(data)
  # 
  # # Split data by individual (leave-one-out cross-validation approach)
  # individuals <- unique(ml_data$individual_id)
  # 
  # # For demonstration, use simple train/test split
  # train_indices <- sample(nrow(ml_data), 0.8 * nrow(ml_data))
  # train_data <- ml_data[train_indices, ]
  # test_data <- ml_data[-train_indices, ]
  # 
  # # Train models
  # print("Training Random Forest...")
  # rf_model <- train_random_forest(train_data)
  # 
  # print("Training SVM...")
  # svm_model <- train_svm(train_data)
  # 
  # print("Training XGBoost...")
  # xgb_model <- train_xgboost(train_data)
  # 
  # # Combine models
  # models <- list(rf = rf_model, svm = svm_model, xgb = xgb_model)
  # 
  # # Evaluate models
  # print("Evaluating models...")
  # results <- evaluate_models(models, test_data)
  # 
  # # Print results
  # for (model_name in names(results)) {
  #   cat("\n", toupper(model_name), "Results:\n")
  #   cat("AUC:", round(results[[model_name]]$auc, 3), "\n")
  #   cat("Accuracy:", round(results[[model_name]]$accuracy, 3), "\n")
  #   print(results[[model_name]]$confusion_matrix)
  # }
  # 
  # # Plot feature importance
  # importance_plot <- plot_feature_importance(rf_model)
  # print(importance_plot)
  # 
  # return(list(data = data, models = models, results = results))
}

# Function to predict foraging behavior on new data
predict_foraging <- function(model, new_data, model_type = "rf") {
  if (model_type == "rf") {
    predictions <- predict(model, new_data, type = "prob")
    return(data.frame(
      foraging_probability = predictions[,2],
      predicted_class = predict(model, new_data)
    ))
  }
  # Add other model types as needed
}

# Print analysis summary
cat("Sea Lion Foraging ML Analysis Code Loaded Successfully!\n")
cat("Key Functions:\n")
cat("- load_tracking_data(): Load GPS/dive tracking data\n")
cat("- load_accelerometry_data(): Load accelerometry data\n")
cat("- integrate_data(): Combine all data sources with feature engineering\n")
cat("- train_random_forest(): Train Random Forest model\n")
cat("- train_svm(): Train Support Vector Machine model\n")
cat("- train_xgboost(): Train XGBoost model\n")
cat("- evaluate_models(): Compare model performance\n")
cat("- main_analysis(): Run complete analysis workflow\n")
cat("\nUncomment and modify file paths in main_analysis() to run with your data.\n")