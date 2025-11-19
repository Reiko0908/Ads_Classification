# ==============================
# --- Step 1: SETUP
# ==============================

# Install and load required libraries
if(!require(tidyverse)) install.packages("tidyverse")
if(!require(corrplot)) install.packages("corrplot")
if(!require(knitr)) install.packages("knitr") 
if(!require(caret)) install.packages("caret")
if(!require(xgboost)) install.packages("xgboost")
if(!require(rBayesianOptimization)) install.packages("rBayesianOptimization", dependencies = TRUE)
if(!require(pROC)) install.packages("pROC")
library(tidyverse)
library(corrplot)
library(knitr)
library(rBayesianOptimization)
library(xgboost)
library(caret)
library(pROC)

# ==============================
# --- Step 2: DATA LOADING & PREP
# ==============================

# 1. Load the dataset
rm(list = ls()) # Clear environment
df <- read.csv("./data/add.csv", header = FALSE, strip.white = TRUE, na.strings = "?")

# 2. Preview 
# df[1:15, 1:6]

# 3. Remove index column and header row
df <- df[, -1]
df <- df[-1, ]

# 4. Assign column names
colnames(df) <- c(paste0("feature_", 1:(ncol(df)-1)), "class")

# 5. Assign row names
rownames(df) <- paste0("sample_", 1:nrow(df))

# ==============================
# --- Step 3: DATA CLEANING
# ==============================

# -------- 3a. Find NA values --------

# Find columns that have NA values
na_counts <- colSums(is.na(df))
na_counts <- na_counts[na_counts > 0]

# Print the NA counts 
cat("Columns containing NA values and their counts:\n")
print(na_counts)
cat("Total number of columns containing NA values:", length(na_counts), "\n")


# -------- 3b. Conditional Mean Imputation --------

# Fix data types for f1-f3 (R read them as text due to '?')
df <- df %>%
  mutate(
    feature_1 = as.numeric(feature_1),
    feature_2 = as.numeric(feature_2),
    feature_3 = as.numeric(feature_3)
  )

# Compute mean for 'ad' class
mean_ad <- df %>%
  filter(class == "ad.") %>%
  summarise(
    mean_f1 = mean(feature_1, na.rm = TRUE),
    mean_f2 = mean(feature_2, na.rm = TRUE),
    mean_f3 = mean(feature_3, na.rm = TRUE)
  )

# Compute mean for 'nonad' class
mean_nonad <- df %>%
  filter(class == "nonad.") %>%
  summarise(
    mean_f1 = mean(feature_1, na.rm = TRUE),
    mean_f2 = mean(feature_2, na.rm = TRUE),
    mean_f3 = mean(feature_3, na.rm = TRUE)
  )

# Print the calculated means (looks like required output)
cat("Mean (ad.):", round(mean_ad$mean_f1, 3), round(mean_ad$mean_f2, 3), round(mean_ad$mean_f3, 3), "\n")
cat("Mean (nonad.):", round(mean_nonad$mean_f1, 3), round(mean_nonad$mean_f2, 3), round(mean_nonad$mean_f3, 3), "\n")

# Define the imputation function
conditional_impute <- function(col, cls, mean_ad, mean_nonad) {
  ifelse(
    is.na(col) & cls == "ad.", mean_ad,
    ifelse(
      is.na(col) & cls == "nonad.", mean_nonad,
      col
    )
  )
}

# Apply the imputation function to fill NAs
df_final <- df %>%
  mutate(
    feature_1 = conditional_impute(feature_1, class, mean_ad$mean_f1, mean_nonad$mean_f1),
    feature_2 = conditional_impute(feature_2, class, mean_ad$mean_f2, mean_nonad$mean_f2),
    feature_3 = conditional_impute(feature_3, class, mean_ad$mean_f3, mean_nonad$mean_f3)
  )


# -------- 3c. Remove Constant Columns --------

# Helper function to find columns with only one unique value
is_constant_column <- function(column) {
  unique_values <- unique(column)
  return(length(unique_values) == 1)
}

# Get names of all constant columns
constant_cols <- names(df_final)[sapply(df_final, is_constant_column)]

# Remove the constant columns if any are found
if (length(constant_cols) > 0) {
  cat("Removing", length(constant_cols), "constant columns:\n")
  print(constant_cols)
  
  df_final <- df_final %>% select(-all_of(constant_cols))
  
  # Re-apply feature names
  colnames(df_final) <- c(paste0("feature_", 1:(ncol(df_final)-1)), "class")
  
} else {
  cat("No constant columns detected.\n")
}


# -------- 3d. Remove Duplicate Rows --------

# Remove all duplicate rows, keeping the first unique one
df_final <- df_final %>% distinct()

# Re-assign sequential row names after deletion
rownames(df_final) <- paste0("sample_", 1:nrow(df_final))

# ============================================================
# --- Step 4: DESCRIPTIVE STATISTICS (TABLES)
# ============================================================

# --- 4a. Comparative Summary Statistics (The "Good" Table) ---
cat("\n--- 4a. Comparative Summary Statistics by Class ---\n")

# Rename columns for the report
df_report <- df_final %>% 
  rename(Height = feature_1, Width = feature_2, Ratio = feature_3)

comparative_stats <- df_report %>%
  group_by(class) %>%
  summarise(
    across(
      c(Height, Width, Ratio),
      list(
        Min = ~min(., na.rm = TRUE),
        Q1 = ~quantile(., 0.25, na.rm = TRUE),
        Median = ~median(., na.rm = TRUE),
        Mean = ~mean(., na.rm = TRUE),
        Q3 = ~quantile(., 0.75, na.rm = TRUE),
        Max = ~max(., na.rm = TRUE),
        SD = ~sd(., na.rm = TRUE)
      ),
      .names = "{.col}_{.fn}"
    )
  )

# Transpose the table to make it vertical and readable
stats_tidy <- comparative_stats %>%
  pivot_longer(
    cols = -class, 
    names_to = c("Feature", "Statistic"), 
    names_sep = "_"
  ) %>%
  pivot_wider(
    names_from = c(class, Statistic), 
    values_from = value
  )

print(kable(stats_tidy, digits = 2, caption = "Table 4.1: Comparative Summary Statistics for Numeric Features"))

# --- 4b. Frequency table of class variable ---
cat("--- 4b. Frequency of Advertisement Classes ---\n")

total_count <- nrow(df_final)
freq_table <- df_final %>%
  group_by(class) %>%
  summarise(Count = n()) %>%
  mutate(Percentage = round(Count / total_count * 100, 2))

print(kable(freq_table, caption = "Table 4.2: Frequency Distribution of Target Variable 'class'"))

# ============================================================
# --- Step 4.1: VISUALIZATIONS
# ============================================================

# ------------------------------------------------------------
# 1. Bar Chart - Distribution of 'class'
# ------------------------------------------------------------

ggplot(df_final, aes(x = class, fill = class)) +
  geom_bar() +
  geom_text(stat='count', aes(label=after_stat(count)), vjust=-0.5) +
  labs(title = "Distribution of Ads vs. Non-Ads",
       x = "Class",
       y = "Count") +
  theme_minimal()
ggsave("bar_chart_class.png")


# ------------------------------------------------------------
# 2. Box Plot - Compare numeric features
# ------------------------------------------------------------

feature_names <- c("Height", "Width", "Ratio")

for (f in feature_names) {
  
  p_box <- ggplot(df_report, aes(x = class, y = .data[[f]], fill = class)) +
    geom_boxplot() +
    labs(title = paste("Comparison of", f, "between Ad and Non-Ad"),
         x = "Class",
         y = f) +
    theme_minimal()
  
  print(p_box)
  ggsave(paste0("boxplot_", tolower(f), ".png"))
}

# ------------------------------------------------------------
# 3. Density plot
# ------------------------------------------------------------
for (f in feature_names) {
  p_density <- ggplot(df_report, aes(x = .data[[f]], fill = class)) +
    geom_density(alpha = 0.5) +
    labs(title = paste("Density Plot of", f, "by Class"),
         x = f,
         y = "Density") +
    theme_minimal()
  
  print(p_density)
  ggsave(paste0("density_", tolower(f), ".png"))
}

# ------------------------------------------------------------
# 4. Scatter Plot
# ------------------------------------------------------------

ggplot(df_final, aes(x = feature_1, y = feature_2, color = class)) +
  geom_point(alpha = 0.2) + # Use alpha to see overlapping points
  labs(title = "Scatter Plot: Height vs. Width",
       x = "Height (feature_1)",
       y = "Width (feature_2)") +
  theme_minimal()
ggsave("scatter_plot.png")


# ------------------------------------------------------------
# 5. Correlation Matrix & Heatmap
# ------------------------------------------------------------

# Select only the 3 numeric columns for calculation
numeric_features <- df_final %>%
  select(feature_1, feature_2, feature_3)

# Calculate the correlation matrix
cor_matrix <- cor(numeric_features, use = "complete.obs")

# Print the matrix (required output)
cat("===== Correlation Matrix Table =====\n")
print(round(cor_matrix, 3))

# Draw the heatmap
png("correlation_heatmap.png") # Open a PNG device to save the plot
corrplot(cor_matrix,
  method = "number", # Show the numbers
  type = "upper",     # Only show the upper half
  title = "Correlation Matrix Heatmap",
  mar=c(0,0,1,0)) # Adjust margins
dev.off()


# ============================================================
# --- Step 5: XGBOOST
# ============================================================
cat("\n*********************** XGBOOST! ***************************\n")
# Convert class values: "ad." -> 1, "nonad." -> 0
df_final$class <- ifelse(df_final$class == "ad.", 1, 0)
cat("Converted 'class' column: 'ad.' → 1, 'nonad.' → 0\n")

# Separate features and target
X <- df_final %>% select(-class)
y <- df_final$class

# Convert to matrix format
X_matrix <- as.matrix(X)

# Train-test split
set.seed(42)
train_index <- createDataPartition(y, p = 0.7, list = FALSE)

X_train <- X_matrix[train_index, ]
X_test <- X_matrix[-train_index, ]
y_train <- y[train_index]
y_test <- y[-train_index]

# Create XGBoost matrix
dtrain <- xgb.DMatrix(data = X_train, label = y_train)
dtest <- xgb.DMatrix(data = X_test, label = y_test)

cat("\nTrain set size:", length(y_train), "\n")
cat("Test set size:", length(y_test), "\n\n")

# ============================== 2. DEFINE OBJECTIVE FUNCTION (GPU-OPTIMIZED) ==============================

# This function will be optimized by Bayesian Optimization
# IMPORTANT: Must return a named LIST with "Score" and "Pred" components
# - Score: the metric to MAXIMIZE (CV AUC in our case)
# - Pred: validation predictions (can be 0 as placeholder if not needed)

xgb_cv_bayes <- function(max_depth, eta, subsample, colsample_bytree, 
                         lambda, alpha, gamma, min_child_weight) {
  
  # Convert continuous parameters to integers where needed
  # rBayesianOptimization handles integer bounds with "L" suffix automatically
  max_depth <- round(max_depth)
  min_child_weight <- round(min_child_weight)
  
  # Set parameters with GPU optimization
  params <- list(
    objective = "binary:logistic",
    eval_metric = "auc",
    booster = "gbtree",
    max_depth = max_depth,
    eta = eta,
    subsample = subsample,
    colsample_bytree = colsample_bytree,
    lambda = lambda,
    alpha = alpha,
    gamma = gamma,
    min_child_weight = min_child_weight
  )
  
  # Perform 5-fold cross-validation
  cv_model <- xgb.cv(
    params = params,
    data = dtrain,
    nrounds = 200,
    nfold = 5,
    stratified = TRUE,
    early_stopping_rounds = 20,
    verbose = 1
  )
  
  # Get best test AUC
  best_iter <- cv_model$best_iteration
  test_auc <- cv_model$evaluation_log$test_auc_mean[best_iter]
  
  # MUST return named list with "Score" and "Pred"
  return(list(
    Score = test_auc,    # Metric to maximize
    Pred = 0             # Placeholder (not needed for hyperparameter tuning)
  ))
}
# ============================== 3. DEFINE PARAMETER BOUNDS ==============================

# Define search space for each hyperparameter
# Use "L" suffix for INTEGER parameters (as per rBayesianOptimization docs)
bounds <- list(
  max_depth = c(3L, 12L),              # Tree depth (integer)
  eta = c(0.01, 0.3),                  # Learning rate
  subsample = c(0.5, 1.0),             # Row sampling
  colsample_bytree = c(0.5, 1.0),      # Column sampling
  lambda = c(0, 10),                   # L2 regularization
  alpha = c(0, 2),                     # L1 regularization
  gamma = c(0, 1),                     # Min loss reduction
  min_child_weight = c(1L, 10L)        # Min instance weight (integer)
)

# ============================== 4. RUN BAYESIAN OPTIMIZATION ==============================

cat("====== Starting Bayesian Optimization ======\n")

set.seed(42)
start_time <- Sys.time()

# Run Bayesian Optimization
# Parameters match the documentation exactly
bayes_opt_results <- BayesianOptimization(
  FUN = xgb_cv_bayes,      
  bounds = bounds,           
  init_points = 5,           
  n_iter = 10,                
  acq = "ucb",                
  kappa = 2.576,             
  verbose = TRUE
)

cat("\n\n====== Bayesian Optimization Complete! ======\n")

# ============================== 5. ANALYZE RESULTS ==============================
# Convert to normal dataframe (avoids data.table issues)
best_params <- bayes_opt_results$Best_Par

history <- bayes_opt_results$History
history_df <- as.data.frame(history)

history$iteration <- 1:nrow(history)
# Round all numeric columns to 4dp
num_cols <- sapply(history_df, is.numeric)
history_df[num_cols] <- round(history_df[num_cols], 4)

# Save
write.csv(history_df, "bayesian_optimization_results.csv", row.names = FALSE)

cat("\nAll results saved to 'bayesian_optimization_results.csv'\n")


# ============================== 6. VISUALIZATIONS ==============================
png("bayes_opt_visualization.png", width = 2000, height = 2000, res = 200)

# Plot 1: Optimization Progress
par(mfrow = c(2, 2))

plot(history$iteration, history$Value,
     type = "b", pch = 19, col = "blue",
     xlab = "Iteration", ylab = "CV AUC Score",
     main = "Bayesian Optimization Progress")
abline(h = bayes_opt_results$Best_Value, col = "red", lty = 2)
points(which.max(history$Value), max(history$Value), 
       pch = 19, col = "red", cex = 2)
legend("bottomright", 
       legend = c("Evaluations", "Best Score"),
       col = c("blue", "red"), pch = 19)

# Plot 2: Cumulative Best Score
cummax_score <- cummax(history$Value)
plot(history$iteration, cummax_score,
     type = "l", lwd = 2, col = "darkgreen",
     xlab = "Iteration", ylab = "Best Score So Far",
     main = "Cumulative Best Score")
grid()

# Plot 3: Parameter importance (correlation with AUC)
param_names <- names(best_params)
correlations <- sapply(param_names, function(p) {
  cor(history[[p]], history$Value)
})
barplot(sort(abs(correlations), decreasing = TRUE),
        las = 2, col = "steelblue",
        main = "Parameter Importance\n(Absolute Correlation with AUC)",
        ylab = "Abs. Correlation")

# Plot 4: Exploration vs Exploitation
colors <- ifelse(1:nrow(history) <= 20, "orange", "purple")
plot(history$iteration, history$Value,
     pch = 19, col = colors,
     xlab = "Iteration", ylab = "CV AUC Score",
     main = "Random Exploration vs Bayesian Optimization")
legend("bottomright",
       legend = c("Random Exploration (init_points)", "Bayesian Optimization"),
       col = c("orange", "purple"), pch = 19)

par(mfrow = c(1, 1))
dev.off()

# ============================== 7. TRAIN FINAL MODEL ==============================

cat("\n====== Training Final Model with Best Parameters ======\n")

# Prepare final parameters with GPU optimization
params_final <- list(
  objective = "binary:logistic",
  eval_metric = "auc",
  booster = "gbtree",
  max_depth = as.integer(best_params["max_depth"]),
  eta = best_params["eta"],
  subsample = best_params["subsample"],
  colsample_bytree = best_params["colsample_bytree"],
  lambda = best_params["lambda"],
  alpha = best_params["alpha"],
  gamma = best_params["gamma"],
  min_child_weight = as.integer(best_params["min_child_weight"])
)

cat("Final parameters:\n")
print(params_final)
cat("\n")

# Determine optimal number of rounds with CV
set.seed(42)
cv_final <- xgb.cv(
  params = params_final,
  data = dtrain,
  nrounds = 200,
  nfold = 5,
  stratified = TRUE,
  early_stopping_rounds = 30,
  verbose = 1
)

optimal_rounds <- cv_final$best_iteration
cat("\nOptimal number of rounds:", optimal_rounds, "\n")

# Train final model
xgb_final <- xgb.train(
  params = params_final,
  data = dtrain,
  nrounds = optimal_rounds,
  watchlist = list(train = dtrain, test = dtest),
  verbose = 1
)

# ============================== 8. FINAL EVALUATION ==============================

# Make predictions
y_pred_proba <- predict(xgb_final, dtest)
y_pred_class <- ifelse(y_pred_proba > 0.5, 1, 0)

# ROC-AUC
roc_obj <- roc(y_test, y_pred_proba)
test_auc <- auc(roc_obj)
cat("\nTest Set ROC-AUC:", test_auc, "\n")

png("roc_curve.png", width = 1200, height = 1200, res = 200)

# Plot ROC Curve
plot(roc_obj, main = "ROC Curve", 
     col = "blue", lwd = 2)
abline(a = 0, b = 1, lty = 2, col = "red")
legend("bottomright", 
       legend = paste("AUC =", round(test_auc, 4)),
       col = "blue", lwd = 2)

dev.off()
# ============================== 9. FEATURE IMPORTANCE ==============================
importance_matrix <- xgb.importance(
  feature_names = colnames(X_matrix),
  model = xgb_final
)
# Get top 10
top10 <- head(importance_matrix, 10)

# Convert to data.frame to avoid data.table indexing issues
top10_df <- as.data.frame(top10)

# Round numeric columns to 4dp
num_cols <- sapply(top10_df, is.numeric)
top10_df[num_cols] <- round(top10_df[num_cols], 4)

# Save to CSV
write.csv(top10_df, "feature_importance.csv", row.names = FALSE)

predictions_df <- data.frame(
  actual           = y_test,
  predicted_proba  = round(y_pred_proba, 4),
  predicted_class  = y_pred_class
)

write.csv(predictions_df, "predictions_bayesian.csv", row.names = FALSE)

# ============================== 11. FINAL SUMMARY ==============================
# Confusion Matrix
cm <- confusionMatrix(factor(y_pred_class), factor(y_test), positive = "1")
cat("\n================= Final Model Performance =================\n")
print(cm)
cat("\n****************** END XGBOOST! ***************************\n")
# =============================END OF XGBOOST =============================
output_folder <- "results"
if(!dir.exists(output_folder)) {
  dir.create(output_folder)
}

# Move all CSV files
csv_files <- list.files(pattern = "\\.csv$")
for (f in csv_files) {
  file.rename(f, file.path(output_folder, f))
}

# Move all PNG files
png_files <- list.files(pattern = "\\.png$")
for (f in png_files) {
  file.rename(f, file.path(output_folder, f))
}

cat("\nAll CSV and PNG files moved to folder:", output_folder, "\n")
