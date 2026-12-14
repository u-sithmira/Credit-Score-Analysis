# ============================================================
# CREDIT SCORE ANALYSIS
# 07 - MODEL EVALUATION
# DECISION TREE, KNN AND K-MEANS
# ============================================================


# ============================================================
# 1. Load required packages and model results
# ============================================================

library(tidyverse)
library(pROC)

# Run 06_data_modelling.R after 05 to rebuild the model results.
project_root <- if (dir.exists("data/model_ready")) "." else ".."
evaluation_data <- readRDS(
  file.path(project_root, "models", "Model-Evaluation-Data.rds")
)

credit_levels <- c(
  "Poor",
  "Standard",
  "Good"
)

output_dir <- file.path(project_root, "outputs", "evaluation")

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

theme_set(
  theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold"),
      panel.grid.minor = element_blank(),
      legend.ticks = element_line(colour = "white"),
      legend.position = "bottom"
    )
)

model_colors <- c(
  "Decision Tree" = "#2874A6",
  "KNN" = "#27866E"
)

save_plot <- function(plot, filename,
                      width = 10, height = 6) {
  
  if (interactive()) print(plot)
  
  ggsave(
    file.path(output_dir, filename),
    plot = plot,
    width = width,
    height = height,
    dpi = 300,
    bg = "white"
  )
}


# ============================================================
# 2. Retrieve classification predictions
# ============================================================

tree_results <- evaluation_data$decision_tree

knn_results <- evaluation_data$knn

kmeans_results <- evaluation_data$kmeans

# Verify that both classifiers use the same actual labels

stopifnot(
  identical(
    as.character(tree_results$actual),
    as.character(knn_results$actual)
  )
)

classification_models <- list(
  "Decision Tree" = tree_results,
  "KNN" = knn_results
)


# ============================================================
# 3. Safe division function
# ============================================================

# Undefined precision or F1 is assigned zero.
# This convention is consistent with the modelling script.

safe_divide <- function(numerator, denominator) {
  # A group total is a scalar. Keep one result per count in the group.
  result <- numerator / denominator
  result[denominator == 0] <- 0
  result
}


# ============================================================
# 4. Classification evaluation function
# Based on L3 lecture slides 15-19
# ============================================================

evaluate_classification <- function(
    actual,
    predicted,
    model_name,
    classes = credit_levels
) {
  
  actual <- factor(
    actual,
    levels = classes
  )
  
  predicted <- factor(
    predicted,
    levels = classes
  )
  
  stopifnot(
    length(actual) == length(predicted),
    length(actual) > 0,
    !anyNA(actual),
    !anyNA(predicted)
  )
  
  # Confusion matrix:
  # Rows = Predicted
  # Columns = Actual
  # Following the lecture's matrix orientation
  
  cm <- table(
    Predicted = predicted,
    Actual = actual
  )
  
  # True positives
  TP <- diag(cm)
  
  # False positives
  FP <- rowSums(cm) - TP
  
  # False negatives
  FN <- colSums(cm) - TP
  
  # True negatives
  TN <- sum(cm) - TP - FP - FN
  
  # Accuracy for all classes
  accuracy <- sum(TP) / sum(cm)
  
  # Class-specific precision
  precision <- safe_divide(
    TP,
    TP + FP
  )
  
  # Class-specific recall
  recall <- safe_divide(
    TP,
    TP + FN
  )
  
  # Class-specific F1-score
  f1_score <- safe_divide(
    2 * precision * recall,
    precision + recall
  )
  
  # Class-specific specificity
  specificity <- safe_divide(
    TN,
    TN + FP
  )
  
  # Detailed class-level evaluation
  
  class_metrics <- tibble(
    Model = model_name,
    Credit_Score = classes,
    
    TP = as.numeric(TP),
    TN = as.numeric(TN),
    FP = as.numeric(FP),
    FN = as.numeric(FN),
    
    Support = as.numeric(colSums(cm)),
    
    Precision = as.numeric(precision),
    Recall = as.numeric(recall),
    F1_Score = as.numeric(f1_score),
    Specificity = as.numeric(specificity)
  )
  
  # Overall model evaluation
  
  overall_metrics <- tibble(
    Model = model_name,
    
    Accuracy = accuracy,
    
    Error_Rate = 1 - accuracy,
    
    Macro_Precision = mean(precision),
    
    Macro_Recall = mean(recall),
    
    Macro_F1 = mean(f1_score),
    
    Macro_Specificity = mean(specificity),
    
    Weighted_F1 = weighted.mean(
      f1_score,
      colSums(cm)
    )
  )
  
  list(
    confusion_matrix = cm,
    class_metrics = class_metrics,
    overall_metrics = overall_metrics
  )
}


# ============================================================
# 5. Validate formulas using the lecture example
# Slides 18-19: TP=5, TN=3, FP=1, FN=1
# ============================================================

lecture_test <- evaluate_classification(
  
  actual = c(
    rep("Positive", 6),
    rep("Negative", 4)
  ),
  
  predicted = c(
    rep("Positive", 5),
    "Negative",
    "Positive",
    rep("Negative", 3)
  ),
  
  model_name = "Lecture Example",
  
  classes = c(
    "Positive",
    "Negative"
  )
)

stopifnot(
  isTRUE(all.equal(safe_divide(c(1, 3), 4), c(0.25, 0.75))),
  isTRUE(all.equal(safe_divide(c(0, 0), 0), c(0, 0))),
  isTRUE(all.equal(
    lecture_test$overall_metrics$Accuracy,
    0.8
  )),
  
  isTRUE(all.equal(
    lecture_test$class_metrics$Precision[1],
    5 / 6
  )),
  
  isTRUE(all.equal(
    lecture_test$class_metrics$Recall[1],
    5 / 6
  )),
  
  isTRUE(all.equal(
    lecture_test$class_metrics$F1_Score[1],
    5 / 6
  ))
)

message("Lecture evaluation formula checks passed.")


# ============================================================
# 6. Evaluate Decision Tree
# ============================================================

tree_evaluation <- evaluate_classification(
  actual = tree_results$actual,
  predicted = tree_results$predicted,
  model_name = "Decision Tree"
)

cat("\nDECISION TREE CONFUSION MATRIX\n")

print(tree_evaluation$confusion_matrix)

print(tree_evaluation$class_metrics)

print(tree_evaluation$overall_metrics)


# ============================================================
# 7. Evaluate KNN
# ============================================================

knn_evaluation <- evaluate_classification(
  actual = knn_results$actual,
  predicted = knn_results$predicted,
  model_name = "KNN"
)

cat("\nKNN CONFUSION MATRIX\n")

print(knn_evaluation$confusion_matrix)

print(knn_evaluation$class_metrics)

print(knn_evaluation$overall_metrics)


# ============================================================
# 8. Compare classification models
# ============================================================

model_comparison <- bind_rows(
  tree_evaluation$overall_metrics,
  knn_evaluation$overall_metrics
)

class_comparison <- bind_rows(
  tree_evaluation$class_metrics,
  knn_evaluation$class_metrics
)

print(model_comparison, width = Inf)

print(class_comparison, width = Inf)

write_csv(
  model_comparison,
  file.path(
    output_dir,
    "Classification-Model-Comparison.csv"
  )
)

write_csv(
  class_comparison,
  file.path(
    output_dir,
    "Class-Level-Metrics.csv"
  )
)


# ============================================================
# 9. Confusion matrix visualization
# ============================================================

confusion_data <- bind_rows(
  
  as.data.frame(
    tree_evaluation$confusion_matrix
  ) %>%
    mutate(Model = "Decision Tree"),
  
  as.data.frame(
    knn_evaluation$confusion_matrix
  ) %>%
    mutate(Model = "KNN")
)

# Calculate percentages within each actual class

confusion_data <- confusion_data %>%
  group_by(Model, Actual) %>%
  mutate(
    Percentage = safe_divide(
      Freq,
      sum(Freq)
    ) * 100
  ) %>%
  ungroup()

confusion_plot <- ggplot(
  confusion_data,
  aes(
    x = Actual,
    y = Predicted,
    fill = Percentage
  )
) +
  geom_tile(colour = "white") +
  geom_text(
    aes(
      label = paste0(
        Freq,
        "\n",
        round(Percentage, 1),
        "%"
      )
    ),
    size = 4
  ) +
  scale_fill_gradient(
    low = "white",
    high = "#6485B9",
    limits = c(0, 100)
  ) +
  scale_y_discrete(
    limits = rev(credit_levels)
  ) +
  facet_wrap(~ Model) +
  coord_equal() +
  labs(
    title = "Classification Confusion Matrices",
    subtitle = "Percentages calculated within actual classes",
    x = "Actual Credit Score",
    y = "Predicted Credit Score",
    fill = "Percentage"
  )

save_plot(
  confusion_plot,
  "Confusion-Matrix-Comparison.png",
  width = 12,
  height = 6
)

write_csv(
  confusion_data,
  file.path(
    output_dir,
    "Confusion-Matrix-Results.csv"
  )
)


# ============================================================
# 10. Overall classification performance visualization
# ============================================================

performance_long <- model_comparison %>%
  select(
    Model,
    Accuracy,
    Macro_Precision,
    Macro_Recall,
    Macro_F1
  ) %>%
  pivot_longer(
    cols = -Model,
    names_to = "Metric",
    values_to = "Score"
  )

performance_plot <- ggplot(
  performance_long,
  aes(
    x = Metric,
    y = Score,
    fill = Model
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  geom_text(
    aes(
      label = scales::percent(
        Score,
        accuracy = 0.1
      )
    ),
    position = position_dodge(width = 0.8),
    vjust = -0.4,
    size = 3.5
  ) +
  scale_fill_manual(
    values = model_colors
  ) +
  scale_y_continuous(
    labels = scales::label_percent(),
    limits = c(0, 1.1)
  ) +
  labs(
    title = "Decision Tree vs KNN Performance",
    x = "Evaluation Metric",
    y = "Performance Score",
    fill = "Model"
  )

save_plot(
  performance_plot,
  "Classification-Performance-Comparison.png"
)


# ============================================================
# 11. Class-specific performance visualization
# ============================================================

class_performance_long <- class_comparison %>%
  select(
    Model,
    Credit_Score,
    Precision,
    Recall,
    F1_Score
  ) %>%
  pivot_longer(
    cols = c(
      Precision,
      Recall,
      F1_Score
    ),
    names_to = "Metric",
    values_to = "Score"
  ) %>%
  mutate(
    Credit_Score = factor(
      Credit_Score,
      levels = credit_levels
    )
  )

class_performance_plot <- ggplot(
  class_performance_long,
  aes(
    x = Credit_Score,
    y = Score,
    fill = Model
  )
) +
  geom_col(
    position = "dodge"
  ) +
  facet_wrap(~ Metric) +
  scale_fill_manual(
    values = model_colors
  ) +
  scale_y_continuous(
    labels = scales::label_percent(),
    limits = c(0, 1)
  ) +
  labs(
    title = "Performance by Credit Score Category",
    x = "Credit Score",
    y = "Performance",
    fill = "Model"
  )

save_plot(
  class_performance_plot,
  "Class-Level-Performance.png",
  width = 12,
  height = 6
)


# ============================================================
# 12. Poor credit score detection
# ============================================================

# Poor is treated as the positive class.
# Standard and Good represent the negative class.

poor_detection <- class_comparison %>%
  filter(Credit_Score == "Poor") %>%
  mutate(
    False_Negative_Rate = safe_divide(
      FN,
      TP + FN
    ),
    
    False_Positive_Rate = safe_divide(
      FP,
      FP + TN
    )
  )

print(poor_detection, width = Inf)

write_csv(
  poor_detection,
  file.path(
    output_dir,
    "Poor-Credit-Detection.csv"
  )
)

# Actual Poor predicted as Good:
# This represents a particularly important
# classification error for credit score analysis.

severe_errors <- confusion_data %>%
  filter(
    Actual == "Poor",
    Predicted == "Good"
  ) %>%
  select(
    Model,
    Freq,
    Percentage
  ) %>%
  rename(
    Poor_Predicted_As_Good = Freq,
    Percentage_of_Actual_Poor = Percentage
  )

print(severe_errors)

write_csv(
  severe_errors,
  file.path(
    output_dir,
    "Critical-Classification-Errors.csv"
  )
)


# ============================================================
# 13. ROC-AUC evaluation
# Additional assessment-based evaluation technique
# ============================================================

roc_results <- list()
roc_curve_data <- list()

for (model_name in names(classification_models)) {
  
  results <- classification_models[[model_name]]
  
  actual <- factor(
    results$actual,
    levels = credit_levels
  )
  
  probabilities <- as.matrix(
    results$probabilities
  )
  
  stopifnot(
    nrow(probabilities) == length(actual),
    
    all(
      credit_levels %in%
        colnames(probabilities)
    ),
    
    all(is.finite(probabilities)),
    
    all(probabilities >= 0),
    
    all(probabilities <= 1),
    
    all(
      abs(rowSums(probabilities) - 1) < 1e-6
    )
  )
  
  for (credit_class in credit_levels) {
    
    # One-vs-rest binary target
    
    binary_actual <- as.integer(
      actual == credit_class
    )
    
    stopifnot(
      length(unique(binary_actual)) == 2
    )
    
    class_probability <- probabilities[
      ,
      credit_class
    ]
    
    roc_model <- pROC::roc(
      response = binary_actual,
      predictor = class_probability,
      levels = c(0, 1),
      direction = "<",
      quiet = TRUE
    )
    
    roc_results[[
      length(roc_results) + 1
    ]] <- tibble(
      Model = model_name,
      Credit_Score = credit_class,
      AUC = as.numeric(
        pROC::auc(roc_model)
      )
    )
    
    roc_curve_data[[
      length(roc_curve_data) + 1
    ]] <- tibble(
      Model = model_name,
      Credit_Score = credit_class,
      
      False_Positive_Rate =
        1 - roc_model$specificities,
      
      True_Positive_Rate =
        roc_model$sensitivities
    )
  }
}

roc_results <- bind_rows(
  roc_results
)

roc_curve_data <- bind_rows(
  roc_curve_data
)

macro_auc <- roc_results %>%
  group_by(Model) %>%
  summarise(
    Macro_OVR_AUC = mean(AUC),
    .groups = "drop"
  )

print(roc_results)

print(macro_auc)

write_csv(
  roc_results,
  file.path(
    output_dir,
    "Class-Level-ROC-AUC.csv"
  )
)

roc_plot <- ggplot(
  roc_curve_data,
  aes(
    x = False_Positive_Rate,
    y = True_Positive_Rate,
    colour = Model
  )
) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    colour = "grey50"
  ) +
  geom_path(linewidth = 1) +
  facet_wrap(~ Credit_Score) +
  scale_colour_manual(
    values = model_colors
  ) +
  coord_equal(
    xlim = c(0, 1),
    ylim = c(0, 1)
  ) +
  labs(
    title = "One-vs-Rest ROC Curves",
    x = "False Positive Rate",
    y = "True Positive Rate",
    colour = "Model"
  )

save_plot(
  roc_plot,
  "ROC-Curve-Comparison.png",
  width = 12,
  height = 6
)


# ============================================================
# 14. Cross-validation performance
# ============================================================

# Compare the selected hyperparameters using
# the original training cross-validation results.

cv_comparison <- bind_rows(
  
  tree_results$tuning %>%
    filter(CP == tree_results$best_cp) %>%
    transmute(
      Model = "Decision Tree",
      CV_Accuracy = Mean_Accuracy,
      CV_Macro_F1 = Mean_Macro_F1,
      CV_F1_SD = SD_Macro_F1
    ),
  
  knn_results$tuning %>%
    filter(K == knn_results$best_k) %>%
    transmute(
      Model = "KNN",
      CV_Accuracy = Mean_Accuracy,
      CV_Macro_F1 = Mean_Macro_F1,
      CV_F1_SD = SD_Macro_F1
    )
)

stopifnot(nrow(cv_comparison) == 2)

generalization_summary <- model_comparison %>%
  left_join(
    cv_comparison,
    by = "Model"
  ) %>%
  left_join(
    macro_auc,
    by = "Model"
  ) %>%
  mutate(
    Accuracy_Gap =
      CV_Accuracy - Accuracy,
    
    Macro_F1_Gap =
      CV_Macro_F1 - Macro_F1
  )

print(
  generalization_summary,
  width = Inf
)

write_csv(
  generalization_summary,
  file.path(
    output_dir,
    "Generalization-Summary.csv"
  )
)

# Preferred model based on training CV only
# Do not use holdout results for further tuning.

preferred_model <- cv_comparison %>%
  arrange(desc(CV_Macro_F1)) %>%
  slice(1) %>%
  pull(Model)

cat(
  "\nPreferred classifier based on CV Macro F1:",
  preferred_model,
  "\n"
)


# ============================================================
# 15. Majority-class baseline
# ============================================================

resampling_data <- readRDS(
  file.path(project_root, "data", "model_ready", "Classification-Resampling.rds")
)

training_labels <- resampling_data$train$Credit_Score

majority_class <- names(
  which.max(table(training_labels))
)

baseline_predictions <- rep(
  majority_class,
  length(tree_results$actual)
)

baseline_evaluation <- evaluate_classification(
  tree_results$actual,
  baseline_predictions,
  "Majority-Class Baseline"
)

baseline_comparison <- bind_rows(
  baseline_evaluation$overall_metrics,
  model_comparison
)

print(baseline_comparison, width = Inf)

write_csv(
  baseline_comparison,
  file.path(
    output_dir,
    "Baseline-Model-Comparison.csv"
  )
)


# ============================================================
# 16. K-means cluster evaluation
# ============================================================

# Classification metrics are not applicable
# because K-means does not predict credit score labels.

kmeans_metrics <- kmeans_results$metrics

print(kmeans_metrics, width = Inf)

write_csv(
  kmeans_metrics,
  file.path(
    output_dir,
    "KMeans-Final-Evaluation.csv"
  )
)

cluster_tuning <- kmeans_results$tuning

print(cluster_tuning)

write_csv(
  cluster_tuning,
  file.path(
    output_dir,
    "KMeans-Cluster-Tuning.csv"
  )
)


# ============================================================
# 17. Compare training and testing silhouette scores
# ============================================================

silhouette_comparison <- tibble(
  Partition = c(
    "Training",
    "Testing"
  ),
  
  Silhouette = c(
    kmeans_metrics$Training_Silhouette,
    kmeans_metrics$Testing_Silhouette
  )
)

print(silhouette_comparison)

if (anyNA(silhouette_comparison$Silhouette)) {
  warning(
    "A silhouette score is undefined for one partition."
  )
}

silhouette_plot <- ggplot(
  silhouette_comparison,
  aes(
    x = Partition,
    y = Silhouette,
    fill = Partition
  )
) +
  geom_col(
    width = 0.6,
    na.rm = TRUE
  ) +
  geom_text(
    aes(
      label = round(Silhouette, 3),
      
      vjust = if_else(
        Silhouette >= 0,
        -0.5,
        1.5
      )
    ),
    na.rm = TRUE
  ) +
  geom_hline(
    yintercept = 0,
    colour = "grey50"
  ) +
  coord_cartesian(
    ylim = c(-1, 1)
  ) +
  labs(
    title = "Training vs Testing Silhouette Score",
    x = "Data Partition",
    y = "Mean Silhouette Score"
  ) +
  theme(
    legend.position = "none"
  )

save_plot(
  silhouette_plot,
  "KMeans-Silhouette-Comparison.png"
)


# ============================================================
# 18. Cluster size and distribution evaluation
# ============================================================

cluster_distribution <- kmeans_results$assignments %>%
  mutate(
    Cluster = factor(
      Cluster,
      levels = seq_len(
        kmeans_results$best_k
      )
    ),
    
    Partition = factor(
      Partition,
      levels = c("Training", "Testing")
    )
  ) %>%
  count(
    Partition,
    Cluster,
    .drop = FALSE
  ) %>%
  group_by(Partition) %>%
  mutate(
    Percentage = safe_divide(
      n,
      sum(n)
    )
  ) %>%
  ungroup()

print(cluster_distribution)

cluster_distribution_plot <- ggplot(
  cluster_distribution,
  aes(
    x = Cluster,
    y = Percentage,
    fill = Partition
  )
) +
  geom_col(
    position = "dodge"
  ) +
  scale_y_continuous(
    labels = scales::label_percent()
  ) +
  labs(
    title = "Training and Testing Cluster Distribution",
    x = "Customer Cluster",
    y = "Proportion of Customers",
    fill = "Partition"
  )

save_plot(
  cluster_distribution_plot,
  "KMeans-Cluster-Stability.png"
)

write_csv(
  cluster_distribution,
  file.path(
    output_dir,
    "KMeans-Cluster-Distribution.csv"
  )
)


# ============================================================
# 19. Customer cluster profiles
# ============================================================

cluster_profiles <- kmeans_results$profiles

# Convert median log income back to original units

if ("Log_Annual_Income" %in%
    names(cluster_profiles)) {
  
  cluster_profiles <- cluster_profiles %>%
    mutate(
      Representative_Annual_Income =
        expm1(Log_Annual_Income)
    )
}

print(
  cluster_profiles,
  width = Inf
)

write_csv(
  cluster_profiles,
  file.path(
    output_dir,
    "Final-Customer-Segment-Profiles.csv"
  )
)


# ============================================================
# 20. Final classification evaluation summary
# ============================================================

final_summary <- generalization_summary %>%
  select(
    Model,
    Accuracy,
    Macro_Precision,
    Macro_Recall,
    Macro_F1,
    Macro_OVR_AUC,
    CV_Macro_F1
  )

print(
  final_summary,
  width = Inf
)

write_csv(
  final_summary,
  file.path(
    output_dir,
    "Final-Classification-Summary.csv"
  )
)


# ============================================================
# 21. Save complete evaluation results
# ============================================================

saveRDS(
  list(
    decision_tree = tree_evaluation,
    knn = knn_evaluation,
    
    model_comparison = model_comparison,
    
    class_comparison = class_comparison,
    
    roc_auc = roc_results,
    
    generalization = generalization_summary,
    
    baseline = baseline_comparison,
    
    preferred_classifier = preferred_model,
    
    poor_credit_detection = poor_detection,
    
    kmeans_metrics = kmeans_metrics,
    
    cluster_distribution =
      cluster_distribution,
    
    cluster_profiles = cluster_profiles
  ),
  
  file.path(
    output_dir,
    "Final-Evaluation-Results.rds"
  )
)

# Record package and R versions

capture.output(
  sessionInfo(),
  file = file.path(
    output_dir,
    "Session-Information.txt"
  )
)


# ============================================================
# 22. Final execution summary
# ============================================================

cat("\n")
cat("==========================================\n")
cat("MODEL EVALUATION COMPLETED\n")
cat("==========================================\n")

cat(
  "\nPreferred classifier based on CV:",
  preferred_model,
  "\n"
)

cat(
  "\nSelected K-means clusters:",
  kmeans_results$best_k,
  "\n"
)

cat("\nCLASSIFICATION RESULTS\n")

print(final_summary)

cat("\nCLUSTERING RESULTS\n")

print(kmeans_metrics)

cat(
  "\nResults saved to:",
  output_dir,
  "\n"
)

message("All evaluation stages completed.")
