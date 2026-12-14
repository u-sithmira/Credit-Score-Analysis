# DATA MODELLING: KNN CLASSIFICATION, DECISION TREE & K-MEANS CLUSTERING

library(dplyr)
library(recipes)
library(rpart)
library(class)
library(stats)
library(FNN)
library(cluster)

set.seed(42)

engineered_path <- "../data/processed/Credit-Score-Engineered.rds"
df <- readRDS(engineered_path)

target_col <- "Credit_Score"
id_col <- "Customer_ID"

num_cols <- names(df)[sapply(df, is.numeric)]
num_cols <- setdiff(num_cols, c(id_col, "ID", "Month"))

model_df <- df[, c(id_col, target_col, num_cols)]
model_df <- model_df[complete.cases(model_df), ]
model_df[[target_col]] <- as.factor(model_df[[target_col]])

# CUSTOMER-LEVEL TRAIN-TEST SPLIT

unique_cust <- unique(model_df[[id_col]])
train_cust <- sample(unique_cust, size = floor(0.8 * length(unique_cust)))

train_idx <- model_df[[id_col]] %in% train_cust
train_data <- model_df[train_idx, ]
test_data <- model_df[!train_idx, ]

train_y <- train_data[[target_col]]
test_y <- test_data[[target_col]]

train_x_raw <- as.matrix(train_data[, num_cols])
test_x_raw <- as.matrix(test_data[, num_cols])

train_means <- colMeans(train_x_raw)
train_sds <- apply(train_x_raw, 2, sd)
train_sds[train_sds == 0] <- 1

train_x <- scale(train_x_raw, center = train_means, scale = train_sds)
test_x <- scale(test_x_raw, center = train_means, scale = train_sds)

# OUTPUT DIRECTORIES

dir.create("../outputs/knn", recursive = TRUE, showWarnings = FALSE)
dir.create("../outputs/decision_tree", recursive = TRUE, showWarnings = FALSE)
dir.create("../outputs/kmeans", recursive = TRUE, showWarnings = FALSE)

# PART A: DECISION TREE & KNN CLASSIFICATION

# CLASSIFICATION RESAMPLING

cat("Preparing Classification Cross-Validation...\n")

customer_ids <- unique(train_data[[id_col]])
fold_id <- sample(rep(1:5, length.out = length(customer_ids)))
names(fold_id) <- customer_ids

train_fold_id <- unname(fold_id[as.character(train_data[[id_col]])])

calc_macro_f1 <- function(actual, pred) {
  lvls <- levels(actual)

  f1s <- sapply(lvls, function(l) {
    tp <- sum(actual == l & pred == l)
    fp <- sum(actual != l & pred == l)
    fn <- sum(actual == l & pred != l)

    if ((2 * tp + fp + fn) == 0) return(0)

    (2 * tp) / (2 * tp + fp + fn)
  })

  mean(f1s)
}

score_model <- function(actual, pred) {
  cm <- table(
    factor(actual, levels = levels(train_y)),
    factor(pred, levels = levels(train_y))
  )

  denom <- rowSums(cm) + colSums(cm)

  data.frame(
    Accuracy = sum(diag(cm)) / sum(cm),
    Macro_F1 = mean(ifelse(
      denom == 0, 0,
      2 * diag(cm) / denom
    ))
  )
}

# DECISION TREE CLASSIFICATION

cat("\nRunning Decision Tree Hyperparameter Tuning...\n")

cp_grid <- c(0.01, 0.005, 0.002, 0.001, 0.0005, 0.0001)

tree_results <- data.frame(
  CP = cp_grid,
  Accuracy = NA,
  Macro_F1 = NA
)

for (i in seq_along(cp_grid)) {

  cp_val <- cp_grid[i]

  fold_scores <- lapply(1:5, function(fold) {

    fold_train <- train_data[train_fold_id != fold, ]
    fold_valid <- train_data[train_fold_id == fold, ]

    fit <- rpart(
      Credit_Score ~ . - Customer_ID,
      data = fold_train,
      method = "class",
      control = rpart.control(cp = 0.0001, xval = 0)
    )

    pruned <- prune(fit, cp = cp_val)

    predictions <- predict(
      pruned,
      newdata = fold_valid,
      type = "class"
    )

    score_model(fold_valid[[target_col]], predictions)
  })

  scores <- bind_rows(fold_scores)

  tree_results$Accuracy[i] <- mean(scores$Accuracy)
  tree_results$Macro_F1[i] <- mean(scores$Macro_F1)

  cat(sprintf(
    "CP = %.4f | Accuracy = %.4f | Macro F1 = %.4f\n",
    cp_val,
    tree_results$Accuracy[i],
    tree_results$Macro_F1[i]
  ))
}

write.csv(
  tree_results,
  "../outputs/decision_tree/Decision-Tree-Tuning-Results.csv",
  row.names = FALSE
)

best_cp <- tree_results$CP[which.max(tree_results$Macro_F1)]

cat(sprintf(
  "\nBest Decision Tree CP = %.4f\n",
  best_cp
))

final_tree <- rpart(
  Credit_Score ~ . - Customer_ID,
  data = train_data,
  method = "class",
  control = rpart.control(cp = 0.0001, xval = 0)
)

final_tree <- prune(final_tree, cp = best_cp)

tree_preds <- predict(final_tree, newdata = test_data, type = "class")

tree_conf_mat <- table(
  Actual = test_y,
  Predicted = tree_preds
)

write.csv(
  as.data.frame(tree_conf_mat),
  "../outputs/decision_tree/Decision-Tree-Confusion-Matrix.csv",
  row.names = FALSE
)

tree_metrics <- score_model(test_y, tree_preds)

tree_summary <- data.frame(
  Best_CP = best_cp,
  Test_Accuracy = tree_metrics$Accuracy,
  Test_Macro_F1 = tree_metrics$Macro_F1
)

write.csv(
  tree_summary,
  "../outputs/decision_tree/Decision-Tree-Test-Metrics.csv",
  row.names = FALSE
)

png(
  "../outputs/decision_tree/Decision-Tree-Plot.png",
  width = 1000,
  height = 800,
  res = 120
)

plot(final_tree, uniform = TRUE, margin = 0.1)
text(final_tree, use.n = TRUE, all = TRUE, cex = 0.7)

dev.off()

# KNN CLASSIFICATION

cat("\nRunning KNN Hyperparameter Tuning...\n")

k_values <- c(3, 5, 7, 9, 11, 15, 21)

knn_results <- data.frame(
  k = k_values,
  Accuracy = NA,
  Macro_F1 = NA
)

for (i in seq_along(k_values)) {

  k_val <- k_values[i]

  fold_scores <- lapply(1:5, function(fold) {

    fold_train_idx <- train_fold_id != fold
    fold_valid_idx <- train_fold_id == fold

    predictions <- knn(
      train = train_x[fold_train_idx, , drop = FALSE],
      test = train_x[fold_valid_idx, , drop = FALSE],
      cl = train_y[fold_train_idx],
      k = k_val
    )

    score_model(
      train_y[fold_valid_idx],
      predictions
    )
  })

  scores <- bind_rows(fold_scores)

  knn_results$Accuracy[i] <- mean(scores$Accuracy)
  knn_results$Macro_F1[i] <- mean(scores$Macro_F1)

  cat(sprintf(
    "k = %d | Accuracy = %.4f | Macro F1 = %.4f\n",
    k_val,
    knn_results$Accuracy[i],
    knn_results$Macro_F1[i]
  ))
}

write.csv(
  knn_results,
  "../outputs/knn/KNN-Tuning-Results.csv",
  row.names = FALSE
)

best_k <- knn_results$k[which.max(knn_results$Macro_F1)]

cat(sprintf(
  "\nBest KNN k = %d\n",
  best_k
))

final_knn_preds <- knn(
  train = train_x,
  test = test_x,
  cl = train_y,
  k = best_k
)

knn_conf_mat <- table(
  Actual = test_y,
  Predicted = final_knn_preds
)

write.csv(
  as.data.frame(knn_conf_mat),
  "../outputs/knn/KNN-Confusion-Matrix.csv",
  row.names = FALSE
)

knn_metrics <- score_model(test_y, final_knn_preds)

knn_summary <- data.frame(
  Best_k = best_k,
  Test_Accuracy = knn_metrics$Accuracy,
  Test_Macro_F1 = knn_metrics$Macro_F1
)

write.csv(
  knn_summary,
  "../outputs/knn/KNN-Test-Metrics.csv",
  row.names = FALSE
)

png(
  "../outputs/knn/KNN-K-Tuning-Curve.png",
  width = 900,
  height = 600,
  res = 120
)

plot(
  knn_results$k,
  knn_results$Accuracy,
  type = "b",
  pch = 19,
  col = "#1f77b4",
  lwd = 2,
  ylim = range(c(knn_results$Accuracy, knn_results$Macro_F1)),
  xlab = "Number of Neighbors (k)",
  ylab = "Score",
  main = "KNN Hyperparameter Tuning: Accuracy & Macro F1 vs k"
)

lines(
  knn_results$k,
  knn_results$Macro_F1,
  type = "b",
  pch = 17,
  col = "#ff7f0e",
  lwd = 2
)

legend(
  "bottomright",
  legend = c("Accuracy", "Macro F1"),
  col = c("#1f77b4", "#ff7f0e"),
  pch = c(19, 17),
  lwd = 2
)

grid()
dev.off()


# PART B: K-MEANS CLUSTERING

cat("\nRunning K-Means Clustering (k = 2 to 8)...\n")

full_x <- scale(as.matrix(model_df[, num_cols]))

km_train <- scale(
  as.matrix(train_data[, num_cols]),
  center = train_means,
  scale = train_sds
)

km_test <- scale(
  as.matrix(test_data[, num_cols]),
  center = train_means,
  scale = train_sds
)

mean_silhouette <- function(labels, distances) {

  if (length(unique(labels)) < 2) {
    return(NA_real_)
  }

  mean(cluster::silhouette(labels, distances)[, "sil_width"])
}

distances <- dist(km_train)

k_range <- 2:8

km_fits <- lapply(k_range, function(k) {
  kmeans(
    km_train,
    centers = k,
    nstart = 15,
    iter.max = 100
  )
})

km_results <- bind_rows(lapply(km_fits, function(fit) {

  data.frame(
    k = nrow(fit$centers),
    Total_Within_SS = fit$tot.withinss,
    Training_Silhouette = mean_silhouette(
      fit$cluster,
      distances
    )
  )
}))

write.csv(
  km_results,
  "../outputs/kmeans/KMeans-Elbow-Metrics.csv",
  row.names = FALSE
)

png(
  "../outputs/kmeans/KMeans-Elbow-Plot.png",
  width = 900,
  height = 600,
  res = 120
)

plot(
  km_results$k,
  km_results$Total_Within_SS,
  type = "b",
  pch = 19,
  col = "#2ca02c",
  lwd = 2,
  xlab = "Number of Clusters (k)",
  ylab = "Total Within-Cluster Sum of Squares (WSS)",
  main = "K-Means Elbow Method"
)

grid()
dev.off()

best_km_index <- which.max(km_results$Training_Silhouette)

final_km <- km_fits[[best_km_index]]

best_km <- nrow(final_km$centers)

# ASSIGN TEST CUSTOMERS TO THE NEAREST TRAINING CLUSTER

squared_dist <- sapply(seq_len(best_km), function(i) {
  rowSums(sweep(km_test, 2, final_km$centers[i, ], "-")^2)
})

test_cluster <- max.col(-squared_dist, ties.method = "first")

train_cluster <- final_km$cluster

cluster_assignments <- rbind(
  data.frame(
    Customer_ID = train_data[[id_col]],
    Partition = "Training",
    Cluster = train_cluster
  ),
  data.frame(
    Customer_ID = test_data[[id_col]],
    Partition = "Testing",
    Cluster = test_cluster
  )
)

write.csv(
  cluster_assignments,
  "../outputs/kmeans/KMeans-Cluster-Assignments.csv",
  row.names = FALSE
)

# CLUSTER PROFILES

cluster_profiles <- data.frame(
  Cluster = seq_len(best_km),
  Training_Customers = as.numeric(
    table(factor(train_cluster, levels = seq_len(best_km)))
  )
)

for (col in num_cols) {

  cluster_profiles[[col]] <- sapply(seq_len(best_km), function(i) {
    median(
      train_data[[col]][train_cluster == i],
      na.rm = TRUE
    )
  })
}

write.csv(
  cluster_profiles,
  "../outputs/kmeans/KMeans-Cluster-Profiles.csv",
  row.names = FALSE
)

# CLUSTER VS CREDIT SCORE

cluster_vs_score <- table(
  Cluster = train_cluster,
  Credit_Score = train_y
)

write.csv(
  as.data.frame(cluster_vs_score),
  "../outputs/kmeans/KMeans-Cluster-vs-CreditScore.csv",
  row.names = FALSE
)

# TESTING SILHOUETTE

test_silhouette <- mean_silhouette(
  test_cluster,
  dist(km_test)
)

km_metrics <- data.frame(
  Best_K = best_km,
  Training_Silhouette = km_results$Training_Silhouette[best_km_index],
  Testing_Silhouette = test_silhouette,
  Total_Within_SS = final_km$tot.withinss
)

write.csv(
  km_metrics,
  "../outputs/kmeans/KMeans-Test-Metrics.csv",
  row.names = FALSE
)

# PCA VISUALIZATION

km_sample_idx <- sample(
  seq_len(nrow(km_train)),
  min(20000, nrow(km_train))
)

pca_res <- prcomp(
  km_train[km_sample_idx, , drop = FALSE],
  center = FALSE,
  scale. = FALSE
)

png(
  "../outputs/kmeans/KMeans-PCA-Clusters.png",
  width = 900,
  height = 600,
  res = 120
)

plot(
  pca_res$x[, 1],
  pca_res$x[, 2],
  col = train_cluster[km_sample_idx] + 1,
  pch = 16,
  cex = 0.5,
  xlab = "Principal Component 1 (PC1)",
  ylab = "Principal Component 2 (PC2)",
  main = paste("K-Means Customer Clusters (PCA Projection, k =", best_km, ")")
)

legend(
  "topright",
  legend = paste("Cluster", seq_len(best_km)),
  col = seq_len(best_km) + 1,
  pch = 16
)

grid()
dev.off()


# FINAL MODEL EVALUATION

cat("\nSaving Final Model Evaluation...\n")

evaluation_data <- list(

  decision_tree = list(
    actual = test_y,
    predicted = tree_preds,
    probabilities = predict(final_tree, newdata = test_data, type = "prob"),
    tuning = tree_results,
    best_cp = best_cp
  ),

  knn = list(
    actual = test_y,
    predicted = final_knn_preds,
    tuning = knn_results,
    best_k = best_k
  ),

  kmeans = list(
    best_k = best_km,
    tuning = km_results,
    metrics = km_metrics,
    assignments = cluster_assignments,
    profiles = cluster_profiles
  )
)

dir.create("../models", recursive = TRUE, showWarnings = FALSE)

saveRDS(
  evaluation_data,
  "../models/Model-Evaluation-Data.rds"
)

cat("\nSUCCESS! All Decision Tree, KNN and K-Means outputs saved.\n")