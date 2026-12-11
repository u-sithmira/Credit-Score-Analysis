#06. DATA MODELLING:KNN CLASSIFICATION & K-MEANS CLUSTERING (MEMBER 5)

library(class)
library(stats)

set.seed(42)

engineered_path <- "../data/processed/Credit-Score-Engineered.rds"
if (!file.exists(engineered_path)) {
  stop("Cannot find ../data/processed/Credit-Score-Engineered.rds - Check Working Directory!")
}
df <- readRDS(engineered_path)

target_col <- "Credit_Score"
id_col <- "Customer_ID"

num_cols <- names(df)[sapply(df, is.numeric)]
num_cols <- setdiff(num_cols, c(id_col, "ID", "Month"))


model_df <- df[, c(id_col, target_col, num_cols)]
model_df <- model_df[complete.cases(model_df), ]
model_df[[target_col]] <- as.factor(model_df[[target_col]])


unique_cust <- unique(model_df[[id_col]])
train_cust <- sample(unique_cust, size = floor(0.8 * length(unique_cust)))

train_idx <- model_df[[id_col]] %in% train_cust
train_data <- model_df[train_idx, ]
test_data  <- model_df[!train_idx, ]


train_x_raw <- as.matrix(train_data[, num_cols])
test_x_raw  <- as.matrix(test_data[, num_cols])

train_means <- colMeans(train_x_raw)
train_sds   <- apply(train_x_raw, 2, sd)
train_sds[train_sds == 0] <- 1

train_x <- scale(train_x_raw, center = train_means, scale = train_sds)
test_x  <- scale(test_x_raw,  center = train_means, scale = train_sds)

train_y <- train_data[[target_col]]
test_y  <- test_data[[target_col]]


dir.create("../outputs/knn", recursive = TRUE, showWarnings = FALSE)
dir.create("../outputs/kmeans", recursive = TRUE, showWarnings = FALSE)

# PART A: KNN CLASSIFICATION & HYPERPARAMETER TUNING (k)

cat("Running KNN Hyperparameter Tuning...\n")
k_values <- c(3, 5, 7, 9, 11, 15, 21)
knn_results <- data.frame(k = k_values, Accuracy = NA, Macro_F1 = NA)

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

sub_idx <- sample(seq_len(nrow(train_x)), min(15000, nrow(train_x)))
val_idx <- setdiff(seq_len(nrow(train_x)), sub_idx)
val_idx <- sample(val_idx, min(5000, length(val_idx)))

for (i in seq_along(k_values)) {
  k_val <- k_values[i]
  preds <- knn(train = train_x[sub_idx, ], test = train_x[val_idx, ],
               cl = train_y[sub_idx], k = k_val)
  knn_results$Accuracy[i] <- mean(preds == train_y[val_idx])
  knn_results$Macro_F1[i] <- calc_macro_f1(train_y[val_idx], preds)
  cat(sprintf("k = %d | Accuracy = %.4f | Macro F1 = %.4f\n",
              k_val, knn_results$Accuracy[i], knn_results$Macro_F1[i]))
}

write.csv(knn_results, "../outputs/knn/KNN-Tuning-Results.csv", row.names = FALSE)

best_k <- knn_results$k[which.max(knn_results$Macro_F1)]
cat(sprintf("\nEvaluating Final KNN Model on Test Set with Best k = %d...\n", best_k))

final_knn_preds <- knn(train = train_x[sub_idx, ], test = test_x,
                       cl = train_y[sub_idx], k = best_k)

conf_mat <- table(Actual = test_y, Predicted = final_knn_preds)
write.csv(as.data.frame(conf_mat), "../outputs/knn/KNN-Confusion-Matrix.csv", row.names = FALSE)

test_acc <- mean(final_knn_preds == test_y)
test_f1  <- calc_macro_f1(test_y, final_knn_preds)
summary_knn <- data.frame(Best_k = best_k, Test_Accuracy = test_acc, Test_Macro_F1 = test_f1)
write.csv(summary_knn, "../outputs/knn/KNN-Test-Metrics.csv", row.names = FALSE)

png("../outputs/knn/KNN-K-Tuning-Curve.png", width = 900, height = 600, res = 120)
plot(knn_results$k, knn_results$Accuracy, type = "b", pch = 19, col = "#1f77b4", lwd = 2,
     ylim = range(c(knn_results$Accuracy, knn_results$Macro_F1)),
     xlab = "Number of Neighbors (k)", ylab = "Score",
     main = "KNN Hyperparameter Tuning: Accuracy & Macro F1 vs k")
lines(knn_results$k, knn_results$Macro_F1, type = "b", pch = 17, col = "#ff7f0e", lwd = 2)
legend("bottomright", legend = c("Accuracy", "Macro F1"),
       col = c("#1f77b4", "#ff7f0e"), pch = c(19, 17), lwd = 2)
grid()
dev.off()


# PART B: K-MEANS CLUSTERING 
cat("\nRunning K-Means Clustering (k = 2 to 8)...\n")

full_x <- scale(as.matrix(model_df[, num_cols]))
km_sample_idx <- sample(seq_len(nrow(full_x)), min(20000, nrow(full_x)))
km_sample <- full_x[km_sample_idx, ]

k_range <- 2:8
wss_values <- numeric(length(k_range))

for (i in seq_along(k_range)) {
  km_fit <- kmeans(km_sample, centers = k_range[i], nstart = 10, iter.max = 50)
  wss_values[i] <- km_fit$tot.withinss
}

elbow_df <- data.frame(k = k_range, Total_Within_SS = wss_values)
write.csv(elbow_df, "../outputs/kmeans/KMeans-Elbow-Metrics.csv", row.names = FALSE)

png("../outputs/kmeans/KMeans-Elbow-Plot.png", width = 900, height = 600, res = 120)
plot(k_range, wss_values, type = "b", pch = 19, col = "#2ca02c", lwd = 2,
     xlab = "Number of Clusters (k)", ylab = "Total Within-Cluster Sum of Squares (WSS)",
     main = "K-Means Elbow Method for Optimal Cluster Selection")
grid()
dev.off()

final_km <- kmeans(full_x, centers = 3, nstart = 15, iter.max = 100)
model_df$Cluster <- factor(paste0("Cluster_", final_km$cluster))

cluster_vs_score <- table(Cluster = model_df$Cluster, Credit_Score = model_df[[target_col]])
write.csv(as.data.frame(cluster_vs_score), "../outputs/kmeans/KMeans-Cluster-vs-CreditScore.csv", row.names = FALSE)

cluster_profiles <- aggregate(model_df[, num_cols], by = list(Cluster = model_df$Cluster), FUN = mean)
write.csv(cluster_profiles, "../outputs/kmeans/KMeans-Cluster-Profiles.csv", row.names = FALSE)

pca_res <- prcomp(full_x[km_sample_idx, ], center = FALSE, scale. = FALSE)
png("../outputs/kmeans/KMeans-PCA-Clusters.png", width = 900, height = 600, res = 120)
plot(pca_res$x[, 1], pca_res$x[, 2], col = as.numeric(model_df$Cluster[km_sample_idx]) + 1,
     pch = 16, cex = 0.5, xlab = "Principal Component 1 (PC1)", ylab = "Principal Component 2 (PC2)",
     main = "K-Means Customer Clusters (PCA Projection, k = 3)")
legend("topright", legend = levels(model_df$Cluster), col = 2:4, pch = 16)
grid()
dev.off()

cat("\nSUCCESS! All KNN and K-Means outputs saved to ../outputs/knn/ and ../outputs/kmeans/\n")