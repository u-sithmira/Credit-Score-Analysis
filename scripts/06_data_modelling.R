# 06 - Data modelling. Run after 05, from the project root or scripts/.
library(dplyr)
library(recipes)
library(rpart)

set.seed(42)
root <- if (dir.exists("data/model_ready")) "." else ".."
load_data <- function(name) {
  path <- file.path(root, "data", "model_ready", paste0(name, ".rds"))
  if (!file.exists(path)) stop("Run 05 first. Missing file: ", path)
  readRDS(path)
}
cv <- load_data("Classification-Resampling")
dt <- load_data("Decision-Tree-Data")
kn <- load_data("KNN-Data")
km <- load_data("KMeans-Data")

# Check that all models use the same customers and holdout.
stopifnot(
  identical(cv$customer_ids, dt$train_customer_ids),
  identical(cv$customer_ids, kn$train_customer_ids),
  identical(cv$train$Credit_Score, dt$train$Credit_Score),
  identical(cv$train$Credit_Score, kn$train$Credit_Score),
  identical(dt$test_customer_ids, kn$test_customer_ids),
  identical(dt$test$Credit_Score, kn$test$Credit_Score),
  !any(cv$customer_ids %in% dt$test_customer_ids),
  !anyNA(cv$fold_id), setequal(cv$fold_id, 1:5),
  all(cv$fold_id == cv$fold_id[match(cv$customer_ids, cv$customer_ids)]),
  !anyDuplicated(km$train_customer_ids), !anyDuplicated(km$test_customer_ids),
  setequal(km$train_customer_ids, cv$customer_ids),
  setequal(km$test_customer_ids, dt$test_customer_ids)
)

# 1. Fit preprocessing separately inside every training fold.
prepare <- function(recipe, validation) {
  fitted <- prep(recipe, training = cv$train[!validation, ])
  list(train = bake(fitted, new_data = NULL),
       test = bake(fitted, new_data = cv$train[validation, ]))
}

cp_grid <- c(0.01, 0.005, 0.002, 0.001, 0.0005, 0.0001)
k_grid <- c(3, 5, 7, 9, 11, 15, 21)

grow_tree <- function(data) {
  rpart(Credit_Score ~ ., data = data, method = "class", model = TRUE,
        control = rpart.control(cp = min(cp_grid), xval = 0))
}

# One neighbour search per fold. Return vote shares for every class.
knn_probs <- function(data, ks) {
  x <- as.matrix(select(data$train, -Credit_Score))
  query <- as.matrix(select(data$test, -Credit_Score))
  y <- data$train$Credit_Score
  ids <- FNN::get.knnx(x, query, k = max(ks))$nn.index
  votes <- matrix(as.integer(y)[ids], nrow = nrow(query))
  lapply(ks, function(k) {
    neighbours <- votes[, seq_len(k), drop = FALSE]
    p <- sapply(seq_along(levels(y)), function(i) rowMeans(neighbours == i))
    colnames(p) <- levels(y)
    p
  })
}

predict_class <- function(p) {
  factor(colnames(p)[max.col(p, ties.method = "first")], levels = colnames(p))
}

score <- function(actual, p) {
  cm <- table(actual, predict_class(p))
  den <- rowSums(cm) + colSums(cm)
  tibble(Accuracy = sum(diag(cm)) / sum(cm),
         Macro_F1 = mean(ifelse(den == 0, 0, 2 * diag(cm) / den)))
}

# 2. Tune both classifiers by mean validation macro F1.
folds <- lapply(1:5, function(i) {
  message("Validating fold ", i, " of 5")
  valid <- cv$fold_id == i
  actual <- cv$train$Credit_Score[valid]
  tree_data <- prepare(cv$tree_recipe, valid)
  fit <- grow_tree(tree_data$train)
  tree_scores <- bind_rows(lapply(cp_grid, function(cp) {
    p <- predict(prune(fit, cp = cp), tree_data$test, type = "prob")
    score(actual, p)
  }))
  probs <- knn_probs(prepare(cv$knn_recipe, valid), k_grid)
  knn_scores <- bind_rows(lapply(probs, function(p) score(actual, p)))
  list(tree = mutate(tree_scores, CP = cp_grid),
       knn = mutate(knn_scores, K = k_grid))
})

summarise_cv <- function(model, parameter) {
  bind_rows(lapply(folds, "[[", model)) %>%
    group_by({{ parameter }}) %>%
    summarise(Mean_Accuracy = mean(Accuracy),
              Mean_Macro_F1 = mean(Macro_F1),
              SD_Macro_F1 = sd(Macro_F1), .groups = "drop")
}
tree_cv <- summarise_cv("tree", CP)
knn_cv <- summarise_cv("knn", K)
best_cp <- tree_cv$CP[which.max(tree_cv$Mean_Macro_F1)]
best_k <- knn_cv$K[which.max(knn_cv$Mean_Macro_F1)]

# 3. Fit on all training records and predict the untouched test set.
message("Predicting test records")
final_tree <- prune(grow_tree(dt$train), cp = best_cp)
tree_p <- predict(final_tree, dt$test, type = "prob")
knn_p <- knn_probs(kn, best_k)[[1]]
actual <- dt$test$Credit_Score

classifier <- function(p, tuning) {
  stopifnot(nrow(p) == length(actual), identical(colnames(p), levels(actual)),
            all(is.finite(p)), all(p >= 0), all(abs(rowSums(p) - 1) < 1e-6))
  list(actual = actual, predicted = predict_class(p),
       probabilities = p, tuning = tuning)
}
tree_result <- classifier(tree_p, tree_cv)
tree_result$best_cp <- best_cp
knn_result <- classifier(knn_p, knn_cv)
knn_result$best_k <- best_k

# 4. K-means on one row per customer. Choose K using training data only.
message("Fitting customer clusters")
x <- as.matrix(km$train)
test <- as.matrix(km$test)
sil <- function(labels, distances) {
  if (length(unique(labels)) < 2) return(NA_real_)
  mean(cluster::silhouette(labels, distances)[, "sil_width"])
}
train_dist <- dist(x)
fits <- lapply(2:8, function(k) kmeans(x, k, nstart = 15, iter.max = 100))
km_tuning <- bind_rows(lapply(fits, function(fit) {
  tibble(K = nrow(fit$centers), Total_Within_SS = fit$tot.withinss,
         Training_Silhouette = sil(fit$cluster, train_dist))
}))
rm(train_dist)
selected <- which.max(km_tuning$Training_Silhouette)
fit <- fits[[selected]]
best_km <- nrow(fit$centers)

# Assign held-out customers to their nearest training centre.
d2 <- sapply(seq_len(best_km), function(i) {
  rowSums(sweep(test, 2, fit$centers[i, ], "-")^2)
})
test_cluster <- max.col(-d2, ties.method = "first")
metrics <- mutate(km_tuning[selected, ],
                  Testing_Silhouette = sil(test_cluster, dist(test)))
assignments <- bind_rows(
  tibble(Customer_ID = km$train_customer_ids, Partition = "Training",
         Cluster = fit$cluster),
  tibble(Customer_ID = km$test_customer_ids, Partition = "Testing",
         Cluster = test_cluster)
)
profiles <- km$train_original %>%
  mutate(Cluster = fit$cluster) %>%
  group_by(Cluster) %>%
  summarise(Training_Customers = n(),
            across(all_of(colnames(x)), ~ median(.x, na.rm = TRUE)),
            .groups = "drop")

# 5. Save the complete input required by 07.
evaluation_data <- list(
  decision_tree = tree_result, knn = knn_result,
  kmeans = list(best_k = best_km, tuning = km_tuning, metrics = metrics,
                assignments = assignments, profiles = profiles)
)
dir.create(file.path(root, "models"), recursive = TRUE, showWarnings = FALSE)
destination <- file.path(root, "models", "Model-Evaluation-Data.rds")
saveRDS(evaluation_data, destination)
message("Saved ", destination)

# 6. Export model tables.
out <- function(folder, name) file.path(root, "outputs", folder, name)
for (folder in c("decision_tree", "knn", "kmeans")) {
  dir.create(file.path(root, "outputs", folder), recursive = TRUE, showWarnings = FALSE)
}
export_classifier <- function(result, folder, name, parameter) {
  csv <- function(data, suffix) {
    write.csv(data, out(folder, paste0(name, "-", suffix, ".csv")), row.names = FALSE)
  }
  csv(result$tuning, "Tuning-Results")
  cm <- table(Actual = result$actual, Predicted = result$predicted)
  csv(as.data.frame(cm), "Confusion-Matrix")
  s <- score(result$actual, result$probabilities)
  csv(mutate(parameter, Test_Accuracy = s$Accuracy, Test_Macro_F1 = s$Macro_F1),
      "Test-Metrics")
}
export_classifier(tree_result, "decision_tree", "Decision-Tree", tibble(Best_CP = best_cp))
export_classifier(knn_result, "knn", "KNN", tibble(Best_k = best_k))

km_csv <- function(data, name) {
  write.csv(data, out("kmeans", paste0("KMeans-", name, ".csv")), row.names = FALSE)
}
km_csv(km_tuning, "Elbow-Metrics")
km_csv(metrics, "Test-Metrics")
km_csv(assignments, "Cluster-Assignments")
km_csv(profiles, "Cluster-Profiles")
# This cross-tab counts monthly training records, not distinct customers.
monthly_cluster <- fit$cluster[match(cv$customer_ids, km$train_customer_ids)]
km_csv(as.data.frame(table(Cluster = monthly_cluster, Credit_Score = cv$train$Credit_Score)),
       "Cluster-vs-CreditScore")

# 7. Save the four model plots.
save_plot <- function(path, draw, width = 1500, height = 950) {
  png(path, width = width, height = height, res = 150)
  on.exit(dev.off())
  force(draw)
}
save_plot(out("decision_tree", "Decision-Tree-Plot.png"), {
  rpart.plot::rpart.plot(final_tree, type = 2, extra = 104, fallen.leaves = TRUE,
                         main = "Decision tree for credit score")
}, 3000, 1800)
save_plot(out("knn", "KNN-K-Tuning-Curve.png"), {
  matplot(knn_cv$K, knn_cv[c("Mean_Accuracy", "Mean_Macro_F1")],
          type = "b", lty = 1, pch = c(16, 17), col = c("#2874A6", "#27866E"),
          xlab = "Number of neighbours", ylab = "Mean validation score",
          main = "KNN performance across five customer folds")
  legend("topleft", c("Accuracy", "Macro F1"), lty = 1, pch = c(16, 17),
         col = c("#2874A6", "#27866E"), bty = "n")
})
save_plot(out("kmeans", "KMeans-Elbow-Plot.png"), {
  plot(km_tuning$K, km_tuning$Total_Within_SS, type = "b", pch = 16,
       col = "#2874A6", xlab = "Number of clusters", ylab = "Within-cluster sum of squares",
       main = "K-means elbow plot for training customers")
})
save_plot(out("kmeans", "KMeans-PCA-Clusters.png"), {
  pcs <- prcomp(x, center = FALSE, scale. = FALSE)$x
  colours <- hcl.colors(best_km, "Dark 3")
  plot(pcs[, 1], pcs[, 2], col = adjustcolor(colours[fit$cluster], alpha.f = 0.55),
       pch = 16, cex = 0.6, xlab = "PC1", ylab = "PC2",
       main = "Training customers by cluster")
  legend("topright", paste("Cluster", seq_len(best_km)), col = colours, pch = 16)
})
message("Modelling complete. Run 07_model_evaluation.R next.")
