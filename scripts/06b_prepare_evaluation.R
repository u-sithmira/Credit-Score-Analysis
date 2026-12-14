library(dplyr)
library(recipes)
library(rpart)

set.seed(42)
root <- if (dir.exists("data/model_ready")) "." else ".."
read_input <- function(name) {
  readRDS(file.path(root, "data", "model_ready", paste0(name, ".rds")))
}
cv <- read_input("Classification-Resampling")
tree <- read_input("Decision-Tree-Data")
knn_data <- read_input("KNN-Data")
km <- read_input("KMeans-Data")

stopifnot(
  identical(cv$customer_ids, tree$train_customer_ids),
  identical(cv$customer_ids, knn_data$train_customer_ids),
  identical(cv$train$Credit_Score, tree$train$Credit_Score),
  identical(cv$train$Credit_Score, knn_data$train$Credit_Score),
  identical(tree$test_customer_ids, knn_data$test_customer_ids),
  identical(tree$test$Credit_Score, knn_data$test$Credit_Score),
  !any(cv$customer_ids %in% tree$test_customer_ids),
  setequal(km$train_customer_ids, cv$customer_ids),
  setequal(km$test_customer_ids, tree$test_customer_ids),
  !anyNA(cv$fold_id),
  all(cv$fold_id == cv$fold_id[match(cv$customer_ids, cv$customer_ids)])
)

cp_grid <- c(0.01, 0.005, 0.002, 0.001, 0.0005, 0.0001)
k_grid <- c(3, 5, 7, 9, 11, 15, 21)

prepare_fold <- function(rec, validation) {
  fitted <- prep(rec, training = cv$train[!validation, ])
  list(train = bake(fitted, new_data = NULL),
       test = bake(fitted, new_data = cv$train[validation, ]))
}

tree_probs <- function(data, cp_values) {
  fit <- rpart(Credit_Score ~ ., data = data$train, method = "class",
               control = rpart.control(cp = min(cp_grid), xval = 0))
  lapply(cp_values, function(cp) {
    predict(prune(fit, cp = cp), newdata = data$test, type = "prob")
  })
}

knn_probs <- function(data, k_values) {
  x <- as.matrix(select(data$train, -Credit_Score))
  query <- as.matrix(select(data$test, -Credit_Score))
  index <- FNN::get.knnx(x, query, k = max(k_values))$nn.index
  y <- data$train$Credit_Score
  votes <- matrix(as.integer(y)[index], nrow = nrow(query))
  lapply(k_values, function(k) {
    neighbours <- votes[, seq_len(k), drop = FALSE]
    prob <- sapply(seq_along(levels(y)), function(i) rowMeans(neighbours == i))
    colnames(prob) <- levels(y)
    prob
  })
}

predict_class <- function(prob) {
  factor(colnames(prob)[max.col(prob, ties.method = "first")],
         levels = colnames(prob))
}

score_fold <- function(actual, probabilities) {
  bind_rows(lapply(probabilities, function(prob) {
    cm <- table(actual, predict_class(prob))
    denom <- rowSums(cm) + colSums(cm)
    tibble(Accuracy = sum(diag(cm)) / sum(cm),
           Macro_F1 = mean(ifelse(denom == 0, 0, 2 * diag(cm) / denom)))
  }))
}

fold_results <- lapply(sort(unique(cv$fold_id)), function(fold) {
  message("Validating classifiers on customer fold ", fold)
  validation <- cv$fold_id == fold
  actual <- cv$train$Credit_Score[validation]
  tree_fold <- prepare_fold(cv$tree_recipe, validation)
  knn_fold <- prepare_fold(cv$knn_recipe, validation)
  list(
    tree = mutate(score_fold(actual, tree_probs(tree_fold, cp_grid)), CP = cp_grid),
    knn = mutate(score_fold(actual, knn_probs(knn_fold, k_grid)), K = k_grid)
  )
})

summarize_folds <- function(model, parameter) {
  bind_rows(lapply(fold_results, "[[", model)) %>%
    group_by({{ parameter }}) %>%
    summarise(Mean_Accuracy = mean(Accuracy), Mean_Macro_F1 = mean(Macro_F1),
              SD_Macro_F1 = sd(Macro_F1), .groups = "drop")
}
tree_tuning <- summarize_folds("tree", CP)
knn_tuning <- summarize_folds("knn", K)
best_cp <- tree_tuning$CP[which.max(tree_tuning$Mean_Macro_F1)]
best_k <- knn_tuning$K[which.max(knn_tuning$Mean_Macro_F1)]

message("Predicting the held-out records using all training records")
tree_prob <- tree_probs(tree, best_cp)[[1]]
knn_prob <- knn_probs(knn_data, best_k)[[1]]

mean_silhouette <- function(labels, distances) {
  if (length(unique(labels)) < 2) return(NA_real_)
  mean(cluster::silhouette(labels, distances)[, "sil_width"])
}

fit_clusters <- function(data) {
  x <- as.matrix(data$train)
  test <- as.matrix(data$test)
  distances <- dist(x)
  fits <- lapply(2:8, function(k) {
    kmeans(x, centers = k, nstart = 15, iter.max = 100)
  })
  tuning <- bind_rows(lapply(fits, function(fit) {
    tibble(K = nrow(fit$centers), Total_Within_SS = fit$tot.withinss,
           Training_Silhouette = mean_silhouette(fit$cluster, distances))
  }))
  selected <- which.max(tuning$Training_Silhouette)
  fit <- fits[[selected]]
  squared_dist <- sapply(seq_len(nrow(fit$centers)), function(i) {
    rowSums(sweep(test, 2, fit$centers[i, ], "-")^2)
  })
  test_cluster <- max.col(-squared_dist, ties.method = "first")
  metrics <- mutate(tuning[selected, ],
                    Testing_Silhouette = mean_silhouette(test_cluster, dist(test)))
  assignments <- bind_rows(
    tibble(Customer_ID = data$train_customer_ids, Partition = "Training",
           Cluster = fit$cluster),
    tibble(Customer_ID = data$test_customer_ids, Partition = "Testing",
           Cluster = test_cluster)
  )
  profiles <- data$train_original %>%
    mutate(Cluster = fit$cluster) %>%
    group_by(Cluster) %>%
    summarise(Training_Customers = n(),
              across(all_of(colnames(x)), ~ median(.x, na.rm = TRUE)),
              .groups = "drop")
  list(best_k = nrow(fit$centers), tuning = tuning, metrics = metrics,
       assignments = assignments, profiles = profiles)
}

message("Evaluating customer clusters")
evaluation_data <- list(
  decision_tree = list(actual = tree$test$Credit_Score,
                       predicted = predict_class(tree_prob),
                       probabilities = tree_prob, tuning = tree_tuning,
                       best_cp = best_cp),
  knn = list(actual = knn_data$test$Credit_Score,
             predicted = predict_class(knn_prob),
             probabilities = knn_prob, tuning = knn_tuning, best_k = best_k),
  kmeans = fit_clusters(km)
)

dir.create(file.path(root, "models"), showWarnings = FALSE)
destination <- file.path(root, "models", "Model-Evaluation-Data.rds")
saveRDS(evaluation_data, destination)
message("Saved ", destination)
