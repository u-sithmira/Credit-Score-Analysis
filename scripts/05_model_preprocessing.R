    # MODEL PREPROCESSING

# Load required packages
library(tidyverse)
library(recipes)

set.seed(42)


# Load feature-engineered dataset
dataset <- readRDS(
  "../data/processed/Credit-Score-Engineered.rds"
)

glimpse(dataset)
summary(dataset)
colSums(is.na(dataset))


  # Configure output directories
model_data_dir <- "../data/model_ready"
dir.create(
  model_data_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

output_dir <- "../outputs/preprocessing"
dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)


  # Load existing customer-based split
customer_split <- read_csv(
  "../outputs/eda/Customer-Split.csv",
  col_types = cols(
    Customer_ID = col_character(),
    Partition = col_character()
  )
)

dataset <- dataset %>%
  mutate(
    Customer_ID = as.character(Customer_ID)
  )

# Validate customer split
stopifnot(
  !anyNA(dataset$Customer_ID),
  !anyDuplicated(customer_split$Customer_ID),
  all(
    customer_split$Partition %in%
      c("Training", "Testing")
  ),
  setequal(
    unique(dataset$Customer_ID),
    customer_split$Customer_ID
  )
)

training_ids <- customer_split %>%
  filter(Partition == "Training") %>%
  pull(Customer_ID)

testing_ids <- customer_split %>%
  filter(Partition == "Testing") %>%
  pull(Customer_ID)

train_data <- dataset %>%
  filter(Customer_ID %in% training_ids)

test_data <- dataset %>%
  filter(Customer_ID %in% testing_ids)

# Ensure that no customer appears in both datasets
stopifnot(
  length(
    intersect(training_ids, testing_ids)
  ) == 0,
  nrow(train_data) > 0,
  nrow(test_data) > 0,
  nrow(train_data) + nrow(test_data) ==
    nrow(dataset)
)

cat("Training observations:", nrow(train_data), "\n")
cat("Testing observations:", nrow(test_data), "\n")

cat(
  "Training customers:",
  n_distinct(train_data$Customer_ID),
  "\n"
)

cat(
  "Testing customers:",
  n_distinct(test_data$Customer_ID),
  "\n"
)


    #  Classification feature selection

# Numerical predictors
numeric_predictors <- c(
  "Log_Annual_Income",
  "Num_Bank_Accounts",
  "Num_Credit_Card",
  "Interest_Rate",
  "Num_of_Loan",
  "Delay_from_due_date",
  "Num_of_Delayed_Payment",
  "Changed_Credit_Limit",
  "Num_Credit_Inquiries",
  "Credit_Utilization_Ratio",
  "Credit_History_Years",
  "Debt_to_Annual_Income",
  "EMI_to_Income_Ratio",
  "Investment_Ratio",
  "Balance_to_Income_Ratio"
)

  # Nominal categorical predictors

categorical_predictors <- c(
  "Payment_of_Min_Amount",
  "Payment_Behaviour"
)

selected_predictors <- c(
  numeric_predictors,
  categorical_predictors
)

  # Verify required columns
stopifnot(
  all(
    c(selected_predictors, "Credit_Score") %in%
      names(dataset)
  )
)

  # Prepare classification data Function
prepare_classification <- function(data) {
  
  data %>%
    select(
      all_of(selected_predictors),
      Credit_Score
    ) %>%
    mutate(
      
      across(
        all_of(numeric_predictors),
        ~ replace(
          .x,
          !is.finite(.x),
          NA_real_
        )
      ),
      
      across(
        all_of(categorical_predictors),
        as.character
      ),
      
      Credit_Score = factor(
        Credit_Score,
        levels = c(
          "Poor",
          "Standard",
          "Good"
        )
      )
    )
}

classification_train <- prepare_classification(
  train_data
)

classification_test <- prepare_classification(
  test_data
)

  # Validate target labels
stopifnot(
  !anyNA(classification_train$Credit_Score),
  !anyNA(classification_test$Credit_Score),
  all(table(classification_train$Credit_Score) > 0),
  all(table(classification_test$Credit_Score) > 0)
)


# Investigate classification class balance
class_distribution <- bind_rows(
  
  classification_train %>%
    count(Credit_Score) %>%
    mutate(Partition = "Training"),
  
  classification_test %>%
    count(Credit_Score) %>%
    mutate(Partition = "Testing")
  
) %>%
  group_by(Partition) %>%
  mutate(
    Percentage = round(
      n / sum(n) * 100,
      2
    )
  ) %>%
  ungroup()

print(class_distribution)

write_csv(
  class_distribution,
  file.path(
    output_dir,
    "Classification-Class-Distribution.csv"
  )
)


  #  Check entirely missing predictors
check_predictors <- function(data) {
  
  missing_columns <- names(data)[
    vapply(
      data,
      function(x) all(is.na(x)),
      logical(1)
    )
  ]
  
  if (length(missing_columns) > 0) {
    
    stop(
      paste(
        "Entirely missing predictors:",
        paste(missing_columns, collapse = ", ")
      )
    )
  }
}

check_predictors(
  classification_train %>%
    select(-Credit_Score)
)


  #  Decision Tree preprocessing recipe

# Median imputation for numerical variables
# Mode imputation for categorical variables
# One-hot encoding
# Removal of zero-variance predictors

tree_recipe <- recipe(
  Credit_Score ~ .,
  data = classification_train
) %>%
  
  step_novel(
    all_nominal_predictors()
  ) %>%
  
  step_impute_median(
    all_numeric_predictors()
  ) %>%
  
  step_impute_mode(
    all_nominal_predictors()
  ) %>%
  
  step_zv(
    all_predictors()
  ) %>%
  
  step_dummy(
    all_nominal_predictors(),
    one_hot = TRUE
  ) %>%
  
  step_zv(
    all_predictors()
  )

# Estimate preprocessing parameters from training data
tree_prepared <- prep(
  tree_recipe,
  training = classification_train
)

# Apply identical preprocessing to both partitions

tree_train <- bake(
  tree_prepared,
  new_data = classification_train
)

tree_test <- bake(
  tree_prepared,
  new_data = classification_test
)

glimpse(tree_train)
summary(tree_train)


  #  KNN preprocessing recipe

# Numerical imputation
# Categorical imputation
# Z-score standardization of numerical predictors
# One-hot encoding

knn_recipe <- recipe(
  Credit_Score ~ .,
  data = classification_train
) %>%
  
  step_novel(
    all_nominal_predictors()
  ) %>%
  
  step_impute_median(
    all_numeric_predictors()
  ) %>%
  
  step_impute_mode(
    all_nominal_predictors()
  ) %>%
  
  step_zv(
    all_predictors()
  ) %>%
  
  step_normalize(
    all_numeric_predictors()
  ) %>%
  
  step_dummy(
    all_nominal_predictors(),
    one_hot = TRUE
  ) %>%
  
  step_zv(
    all_predictors()
  )

# Fit preprocessing on training data only

knn_prepared <- prep(
  knn_recipe,
  training = classification_train
)

knn_train <- bake(
  knn_prepared,
  new_data = classification_train
)

knn_test <- bake(
  knn_prepared,
  new_data = classification_test
)

glimpse(knn_train)
summary(knn_train)


  #  Create customer-based cross-validation folds

# Keep observations belonging to the same customer
# within the same cross-validation fold.

number_of_folds <- 5

stopifnot(
  length(training_ids) >= number_of_folds
)

set.seed(42)

customer_folds <- tibble(
  
  Customer_ID = training_ids,
  
  Fold = sample(
    rep(
      seq_len(number_of_folds),
      length.out = length(training_ids)
    )
  )
)

training_fold_id <- customer_folds$Fold[
  match(
    train_data$Customer_ID,
    customer_folds$Customer_ID
  )
]

stopifnot(
  !anyNA(training_fold_id)
)

print(table(training_fold_id))

# Check class availability in every fold

fold_distribution <- tibble(
  Fold = training_fold_id,
  Credit_Score = classification_train$Credit_Score
) %>%
  count(
    Fold,
    Credit_Score,
    .drop = FALSE
  ) %>%
  complete(
    Fold = seq_len(number_of_folds),
    Credit_Score,
    fill = list(n = 0)
  )

print(fold_distribution)

stopifnot(
  all(fold_distribution$n > 0)
)

write_csv(
  customer_folds,
  file.path(
    output_dir,
    "Cross-Validation-Customer-Folds.csv"
  )
)

# Save unprepared recipes and training records.
# During cross-validation, preprocessing must be
# re-estimated separately within each training fold.


  #  Select K-means clustering features

# Use financial characteristics without Credit_Score.
clustering_features <- c(
  "Log_Annual_Income",
  "Debt_to_Annual_Income",
  "EMI_to_Income_Ratio",
  "Investment_Ratio",
  "Balance_to_Income_Ratio",
  "Delay_from_due_date",
  "Num_of_Delayed_Payment",
  "Credit_Utilization_Ratio",
  "Credit_History_Years",
  "Num_of_Loan"
)
stopifnot(
  all(clustering_features %in% names(dataset))
)


  #  Aggregate monthly records by customer

# K-means should produce customer segments rather
# than separate segments for each monthly record.

safe_median <- function(x) {
  
  x <- x[is.finite(x)]
  
  if (length(x) == 0) {
    return(NA_real_)
  }
  
  median(x)
}

aggregate_customers <- function(data) {
  
  data %>%
    group_by(Customer_ID) %>%
    summarise(
      
      across(
        all_of(clustering_features),
        safe_median
      ),
      
      .groups = "drop"
    )
}

cluster_train_customers <- aggregate_customers(
  train_data
)

cluster_test_customers <- aggregate_customers(
  test_data
)

# Preserve customer identifiers separately
cluster_train_ids <-
  cluster_train_customers$Customer_ID

cluster_test_ids <-
  cluster_test_customers$Customer_ID

# Remove identifiers from clustering predictors
cluster_train_raw <- cluster_train_customers %>%
  select(-Customer_ID)

cluster_test_raw <- cluster_test_customers %>%
  select(-Customer_ID)

check_predictors(cluster_train_raw)

summary(cluster_train_raw)


  #  K-means preprocessing recipe

cluster_recipe <- recipe(
  ~ .,
  data = cluster_train_raw
) %>%
  
  step_impute_median(
    all_numeric_predictors()
  ) %>%
  
  step_zv(
    all_predictors()
  ) %>%
  
  step_normalize(
    all_numeric_predictors()
  )

# Fit imputation and scaling using training customers

cluster_prepared <- prep(
  cluster_recipe,
  training = cluster_train_raw
)

cluster_train <- bake(
  cluster_prepared,
  new_data = cluster_train_raw
)

cluster_test <- bake(
  cluster_prepared,
  new_data = cluster_test_raw
)

summary(cluster_train)


  #  Validate model-ready datasets

validate_model_data <- function(
    train,
    test,
    target = NULL
) {
  
  if (!is.null(target)) {
    
    train <- train %>%
      select(-all_of(target))
    
    test <- test %>%
      select(-all_of(target))
  }
  
  stopifnot(
    
    # Both datasets contain observations
    nrow(train) > 0,
    nrow(test) > 0,
    
    # At least one predictor exists
    ncol(train) > 0,
    
    # Identical predictor columns
    identical(
      names(train),
      names(test)
    ),
    
    # Numerical predictors
    all(
      vapply(train, is.numeric, logical(1))
    ),
    
    all(
      vapply(test, is.numeric, logical(1))
    ),
    
    # No missing or infinite predictor values
    all(is.finite(as.matrix(train))),
    all(is.finite(as.matrix(test)))
  )
  
  message("Model dataset validation passed.")
}

validate_model_data(
  tree_train,
  tree_test,
  target = "Credit_Score"
)

validate_model_data(
  knn_train,
  knn_test,
  target = "Credit_Score"
)

validate_model_data(
  cluster_train,
  cluster_test
)

  # Verify that classification labels remain unchanged

stopifnot(
  
  identical(
    tree_train$Credit_Score,
    classification_train$Credit_Score
  ),
  
  identical(
    tree_test$Credit_Score,
    classification_test$Credit_Score
  ),
  
  identical(
    knn_train$Credit_Score,
    classification_train$Credit_Score
  ),
  
  identical(
    knn_test$Credit_Score,
    classification_test$Credit_Score
  )
)


  #  Validate standardized clustering variables

scaling_summary <- tibble(
  
  Variable = names(cluster_train),
  
  Training_Mean = round(
    colMeans(cluster_train),
    6
  ),
  
  Training_SD = round(
    sapply(cluster_train, sd),
    6
  )
)

print(scaling_summary)

write_csv(
  scaling_summary,
  file.path(
    output_dir,
    "Clustering-Scaling-Summary.csv"
  )
)


  #  Save Decision Tree datasets

saveRDS(
  
  list(
    train = tree_train,
    test = tree_test,
    recipe = tree_prepared,
    train_customer_ids = train_data$Customer_ID,
    test_customer_ids = test_data$Customer_ID
  ),
  
  file.path(
    model_data_dir,
    "Decision-Tree-Data.rds"
  )
)

write_csv(
  tree_train,
  file.path(
    model_data_dir,
    "Decision-Tree-Train.csv"
  )
)

write_csv(
  tree_test,
  file.path(
    model_data_dir,
    "Decision-Tree-Test.csv"
  )
)


  #  Save KNN datasets

saveRDS(
  
  list(
    train = knn_train,
    test = knn_test,
    recipe = knn_prepared,
    train_customer_ids = train_data$Customer_ID,
    test_customer_ids = test_data$Customer_ID
  ),
  
  file.path(
    model_data_dir,
    "KNN-Data.rds"
  )
)

write_csv(
  knn_train,
  file.path(
    model_data_dir,
    "KNN-Train.csv"
  )
)

write_csv(
  knn_test,
  file.path(
    model_data_dir,
    "KNN-Test.csv"
  )
)


  #  Save classification resampling data

# Use this file for leakage-safe hyperparameter tuning
# and grouped cross-validation.

saveRDS(
  
  list(
    train = classification_train,
    customer_ids = train_data$Customer_ID,
    fold_id = training_fold_id,
    tree_recipe = tree_recipe,
    knn_recipe = knn_recipe
  ),
  
  file.path(
    model_data_dir,
    "Classification-Resampling.rds"
  )
)


  #  Save K-means datasets
saveRDS(
  
  list(
    train = cluster_train,
    test = cluster_test,
    train_customer_ids = cluster_train_ids,
    test_customer_ids = cluster_test_ids,
    train_original = cluster_train_customers,
    test_original = cluster_test_customers,
    recipe = cluster_prepared
  ),
  
  file.path(
    model_data_dir,
    "KMeans-Data.rds"
  )
)

write_csv(
  cluster_train,
  file.path(
    model_data_dir,
    "KMeans-Train.csv"
  )
)

write_csv(
  cluster_test,
  file.path(
    model_data_dir,
    "KMeans-Test.csv"
  )
)


  #  Generate preprocessing summary

preprocessing_summary <- tibble(
  
  Model = c(
    "Decision Tree",
    "KNN",
    "K-means"
  ),
  
  Training_Observations = c(
    nrow(tree_train),
    nrow(knn_train),
    nrow(cluster_train)
  ),
  
  Testing_Observations = c(
    nrow(tree_test),
    nrow(knn_test),
    nrow(cluster_test)
  ),
  
  Predictors = c(
    ncol(tree_train) - 1,
    ncol(knn_train) - 1,
    ncol(cluster_train)
  ),
  
  Training_Missing_Values = c(
    sum(is.na(tree_train)),
    sum(is.na(knn_train)),
    sum(is.na(cluster_train))
  ),
  
  Testing_Missing_Values = c(
    sum(is.na(tree_test)),
    sum(is.na(knn_test)),
    sum(is.na(cluster_test))
  ),
  
  Standardized = c(
    "No",
    "Yes",
    "Yes"
  )
)

print(
  preprocessing_summary,
  width = Inf
)

write_csv(
  preprocessing_summary,
  file.path(
    output_dir,
    "Model-Preprocessing-Summary.csv"
  )
)

message("Model preprocessing completed successfully.")
