library(tidyverse)

# Load transformed dataset
dataset <- readRDS(
  "../data/processed/Credit-Score-Transformed.rds"
)

original_dataset <- dataset

glimpse(dataset)
summary(dataset)

# Define a safe division function
# Prevent division by zero and invalid income values

safe_divide <- function(numerator, denominator) {
  
  valid <- is.finite(numerator) &
    is.finite(denominator) &
    denominator > 0
  
  result <- rep(NA_real_, length(numerator))
  
  result[valid] <-
    numerator[valid] / denominator[valid]
  
  result[!is.finite(result)] <- NA_real_
  
  return(result)
}

# Income-related features
dataset <- dataset %>%
  mutate(
    
    # Estimated monthly gross income
    Monthly_Gross_Income = Annual_Income / 12,
    
    # Proportion of gross income received as in-hand salary
    Inhand_Income_Ratio = safe_divide(
      Monthly_Inhand_Salary,
      Monthly_Gross_Income
    )
  )

summary(dataset$Monthly_Gross_Income)
summary(dataset$Inhand_Income_Ratio)

# Debt and repayment-related features
dataset <- dataset %>%
  mutate(
    
    # Outstanding debt relative to annual income
    Debt_to_Annual_Income = safe_divide(
      Outstanding_Debt,
      Annual_Income
    ),
    
    # Monthly loan repayment burden
    EMI_to_Income_Ratio = safe_divide(
      Total_EMI_per_month,
      Monthly_Inhand_Salary
    )
  )

summary(dataset$Debt_to_Annual_Income)
summary(dataset$EMI_to_Income_Ratio)

# Investment and financial balance features
dataset <- dataset %>%
  mutate(
    
    # Proportion of monthly salary invested
    Investment_Ratio = safe_divide(
      Amount_invested_monthly,
      Monthly_Inhand_Salary
    ),
    
    # Monthly balance relative to monthly salary
    Balance_to_Income_Ratio = safe_divide(
      Monthly_Balance,
      Monthly_Inhand_Salary
    )
  )

summary(dataset$Investment_Ratio)
summary(dataset$Balance_to_Income_Ratio)

# Financial account and credit history features
dataset <- dataset %>%
  mutate(
    
    # Combined number of financial accounts and cards
    Total_Financial_Accounts =
      Num_Bank_Accounts + Num_Credit_Card,
    
    # Credit history expressed in years
    Credit_History_Years =
      Credit_History_Age_Months / 12
  )

summary(dataset$Total_Financial_Accounts)
summary(dataset$Credit_History_Years)

# Loan type feature engineering
# Inspect existing loan descriptions
unique(dataset$Type_of_Loan)

# Define expected loan categories
loan_types <- c(
  Loan_Auto = "auto loan",
  Loan_Credit_Builder = "credit-builder loan",
  Loan_Debt_Consolidation = "debt consolidation loan",
  Loan_Home_Equity = "home equity loan",
  Loan_Mortgage = "mortgage loan",
  Loan_Payday = "payday loan",
  Loan_Personal = "personal loan",
  Loan_Student = "student loan",
  Loan_Not_Specified = "not specified"
)

# Separate individual loan types
loan_tokens <- dataset$Type_of_Loan %>%
  as.character() %>%
  str_to_lower() %>%
  str_replace_all("\\band\\b", ",") %>%
  str_split(",") %>%
  map(function(x) {
    x <- str_squish(x)
    unique(x[!is.na(x) & x != ""])
  })

# Check for unexpected loan categories
unexpected_loan_types <- setdiff(
  unique(unlist(loan_tokens)),
  c(unname(loan_types), "no loan")
)

print(unexpected_loan_types)

# Validate loan descriptions against loan counts
loan_tokens <- map2(
  loan_tokens,
  dataset$Num_of_Loan,
  
  function(tokens, loan_count) {
    
    # Confirmed absence of loans
    if (!is.na(loan_count) && loan_count == 0) {
      
      if (length(tokens) == 0 ||
          all(tokens == "no loan")) {
        return(character(0))
      }
      
      # Conflicting loan information
      return(NA_character_)
    }
    
    # Missing or contradictory loan description
    if (length(tokens) == 0 ||
        "no loan" %in% tokens) {
      return(NA_character_)
    }
    
    # Unrecognized loan types require investigation
    if (any(!tokens %in% unname(loan_types))) {
      return(NA_character_)
    }
    
    return(tokens)
  }
)

# Multi-hot encoding of loan types
# Create one binary column for each loan type

for (column_name in names(loan_types)) {
  
  current_loan <- loan_types[[column_name]]
  
  dataset[[column_name]] <- map_int(
    
    loan_tokens,
    
    function(tokens) {
      
      if (anyNA(tokens)) {
        return(NA_integer_)
      }
      
      as.integer(current_loan %in% tokens)
    }
  )
}

# Inspect generated loan indicators
dataset %>%
  select(
    Type_of_Loan,
    Num_of_Loan,
    all_of(names(loan_types))
  ) %>%
  head(20) %>%
  print(width = Inf)

# Calculate distinct loan type count
dataset <- dataset %>%
  mutate(
    
    Distinct_Loan_Types = map_int(
      
      loan_tokens,
      
      function(tokens) {
        
        if (anyNA(tokens)) {
          return(NA_integer_)
        }
        
        length(setdiff(tokens, "not specified"))
      }
    )
  )

summary(dataset$Distinct_Loan_Types)

# Identify newly engineered features
engineered_features <- setdiff(
  names(dataset),
  names(original_dataset)
)

print(engineered_features)

length(engineered_features)

summary(dataset[engineered_features])

# Validate engineered features
# Check missing values
feature_missing_values <- colSums(
  is.na(dataset[engineered_features])
)

print(feature_missing_values)

# Check infinite values
feature_infinite_values <- sapply(
  dataset[engineered_features],
  function(x) sum(is.infinite(x))
)

print(feature_infinite_values)

# Ensure that feature engineering did not change row count
stopifnot(
  nrow(dataset) == nrow(original_dataset)
)

# Ensure that target labels remain unchanged
stopifnot(
  identical(
    dataset$Credit_Score,
    original_dataset$Credit_Score
  )
)

# Ensure no infinite engineered values remain
stopifnot(
  all(feature_infinite_values == 0)
)

# Investigate engineered feature distributions
ratio_variables <- c(
  "Debt_to_Annual_Income",
  "EMI_to_Income_Ratio",
  "Investment_Ratio",
  "Balance_to_Income_Ratio",
  "Inhand_Income_Ratio"
)

feature_distributions <- dataset %>%
  select(all_of(ratio_variables)) %>%
  pivot_longer(
    cols = everything(),
    names_to = "Feature",
    values_to = "Value"
  ) %>%
  ggplot(aes(x = Value)) +
  geom_histogram(
    bins = 40,
    fill = "steelblue",
    colour = "white",
    na.rm = TRUE
  ) +
  facet_wrap(
    ~ Feature,
    scales = "free"
  ) +
  labs(
    title = "Distribution of Engineered Financial Features",
    x = "Feature Value",
    y = "Frequency"
  ) +
  theme_minimal()

print(feature_distributions)

# Investigate relationships with Credit Score
feature_credit_score <- dataset %>%
  select(
    Credit_Score,
    all_of(ratio_variables)
  ) %>%
  pivot_longer(
    cols = -Credit_Score,
    names_to = "Feature",
    values_to = "Value"
  ) %>%
  ggplot(
    aes(
      x = Credit_Score,
      y = Value,
      fill = Credit_Score
    )
  ) +
  geom_boxplot(na.rm = TRUE) +
  facet_wrap(
    ~ Feature,
    scales = "free_y"
  ) +
  labs(
    title = "Engineered Financial Features by Credit Score",
    x = "Credit Score",
    y = "Feature Value"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(feature_credit_score)

# Generate feature engineering summary
feature_summary <- tibble(
  
  Feature = engineered_features,
  
  Data_Type = sapply(
    dataset[engineered_features],
    function(x) class(x)[1]
  ),
  
  Missing_Values = colSums(
    is.na(dataset[engineered_features])
  ),
  
  Missing_Percentage = round(
    colMeans(
      is.na(dataset[engineered_features])
    ) * 100,
    2
  ),
  
  Infinite_Values = feature_infinite_values,
  
  Unique_Values = sapply(
    dataset[engineered_features],
    n_distinct
  )
)

print(feature_summary)

View(feature_summary)

# Export feature-engineered dataset
dir.create(
  "../data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "../outputs/feature_engineering",
  recursive = TRUE,
  showWarnings = FALSE
)

# Save CSV dataset
write_csv(
  dataset,
  "../data/processed/Credit-Score-Engineered.csv"
)

# Save RDS dataset
saveRDS(
  dataset,
  "../data/processed/Credit-Score-Engineered.rds"
)

# Save feature summary
write_csv(
  feature_summary,
  "../outputs/feature_engineering/Feature-Summary.csv"
)

# Save feature distributions
ggsave(
  "../outputs/feature_engineering/Feature-Distributions.png",
  plot = feature_distributions,
  width = 12,
  height = 8,
  dpi = 300
)

# Save credit score comparison plots
ggsave(
  "../outputs/feature_engineering/Features-by-Credit-Score.png",
  plot = feature_credit_score,
  width = 12,
  height = 8,
  dpi = 300
)

# Final summary
cat("Original columns:", ncol(original_dataset), "\n")
cat("Engineered columns:", ncol(dataset), "\n")
cat("New features:", length(engineered_features), "\n")
cat("Total observations:", nrow(dataset), "\n")

message("Feature engineering completed.")
