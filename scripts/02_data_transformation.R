library(tidyverse)

# Load cleaned dataset
dataset <- readRDS(
  "../data/processed/Credit-Score-Cleaned.rds"
)

glimpse(dataset)
summary(dataset)
colSums(is.na(dataset))

# Inspect numerical distributions
financial_variables <- c(
  "Annual_Income",
  "Monthly_Inhand_Salary",
  "Outstanding_Debt",
  "Total_EMI_per_month",
  "Amount_invested_monthly"
)

# Summary statistics
summary(dataset[financial_variables])

# Histograms of original financial variables
original_distribution <- dataset %>%
  select(all_of(financial_variables)) %>%
  pivot_longer(
    cols = everything(),
    names_to = "Variable",
    values_to = "Value"
  ) %>%
  ggplot(aes(x = Value)) +
  geom_histogram(
    bins = 40,
    fill = "steelblue",
    colour = "white",
    na.rm = TRUE
  ) +
  facet_wrap(~ Variable, scales = "free") +
  labs(
    title = "Distribution of Financial Variables",
    x = "Original Value",
    y = "Frequency"
  ) +
  theme_minimal()

print(original_distribution)

# Log transformation
# Identify variables
log_variables <- c(
  "Annual_Income",
  "Monthly_Inhand_Salary",
  "Outstanding_Debt",
  "Total_EMI_per_month",
  "Amount_invested_monthly"
)

# Verify that selected variables are non-negative and finite
invalid_log_values <- sapply(
  dataset[log_variables],
  function(x) {
    sum(!is.na(x) & (!is.finite(x) | x < 0))
  }
)

print(invalid_log_values)

# Stop if invalid values remain
stopifnot(all(invalid_log_values == 0))

# Create log-transformed variables
dataset <- dataset %>%
  mutate(
    across(
      all_of(log_variables),
      log1p,
      .names = "Log_{.col}"
    )
  )

# Compare original and transformed distributions
transformation_comparison <- dataset %>%
  select(
    all_of(log_variables),
    all_of(paste0("Log_", log_variables))
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "Variable",
    values_to = "Value"
  ) %>%
  mutate(
    Transformation = if_else(
      str_starts(Variable, "Log_"),
      "Log Transformed",
      "Original"
    ),
    Variable = str_remove(Variable, "^Log_")
  ) %>%
  ggplot(aes(x = Value, fill = Transformation)) +
  geom_histogram(
    bins = 40,
    colour = "white",
    na.rm = TRUE
  ) +
  facet_wrap(
    vars(Variable, Transformation),
    scales = "free",
    ncol = 2
  ) +
  scale_fill_manual(
    values = c(
      "Original" = "steelblue",
      "Log Transformed" = "seagreen"
    )
  ) +
  labs(
    title = "Original vs Log-Transformed Distributions",
    x = "Value",
    y = "Frequency"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

print(transformation_comparison)

# Categorical data transformation
dataset <- dataset %>%
  mutate(
    
    # Chronological ordering
    Month = factor(
      Month,
      levels = month.name,
      ordered = TRUE
    ),
    
    # Nominal categorical variables
    Occupation = factor(Occupation),
    
    Payment_of_Min_Amount = factor(
      Payment_of_Min_Amount
    ),
    
    Payment_Behaviour = factor(
      Payment_Behaviour
    ),
    
    # Ordinal categorical variable
    Credit_Mix = factor(
      Credit_Mix,
      levels = c("Bad", "Standard", "Good"),
      ordered = TRUE
    ),
    
    # Classification target
    Credit_Score = factor(
      Credit_Score,
      levels = c("Poor", "Standard", "Good")
    )
  )

# Ordinal label encoding
# Create an alternative numerical representation of Credit_Mix
dataset <- dataset %>%
  mutate(
    Credit_Mix_Encoded = case_when(
      Credit_Mix == "Bad" ~ 0,
      Credit_Mix == "Standard" ~ 1,
      Credit_Mix == "Good" ~ 2,
      TRUE ~ NA_real_
    )
  )

# Verify encoding
table(
  dataset$Credit_Mix,
  dataset$Credit_Mix_Encoded,
  useNA = "ifany"
)

# Prepare categorical variables for future encoding
# Identify categorical levels

levels(dataset$Occupation)

levels(dataset$Payment_of_Min_Amount)

levels(dataset$Payment_Behaviour)

levels(dataset$Credit_Mix)

levels(dataset$Credit_Score)

# Validate transformed dataset
glimpse(dataset)
summary(dataset)

# Check missing values
colSums(is.na(dataset))

# Check infinite numerical values
numeric_dataset <- dataset %>%
  select(where(is.numeric))

infinite_values <- sapply(
  numeric_dataset,
  function(x) sum(is.infinite(x))
)

print(infinite_values)

# Check dataset dimensions
dim(dataset)

# Check target distribution
table(dataset$Credit_Score)

# Generate transformation summary
transformation_summary <- tibble(
  Variable = names(dataset),
  
  Data_Type = sapply(
    dataset,
    function(x) class(x)[1]
  ),
  
  Missing_Values = colSums(is.na(dataset)),
  
  Missing_Percentage = round(
    colMeans(is.na(dataset)) * 100,
    2
  ),
  
  Unique_Values = sapply(
    dataset,
    n_distinct
  )
)

View(transformation_summary)

# Export transformed data and analytical outputs
dir.create(
  "../data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "../outputs/transformations",
  recursive = TRUE,
  showWarnings = FALSE
)

# Save transformed dataset
write_csv(
  dataset,
  "../data/processed/Credit-Score-Transformed.csv"
)

saveRDS(
  dataset,
  "../data/processed/Credit-Score-Transformed.rds"
)

# Save transformation summary
write_csv(
  transformation_summary,
  "../outputs/transformations/Transformation-Summary.csv"
)

# Save distribution visualizations
ggsave(
  "../outputs/transformations/Original-Distributions.png",
  plot = original_distribution,
  width = 12,
  height = 8,
  dpi = 300
)

ggsave(
  "../outputs/transformations/Log-Transformation-Comparison.png",
  plot = transformation_comparison,
  width = 12,
  height = 15,
  dpi = 300
)

message("Data transformation completed.")

