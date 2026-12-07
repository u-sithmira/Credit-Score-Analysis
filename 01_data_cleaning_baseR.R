library(tidyverse)

dataset <- read_csv(
  "../data/raw/Credit-Score-Analysis.csv",
  show_col_types = FALSE
)

raw_dataset <- dataset

# Initial data inspection
View(dataset)
summary(dataset)
glimpse(dataset)
colnames(dataset)

dim(dataset)
sum(duplicated(dataset))
colSums(is.na(dataset))

# Standardize missing values in character columns
dataset <- dataset %>%
  mutate(
    across(
      where(is.character),
      ~ str_trim(.x)
    )
  ) %>%
  mutate(
    across(
      where(is.character),
      ~ replace(
        .x,
        str_detect(.x, "^_+$") |
          .x %in% c("", "NA", "NULL"),
        NA_character_
      )
    )
  )

# Remove exact duplicate records
dataset <- dataset %>%
  distinct()

# Retain records with valid target labels
dataset <- dataset %>%
  filter(
    Credit_Score %in% c("Poor", "Standard", "Good")
  )

# Check repeated customer-month observations
dataset %>%
  count(Customer_ID, Month) %>%
  filter(n > 1)

# Check remaining missing values
colSums(is.na(dataset))

# Calculate the most frequently observed value
get_mode <- function(x) {
  valid <- x[!is.na(x)]
  
  if (length(valid) == 0) {
    return(x[NA_integer_])
  }
  
  values <- unique(valid)
  
  values[
    which.max(
      tabulate(match(valid, values))
    )
  ]
}

# Calculate median safely
safe_median <- function(x) {
  if (all(is.na(x))) {
    return(NA_real_)
  }
  
  median(x, na.rm = TRUE)
}

# Replace missing values with median
fill_median <- function(x) {
  replace(x, is.na(x), safe_median(x))
}

# Replace missing values with mode
fill_mode <- function(x) {
  replace(x, is.na(x), get_mode(x))
}

# Convert formatted strings into numeric values
clean_numeric <- function(x) {
  parse_number(as.character(x))
}

# Replace values outside acceptable ranges with NA
validate_range <- function(x, minimum = -Inf,
                           maximum = Inf) {
  replace(
    x,
    !is.finite(x) |
      x < minimum |
      x > maximum,
    NA_real_
  )
}

numeric_columns <- c(
  "Age",
  "Annual_Income",
  "Monthly_Inhand_Salary",
  "Num_Bank_Accounts",
  "Num_Credit_Card",
  "Interest_Rate",
  "Num_of_Loan",
  "Delay_from_due_date",
  "Num_of_Delayed_Payment",
  "Changed_Credit_Limit",
  "Num_Credit_Inquiries",
  "Outstanding_Debt",
  "Credit_Utilization_Ratio",
  "Total_EMI_per_month",
  "Amount_invested_monthly",
  "Monthly_Balance"
)

dataset <- dataset %>%
  mutate(
    across(
      all_of(numeric_columns),
      clean_numeric
    )
  )

summary(dataset[numeric_columns])

# Identify implausible ages
dataset %>%
  filter(Age < 18 | Age > 100) %>%
  select(Customer_ID, Month, Age)

# Remove implausible values
dataset <- dataset %>%
  mutate(
    Age = validate_range(Age, 18, 100)
  )

# Fill missing ages using the customer mode, then the overall median
median_age <- round(safe_median(dataset$Age))

dataset <- dataset %>%
  mutate(age_was_missing = is.na(Age)) %>%
  group_by(Customer_ID) %>%
  mutate(customer_age = {
    counts <- table(Age)
    most_frequent <- names(counts)[counts == max(c(0L, counts))]
    
    if (is.na(first(Customer_ID)) || length(most_frequent) != 1L) {
      NA_real_
    } else {
      as.numeric(most_frequent)
    }
  }) %>%
  ungroup() %>%
  mutate(Age = coalesce(Age, customer_age, median_age)) %>%
  select(-customer_age)

# Validate
summary(dataset$Age)
table(dataset$Age, useNA = "always")
sum(is.na(dataset$Age))

dataset <- dataset %>%
  group_by(Customer_ID) %>%
  mutate(
    Occupation = get_mode(Occupation)
  ) %>%
  ungroup()

# Validate
unique(dataset$Occupation)
table(dataset$Occupation, useNA = "always")
sum(is.na(dataset$Occupation))

# Remove invalid income values
dataset <- dataset %>%
  mutate(
    Annual_Income = validate_range(
      Annual_Income,
      minimum = 0
    )
  )

# Preserve valid observed income and salary pairs
observed_income_salary <- dataset %>%
  filter(
    !is.na(Occupation),
    !is.na(Annual_Income),
    !is.na(Monthly_Inhand_Salary),
    Annual_Income > 0,
    Monthly_Inhand_Salary >= 0
  )

# Customer-level median imputation
dataset <- dataset %>%
  group_by(Customer_ID) %>%
  mutate(
    Annual_Income = fill_median(Annual_Income)
  ) %>%
  ungroup()

# Validate
summary(dataset$Annual_Income)
sum(is.na(dataset$Annual_Income))

# Remove invalid salary values
dataset <- dataset %>%
  mutate(
    Monthly_Inhand_Salary = validate_range(
      Monthly_Inhand_Salary,
      minimum = 0
    )
  )

# Customer-level median imputation
dataset <- dataset %>%
  group_by(Customer_ID) %>%
  mutate(
    Monthly_Inhand_Salary =
      fill_median(Monthly_Inhand_Salary)
  ) %>%
  ungroup()

# Validate
summary(dataset$Monthly_Inhand_Salary)
sum(is.na(dataset$Monthly_Inhand_Salary))

# Inspect values
table(dataset$Num_Bank_Accounts)

# Remove negative and non-integer values
dataset <- dataset %>%
  mutate(
    Num_Bank_Accounts = validate_range(
      Num_Bank_Accounts,
      minimum = 0
    ),
    Num_Bank_Accounts = if_else(
      Num_Bank_Accounts %% 1 != 0,
      NA_real_,
      Num_Bank_Accounts
    )
  )

# Customer-level mode imputation
dataset <- dataset %>%
  group_by(Customer_ID) %>%
  mutate(
    Num_Bank_Accounts =
      fill_mode(Num_Bank_Accounts)
  ) %>%
  ungroup()

summary(dataset$Num_Bank_Accounts)

dataset <- dataset %>%
  mutate(
    Num_Credit_Card = validate_range(
      Num_Credit_Card,
      minimum = 0
    ),
    Num_Credit_Card = if_else(
      Num_Credit_Card %% 1 != 0,
      NA_real_,
      Num_Credit_Card
    )
  ) %>%
  group_by(Customer_ID) %>%
  mutate(
    Num_Credit_Card = fill_mode(Num_Credit_Card)
  ) %>%
  ungroup()

summary(dataset$Num_Credit_Card)

dataset <- dataset %>%
  mutate(
    Interest_Rate = validate_range(
      Interest_Rate,
      minimum = 0,
      maximum = 100
    )
  ) %>%
  group_by(Customer_ID) %>%
  mutate(
    Interest_Rate = fill_median(Interest_Rate)
  ) %>%
  ungroup()

summary(dataset$Interest_Rate)

dataset <- dataset %>%
  mutate(
    Num_of_Loan = validate_range(
      Num_of_Loan,
      minimum = 0
    ),
    Num_of_Loan = if_else(
      Num_of_Loan %% 1 != 0,
      NA_real_,
      Num_of_Loan
    )
  ) %>%
  group_by(Customer_ID) %>%
  mutate(
    Num_of_Loan = fill_mode(Num_of_Loan)
  ) %>%
  ungroup()

summary(dataset$Num_of_Loan)

dataset <- dataset %>%
  mutate(
    Type_of_Loan = str_squish(Type_of_Loan),
    
    Type_of_Loan = case_when(
      Num_of_Loan == 0 ~ "No Loan",
      TRUE ~ Type_of_Loan
    )
  )

# Impute using available customer records
dataset <- dataset %>%
  group_by(Customer_ID) %>%
  mutate(
    Type_of_Loan = fill_mode(Type_of_Loan)
  ) %>%
  ungroup() %>%
  mutate(
    Type_of_Loan = case_when(
      Num_of_Loan == 0 ~ "No Loan",
      Num_of_Loan > 0 &
        Type_of_Loan == "No Loan" ~ NA_character_,
      TRUE ~ Type_of_Loan
    )
  )

sum(is.na(dataset$Type_of_Loan))

# Inspect the distribution
summary(dataset$Delay_from_due_date)

# Check unusual observations
dataset %>%
  arrange(desc(abs(Delay_from_due_date))) %>%
  select(Customer_ID, Month, Delay_from_due_date) %>%
  head(20)

# Customer-level median imputation
dataset <- dataset %>%
  group_by(Customer_ID) %>%
  mutate(
    Delay_from_due_date =
      fill_median(Delay_from_due_date)
  ) %>%
  ungroup()

dataset <- dataset %>%
  mutate(
    Num_of_Delayed_Payment = validate_range(
      Num_of_Delayed_Payment,
      minimum = 0
    ),
    Num_of_Delayed_Payment = if_else(
      Num_of_Delayed_Payment %% 1 != 0,
      NA_real_,
      Num_of_Delayed_Payment
    )
  ) %>%
  group_by(Customer_ID) %>%
  mutate(
    Num_of_Delayed_Payment =
      fill_mode(Num_of_Delayed_Payment)
  ) %>%
  ungroup()

summary(dataset$Num_of_Delayed_Payment)

dataset <- dataset %>%
  group_by(Customer_ID) %>%
  mutate(
    Changed_Credit_Limit =
      fill_median(Changed_Credit_Limit)
  ) %>%
  ungroup()

summary(dataset$Changed_Credit_Limit)

dataset <- dataset %>%
  mutate(
    Num_Credit_Inquiries = validate_range(
      Num_Credit_Inquiries,
      minimum = 0
    ),
    Num_Credit_Inquiries = if_else(
      Num_Credit_Inquiries %% 1 != 0,
      NA_real_,
      Num_Credit_Inquiries
    )
  ) %>%
  group_by(Customer_ID) %>%
  mutate(
    Num_Credit_Inquiries =
      fill_mode(Num_Credit_Inquiries)
  ) %>%
  ungroup()

summary(dataset$Num_Credit_Inquiries)

valid_credit_mix <- c(
  "Good",
  "Standard",
  "Bad"
)

dataset <- dataset %>%
  mutate(
    Credit_Mix = if_else(
      Credit_Mix %in% valid_credit_mix,
      Credit_Mix,
      NA_character_
    )
  ) %>%
  group_by(Customer_ID) %>%
  mutate(
    Credit_Mix = fill_mode(Credit_Mix)
  ) %>%
  ungroup()

table(dataset$Credit_Mix, useNA = "always")

dataset <- dataset %>%
  mutate(
    Outstanding_Debt = validate_range(
      Outstanding_Debt,
      minimum = 0
    )
  ) %>%
  group_by(Customer_ID) %>%
  mutate(
    Outstanding_Debt =
      fill_median(Outstanding_Debt)
  ) %>%
  ungroup()

summary(dataset$Outstanding_Debt)

dataset <- dataset %>%
  mutate(
    Credit_Utilization_Ratio = validate_range(
      Credit_Utilization_Ratio,
      minimum = 0,
      maximum = 100
    )
  ) %>%
  group_by(Customer_ID) %>%
  mutate(
    Credit_Utilization_Ratio =
      fill_median(Credit_Utilization_Ratio)
  ) %>%
  ungroup()

summary(dataset$Credit_Utilization_Ratio)

dataset <- dataset %>%
  mutate(
    Credit_History_Years = as.numeric(
      str_match(
        Credit_History_Age,
        "(\\d+)\\s+Years?"
      )[, 2]
    ),
    
    Credit_History_Months = as.numeric(
      str_match(
        Credit_History_Age,
        "(\\d+)\\s+Months?"
      )[, 2]
    ),
    
    Credit_History_Age_Months =
      Credit_History_Years * 12 +
      Credit_History_Months
  ) %>%
  select(
    -Credit_History_Years,
    -Credit_History_Months
  )

dataset <- dataset %>%
  mutate(
    Month_Number = match(
      Month,
      month.name
    )
  ) %>%
  group_by(Customer_ID) %>%
  mutate(
    Credit_History_Baseline = safe_median(
      Credit_History_Age_Months - Month_Number
    ),
    
    Credit_History_Age_Months = if_else(
      is.na(Credit_History_Age_Months),
      Credit_History_Baseline + Month_Number,
      Credit_History_Age_Months
    ),
    
    Credit_History_Age_Months = validate_range(
      round(Credit_History_Age_Months),
      minimum = 0
    )
  ) %>%
  ungroup() %>%
  select(-Credit_History_Baseline)

summary(dataset$Credit_History_Age_Months)

dataset <- dataset %>%
  mutate(
    Payment_of_Min_Amount = case_when(
      Payment_of_Min_Amount == "Yes" ~ "Yes",
      Payment_of_Min_Amount == "No" ~ "No",
      Payment_of_Min_Amount == "NM" ~ "NM",
      TRUE ~ NA_character_
    )
  )

table(
  dataset$Payment_of_Min_Amount,
  useNA = "always"
)

dataset <- dataset %>%
  mutate(
    Total_EMI_per_month = validate_range(
      Total_EMI_per_month,
      minimum = 0
    )
  ) %>%
  group_by(Customer_ID) %>%
  mutate(
    Total_EMI_per_month =
      fill_median(Total_EMI_per_month)
  ) %>%
  ungroup()

summary(dataset$Total_EMI_per_month)

dataset <- dataset %>%
  mutate(
    Amount_invested_monthly = validate_range(
      Amount_invested_monthly,
      minimum = 0
    )
  ) %>%
  group_by(Customer_ID) %>%
  mutate(
    Amount_invested_monthly =
      fill_median(Amount_invested_monthly)
  ) %>%
  ungroup()

summary(dataset$Amount_invested_monthly)

valid_behaviour <- c(
  "High_spent_Large_value_payments",
  "High_spent_Medium_value_payments",
  "High_spent_Small_value_payments",
  "Low_spent_Large_value_payments",
  "Low_spent_Medium_value_payments",
  "Low_spent_Small_value_payments"
)

dataset <- dataset %>%
  mutate(
    Payment_Behaviour = if_else(
      Payment_Behaviour %in% valid_behaviour,
      Payment_Behaviour,
      NA_character_
    )
  )

table(
  dataset$Payment_Behaviour,
  useNA = "always"
)

# Inspect extreme negative values
dataset %>%
  arrange(Monthly_Balance) %>%
  select(Customer_ID, Month, Monthly_Balance) %>%
  head(20)

# Replace known invalid sentinel value if present
dataset <- dataset %>%
  mutate(
    Monthly_Balance = if_else(
      Monthly_Balance == -333333333333333333333333333,
      NA_real_,
      Monthly_Balance
    )
  ) %>%
  group_by(Customer_ID) %>%
  mutate(
    Monthly_Balance =
      fill_median(Monthly_Balance)
  ) %>%
  ungroup()

summary(dataset$Monthly_Balance)

outlier_summary <- dataset %>%
  select(all_of(numeric_columns)) %>%
  pivot_longer(
    cols = everything(),
    names_to = "Variable",
    values_to = "Value"
  ) %>%
  group_by(Variable) %>%
  summarise(
    Minimum = min(Value, na.rm = TRUE),
    Q1 = quantile(Value, 0.25, na.rm = TRUE),
    Median = median(Value, na.rm = TRUE),
    Q3 = quantile(Value, 0.75, na.rm = TRUE),
    Maximum = max(Value, na.rm = TRUE),
    IQR = Q3 - Q1,
    Lower_Bound = Q1 - 1.5 * IQR,
    Upper_Bound = Q3 + 1.5 * IQR,
    Outlier_Count = sum(
      Value < Lower_Bound |
        Value > Upper_Bound,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

View(outlier_summary)

dataset <- dataset %>%
  mutate(
    Month = factor(
      Month,
      levels = month.name,
      ordered = TRUE
    ),
    
    Occupation = factor(Occupation),
    
    Credit_Mix = factor(
      Credit_Mix,
      levels = c("Bad", "Standard", "Good")
    ),
    
    Payment_of_Min_Amount =
      factor(Payment_of_Min_Amount),
    
    Payment_Behaviour =
      factor(Payment_Behaviour),
    
    Credit_Score = factor(
      Credit_Score,
      levels = c("Poor", "Standard", "Good")
    )
  )

dataset <- dataset %>%
  select(
    -any_of(
      c(
        "Name",
        "SSN",
        "Credit_History_Age"
      )
    )
  )

# Final dataset structure
glimpse(dataset)
summary(dataset)

# Dataset dimensions
dim(dataset)

# Exact duplicates
sum(duplicated(dataset))

# Remaining missing values
colSums(is.na(dataset))

# Target distribution
table(dataset$Credit_Score)

prop.table(
  table(dataset$Credit_Score)
) * 100

# Number of unique customers
n_distinct(dataset$Customer_ID)

# Check inconsistent customer ages
dataset %>%
  group_by(Customer_ID) %>%
  summarise(
    Unique_Ages = n_distinct(Age, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(Unique_Ages > 1)

# Check inconsistent occupations
dataset %>%
  group_by(Customer_ID) %>%
  summarise(
    Unique_Occupations = n_distinct(
      Occupation,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  filter(Unique_Occupations > 1)

data_quality_report <- tibble(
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

View(data_quality_report)

# Overall cleaning summary
cleaning_summary <- tibble(
  Metric = c(
    "Original Rows",
    "Cleaned Rows",
    "Removed Rows",
    "Original Columns",
    "Cleaned Columns",
    "Remaining Missing Values",
    "Remaining Duplicate Rows"
  ),
  
  Value = c(
    nrow(raw_dataset),
    nrow(dataset),
    nrow(raw_dataset) - nrow(dataset),
    ncol(raw_dataset),
    ncol(dataset),
    sum(is.na(dataset)),
    sum(duplicated(dataset))
  )
)

print(cleaning_summary)

dir.create(
  "../data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "../outputs",
  recursive = TRUE,
  showWarnings = FALSE
)

write_csv(
  dataset,
  "../data/processed/Credit-Score-Cleaned.csv"
)

write_csv(
  data_quality_report,
  "../outputs/Data-Quality-Report.csv"
)

write_csv(
  cleaning_summary,
  "../outputs/Cleaning-Summary.csv"
)

write_csv(
  outlier_summary,
  "../outputs/Outlier-Summary.csv"
)

saveRDS(
  dataset,
  "../data/processed/Credit-Score-Cleaned.rds"
)

