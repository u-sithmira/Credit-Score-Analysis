

# CREDIT SCORE ANALYSIS
# 04 - EXPLORATORY DATA ANALYSIS AND VISUALIZATION



# 1. Load packages and dataset


library(tidyverse)

dataset <- readRDS(
  "../data/processed/Credit-Score-Engineered.rds"
)

glimpse(dataset)
summary(dataset)
dim(dataset)
colSums(is.na(dataset))



# 2. Configure output directory and visualization theme

output_dir <- "../outputs/eda"

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

credit_colors <- c(
  "Poor" = "#C0392B",
  "Standard" = "#D4A017",
  "Good" = "#27866E"
)

theme_set(
  theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold"),
      plot.title.position = "plot",
      panel.grid.minor = element_blank(),
      legend.position = "bottom"
    )
)

# Reusable function to display and save visualizations

save_plot <- function(plot, filename,
                      width = 10, height = 6) {
  
  print(plot)
  
  ggsave(
    filename = file.path(output_dir, filename),
    plot = plot,
    width = width,
    height = height,
    dpi = 300,
    bg = "white"
  )
}



# 3. Reserve classification holdout customers


# Prevent the final holdout data from influencing
# exploratory modelling decisions.

stopifnot(!anyNA(dataset$Customer_ID))

set.seed(42)

customer_ids <- unique(dataset$Customer_ID)

training_ids <- sample(
  customer_ids,
  size = floor(0.8 * length(customer_ids))
)

testing_ids <- setdiff(
  customer_ids,
  training_ids
)

customer_split <- tibble(
  Customer_ID = customer_ids,
  Partition = if_else(
    customer_ids %in% training_ids,
    "Training",
    "Testing"
  )
)

write_csv(
  customer_split,
  file.path(output_dir, "Customer-Split.csv")
)

# Use training customers for exploratory analysis

dataset <- dataset %>%
  filter(Customer_ID %in% training_ids)

cat("EDA observations:", nrow(dataset), "\n")
cat("EDA customers:", n_distinct(dataset$Customer_ID), "\n")


# 4. Descriptive statistics

safe_stat <- function(x, fun) {
  
  x <- x[is.finite(x)]
  
  if (length(x) == 0) {
    return(NA_real_)
  }
  
  fun(x)
}

descriptive_statistics <- dataset %>%
  select(where(is.numeric)) %>%
  pivot_longer(
    cols = everything(),
    names_to = "Variable",
    values_to = "Value"
  ) %>%
  group_by(Variable) %>%
  summarise(
    Observations = sum(is.finite(Value)),
    Missing = sum(is.na(Value)),
    Mean = safe_stat(Value, mean),
    Median = safe_stat(Value, median),
    SD = safe_stat(Value, sd),
    Minimum = safe_stat(Value, min),
    Maximum = safe_stat(Value, max),
    .groups = "drop"
  )

print(descriptive_statistics)

write_csv(
  descriptive_statistics,
  file.path(output_dir, "Descriptive-Statistics.csv")
)


# 5. Credit score distribution

credit_distribution <- dataset %>%
  filter(!is.na(Credit_Score)) %>%
  count(Credit_Score) %>%
  mutate(
    Percentage = n / sum(n) * 100
  )

print(credit_distribution)

p1 <- ggplot(
  credit_distribution,
  aes(
    x = Credit_Score,
    y = n,
    fill = Credit_Score
  )
) +
  geom_col(width = 0.65) +
  geom_text(
    aes(
      label = paste0(
        round(Percentage, 1), "%"
      )
    ),
    vjust = -0.5
  ) +
  scale_fill_manual(values = credit_colors) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Distribution of Credit Score Categories",
    subtitle = "Distribution across monthly customer records",
    x = "Credit Score",
    y = "Number of Observations"
  ) +
  theme(legend.position = "none")

save_plot(
  p1,
  "01-Credit-Score-Distribution.png"
)

write_csv(
  credit_distribution,
  file.path(output_dir, "Credit-Score-Distribution.csv")
)


# 6. Customer age distribution

# Use one representative age per customer.

customer_age <- dataset %>%
  select(Customer_ID, Age) %>%
  filter(!is.na(Age)) %>%
  distinct(Customer_ID, .keep_all = TRUE)

p2 <- ggplot(
  customer_age,
  aes(x = Age)
) +
  geom_histogram(
    binwidth = 5,
    fill = "steelblue",
    colour = "white",
    na.rm = TRUE
  ) +
  labs(
    title = "Customer Age Distribution",
    x = "Age in Years",
    y = "Number of Customers"
  )

save_plot(
  p2,
  "02-Age-Distribution.png"
)



# 7. Annual income distribution

income_data <- dplyr::filter(
  dataset,
  is.finite(Annual_Income),
  Annual_Income > 0
)

excluded_income_rows <- nrow(dataset) - nrow(income_data)

p3 <- ggplot(income_data, aes(x = Annual_Income)) +
  geom_histogram(
    bins = 50,
    fill = "steelblue",
    colour = "white"
  ) +
  scale_x_log10(labels = scales::label_comma()) +
  labs(
    title = "Annual Income Distribution",
    x = "Annual Income (log scale)",
    y = "Number of Records",
    caption = paste(
      "Excluded rows with missing, non-finite, or non-positive income:",
      excluded_income_rows
    )
  )

print(p3)
save_plot(p3, "03-Annual-Income-Distribution.png")

# 8. Reusable credit score boxplot function


credit_boxplot <- function(variable,
                           title,
                           y_label) {
  
  ggplot(
    dataset,
    aes(
      x = Credit_Score,
      y = .data[[variable]],
      fill = Credit_Score
    )
  ) +
    geom_boxplot(
      alpha = 0.8,
      outlier.alpha = 0.15,
      na.rm = TRUE
    ) +
    scale_fill_manual(values = credit_colors) +
    scale_y_continuous(
      labels = scales::label_comma()
    ) +
    labs(
      title = title,
      x = "Credit Score",
      y = y_label
    ) +
    theme(legend.position = "none")
}



# 9. Annual income vs credit score

p4 <- credit_boxplot(
  "Annual_Income",
  "Annual Income by Credit Score",
  "Annual Income"
)

save_plot(
  p4,
  "04-Income-vs-Credit-Score.png"
)



# 10. Outstanding debt vs credit score


p5 <- credit_boxplot(
  "Outstanding_Debt",
  "Outstanding Debt by Credit Score",
  "Outstanding Debt"
)

save_plot(
  p5,
  "05-Debt-vs-Credit-Score.png"
)


# 11. Payment delay vs credit score


p6 <- credit_boxplot(
  "Delay_from_due_date",
  "Payment Delays by Credit Score",
  "Delay from Due Date (Days)"
)

save_plot(
  p6,
  "06-Payment-Delay-vs-Credit-Score.png"
)


# 12. Credit mix vs credit score

p7 <- dataset %>%
  filter(
    !is.na(Credit_Mix),
    !is.na(Credit_Score)
  ) %>%
  ggplot(
    aes(
      x = Credit_Mix,
      fill = Credit_Score
    )
  ) +
  geom_bar(position = "fill") +
  scale_fill_manual(values = credit_colors) +
  scale_y_continuous(
    labels = scales::label_percent()
  ) +
  labs(
    title = "Credit Score Composition by Credit Mix",
    x = "Credit Mix",
    y = "Proportion",
    fill = "Credit Score"
  )

save_plot(
  p7,
  "07-Credit-Mix-vs-Credit-Score.png"
)



# 13. Occupation vs credit score


p8 <- dataset %>%
  filter(
    !is.na(Occupation),
    !is.na(Credit_Score)
  ) %>%
  ggplot(
    aes(
      x = Occupation,
      fill = Credit_Score
    )
  ) +
  geom_bar(position = "fill") +
  coord_flip() +
  scale_fill_manual(values = credit_colors) +
  scale_y_continuous(
    labels = scales::label_percent()
  ) +
  labs(
    title = "Credit Score Composition by Occupation",
    x = "Occupation",
    y = "Proportion",
    fill = "Credit Score"
  )

save_plot(
  p8,
  "08-Occupation-vs-Credit-Score.png",
  width = 11,
  height = 8
)



# 14. Annual income vs outstanding debt


# Sample observations to reduce overplotting.

set.seed(42)

scatter_data <- dataset %>%
  filter(
    is.finite(Annual_Income),
    is.finite(Outstanding_Debt),
    !is.na(Credit_Score)
  )

scatter_data <- scatter_data %>%
  slice_sample(
    n = min(5000, nrow(scatter_data))
  )

p9 <- ggplot(
  scatter_data,
  aes(
    x = Annual_Income,
    y = Outstanding_Debt,
    colour = Credit_Score
  )
) +
  geom_point(
    alpha = 0.35,
    size = 1.2
  ) +
  scale_colour_manual(values = credit_colors) +
  scale_x_continuous(
    labels = scales::label_comma()
  ) +
  scale_y_continuous(
    labels = scales::label_comma()
  ) +
  labs(
    title = "Relationship Between Income and Outstanding Debt",
    subtitle = "Random sample of up to 5,000 observations",
    x = "Annual Income",
    y = "Outstanding Debt",
    colour = "Credit Score"
  )

save_plot(
  p9,
  "09-Income-vs-Outstanding-Debt.png"
)


# 15. Engineered financial ratios


ratio_variables <- c(
  "Debt_to_Annual_Income",
  "EMI_to_Income_Ratio",
  "Investment_Ratio",
  "Balance_to_Income_Ratio",
  "Inhand_Income_Ratio"
)

p10 <- dataset %>%
  select(
    Credit_Score,
    all_of(ratio_variables)
  ) %>%
  pivot_longer(
    cols = -Credit_Score,
    names_to = "Financial_Ratio",
    values_to = "Value"
  ) %>%
  ggplot(
    aes(
      x = Credit_Score,
      y = Value,
      fill = Credit_Score
    )
  ) +
  geom_boxplot(
    alpha = 0.8,
    outlier.alpha = 0.1,
    na.rm = TRUE
  ) +
  facet_wrap(
    ~ Financial_Ratio,
    scales = "free_y",
    ncol = 2
  ) +
  scale_fill_manual(values = credit_colors) +
  scale_y_continuous(
    labels = scales::label_percent()
  ) +
  labs(
    title = "Engineered Financial Ratios by Credit Score",
    x = "Credit Score",
    y = "Financial Ratio"
  ) +
  theme(legend.position = "none")

save_plot(
  p10,
  "10-Financial-Ratios-vs-Credit-Score.png",
  width = 12,
  height = 10
)



# 16. Correlation analysis


correlation_variables <- c(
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
  "Credit_History_Age_Months",
  "Total_EMI_per_month",
  "Amount_invested_monthly",
  "Monthly_Balance",
  "Debt_to_Annual_Income",
  "EMI_to_Income_Ratio",
  "Investment_Ratio",
  "Balance_to_Income_Ratio"
)

correlation_data <- dataset %>%
  select(all_of(correlation_variables)) %>%
  mutate(
    across(
      everything(),
      ~ replace(.x, !is.finite(.x), NA_real_)
    )
  ) %>%
  select(
    where(
      ~ n_distinct(.x, na.rm = TRUE) > 1
    )
  )

# Spearman correlation is appropriate for investigating
# monotonic relationships in potentially skewed data.

correlation_matrix <- cor(
  correlation_data,
  use = "pairwise.complete.obs",
  method = "spearman"
)

correlation_long <- as.data.frame(
  as.table(correlation_matrix)
)

names(correlation_long) <- c(
  "Variable_1",
  "Variable_2",
  "Correlation"
)

p11 <- ggplot(
  correlation_long,
  aes(
    x = Variable_1,
    y = Variable_2,
    fill = Correlation
  )
) +
  geom_tile(colour = "white") +
  scale_fill_gradient2(
    low = "#C0392B",
    mid = "white",
    high = "#2874A6",
    midpoint = 0,
    limits = c(-1, 1),
    na.value = "grey85"
  ) +
  coord_fixed() +
  labs(
    title = "Correlation Between Financial Variables",
    subtitle = "Spearman correlation",
    x = NULL,
    y = NULL,
    fill = "Correlation"
  ) +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      size = 8
    ),
    axis.text.y = element_text(size = 8),
    panel.grid = element_blank(),
    legend.position = "right"
  )

save_plot(
  p11,
  "11-Correlation-Heatmap.png",
  width = 15,
  height = 13
)

write.csv(
  correlation_matrix,
  file.path(output_dir, "Correlation-Matrix.csv"),
  row.names = TRUE
)


# 17. Monthly credit score trends


monthly_trends <- dataset %>%
  filter(
    !is.na(Month),
    !is.na(Credit_Score)
  ) %>%
  count(Month, Credit_Score) %>%
  group_by(Month) %>%
  mutate(
    Proportion = n / sum(n)
  ) %>%
  ungroup()

p12 <- ggplot(
  monthly_trends,
  aes(
    x = Month,
    y = Proportion,
    colour = Credit_Score,
    group = Credit_Score
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.5) +
  scale_colour_manual(values = credit_colors) +
  scale_y_continuous(
    labels = scales::label_percent()
  ) +
  labs(
    title = "Monthly Credit Score Trends",
    subtitle = "Relative frequency of credit score categories",
    x = "Month",
    y = "Proportion of Observations",
    colour = "Credit Score"
  )

save_plot(
  p12,
  "12-Monthly-Credit-Score-Trends.png",
  width = 12,
  height = 6
)

write_csv(
  monthly_trends,
  file.path(output_dir, "Monthly-Credit-Score-Trends.csv")
)



# 18. Loan type analysis


loan_columns <- c(
  "Loan_Auto",
  "Loan_Credit_Builder",
  "Loan_Debt_Consolidation",
  "Loan_Home_Equity",
  "Loan_Mortgage",
  "Loan_Payday",
  "Loan_Personal",
  "Loan_Student"
)

loan_summary <- dataset %>%
  select(
    Credit_Score,
    all_of(loan_columns)
  ) %>%
  pivot_longer(
    cols = -Credit_Score,
    names_to = "Loan_Type",
    values_to = "Has_Loan"
  ) %>%
  group_by(Loan_Type, Credit_Score) %>%
  summarise(
    Known_Observations = sum(!is.na(Has_Loan)),
    Loan_Proportion = if (
      Known_Observations > 0
    ) {
      mean(Has_Loan, na.rm = TRUE)
    } else {
      NA_real_
    },
    .groups = "drop"
  ) %>%
  mutate(
    Loan_Type = str_remove(
      Loan_Type,
      "^Loan_"
    ),
    Loan_Type = str_replace_all(
      Loan_Type,
      "_",
      " "
    )
  )

p13 <- ggplot(
  loan_summary,
  aes(
    x = Loan_Type,
    y = Loan_Proportion,
    fill = Credit_Score
  )
) +
  geom_col(
    position = "dodge",
    na.rm = TRUE
  ) +
  coord_flip() +
  scale_fill_manual(values = credit_colors) +
  scale_y_continuous(
    labels = scales::label_percent()
  ) +
  labs(
    title = "Loan Type Prevalence by Credit Score",
    x = "Loan Type",
    y = "Proportion with Loan Type",
    fill = "Credit Score"
  )

save_plot(
  p13,
  "13-Loan-Types-vs-Credit-Score.png",
  width = 12,
  height = 8
)

write_csv(
  loan_summary,
  file.path(output_dir, "Loan-Type-Summary.csv")
)



# 19. Business-oriented credit score summary


business_summary <- dataset %>%
  group_by(Credit_Score) %>%
  summarise(
    Observations = n(),
    
    Unique_Customers = n_distinct(Customer_ID),
    
    Median_Annual_Income = safe_stat(
      Annual_Income, median
    ),
    
    Median_Monthly_Salary = safe_stat(
      Monthly_Inhand_Salary, median
    ),
    
    Median_Outstanding_Debt = safe_stat(
      Outstanding_Debt, median
    ),
    
    Median_Interest_Rate = safe_stat(
      Interest_Rate, median
    ),
    
    Median_Payment_Delay = safe_stat(
      Delay_from_due_date, median
    ),
    
    Median_Delayed_Payments = safe_stat(
      Num_of_Delayed_Payment, median
    ),
    
    Median_Credit_History_Years = safe_stat(
      Credit_History_Years, median
    ),
    
    Median_Debt_Income_Ratio = safe_stat(
      Debt_to_Annual_Income, median
    ),
    
    Median_EMI_Income_Ratio = safe_stat(
      EMI_to_Income_Ratio, median
    ),
    
    Median_Investment_Ratio = safe_stat(
      Investment_Ratio, median
    ),
    
    Median_Monthly_Balance = safe_stat(
      Monthly_Balance, median
    ),
    
    .groups = "drop"
  )

print(business_summary, width = Inf)

write_csv(
  business_summary,
  file.path(output_dir, "Business-Insights-Summary.csv")
)



# 20. Final execution summary

cat("\nEDA Completed Successfully\n")

cat(
  "Observations analysed:",
  nrow(dataset),
  "\n"
)

cat(
  "Unique customers:",
  n_distinct(dataset$Customer_ID),
  "\n"
)

cat(
  "Variables:",
  ncol(dataset),
  "\n"
)

cat(
  "Output directory:",
  output_dir,
  "\n"
)

message("Exploratory data analysis completed.")