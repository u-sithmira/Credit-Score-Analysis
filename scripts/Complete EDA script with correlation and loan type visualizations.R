# 16. Correlation analysis
# ============================================================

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


# ============================================================
# 17. Monthly credit score trends
# ============================================================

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


# ============================================================
# 18. Loan type analysis
# ============================================================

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


# ============================================================
# 19. Business-oriented credit score summary
# ============================================================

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


# ============================================================
# 20. Final execution summary
# ============================================================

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
