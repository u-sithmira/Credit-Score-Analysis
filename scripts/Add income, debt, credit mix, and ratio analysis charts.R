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