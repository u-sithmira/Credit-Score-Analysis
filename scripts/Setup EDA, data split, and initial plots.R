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


