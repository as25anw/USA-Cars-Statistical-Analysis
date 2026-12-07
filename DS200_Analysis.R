

# 1. INSTALL AND LOAD PACKAGES


if (!requireNamespace("tidyverse", quietly = TRUE)) {
  install.packages("tidyverse", dependencies = TRUE)
}

library(tidyverse)



# 2. SET WORKING DIRECTORY AND IMPORT DATASET


setwd("C:/Users/Public/DS200_Project")

dataset_path <- "C:/Users/Public/DS200_Project/USA_cars_datasets.csv"

if (!file.exists(dataset_path)) {
  stop("Dataset not found. Check the dataset file path.")
}

car_data <- read_csv(dataset_path, show_col_types = FALSE)

cat("\nDATASET IMPORTED SUCCESSFULLY\n")

print(dim(car_data))
print(names(car_data))
print(str(car_data))



# 3. DATA CLEANING AND PREPARATION


car_data <- car_data %>%
  select(-any_of("Unnamed: 0")) %>%
  mutate(
    price = as.numeric(price),
    mileage = as.numeric(mileage),
    year = as.numeric(year),
    title_status = str_to_lower(str_trim(title_status)),
    title_status = factor(
      title_status,
      levels = c("clean vehicle", "salvage insurance")
    )
  )

required_columns <- c("price", "title_status")

if (!all(required_columns %in% names(car_data))) {
  stop("Required columns are missing from the dataset.")
}

analysis_data <- car_data %>%
  filter(
    !is.na(price),
    !is.na(title_status),
    price >= 0
  )

if (n_distinct(analysis_data$title_status) != 2) {
  stop("Both title status groups must be present for the analysis.")
}

cat("\nCLEANED DATASET\n")

print(dim(analysis_data))
print(str(analysis_data))



# 4. DATA QUALITY CHECKS


missing_values <- colSums(is.na(analysis_data))

print(missing_values)

total_missing <- sum(missing_values)

duplicate_records <- sum(duplicated(analysis_data))

cat("\nTOTAL MISSING VALUES:", total_missing, "\n")
cat("DUPLICATE RECORDS:", duplicate_records, "\n")

zero_price_records <- analysis_data %>%
  filter(price == 0)

cat("ZERO-PRICE RECORDS:", nrow(zero_price_records), "\n")

write.csv(
  as.data.frame(missing_values),
  "missing_values.csv"
)

write.csv(
  zero_price_records,
  "zero_price_records.csv",
  row.names = FALSE
)



# 5. DESCRIPTIVE STATISTICS


overall_summary <- analysis_data %>%
  summarise(
    total_vehicles = n(),
    average_price = mean(price),
    median_price = median(price),
    standard_deviation = sd(price),
    minimum_price = min(price),
    maximum_price = max(price),
    average_mileage = mean(mileage, na.rm = TRUE),
    average_year = mean(year, na.rm = TRUE)
  )

print(overall_summary)

write.csv(
  overall_summary,
  "overall_summary.csv",
  row.names = FALSE
)



# 6. TITLE STATUS FREQUENCY


title_frequency <- analysis_data %>%
  count(title_status) %>%
  mutate(
    percentage = round(n / sum(n) * 100, 2)
  )

print(title_frequency)

write.csv(
  title_frequency,
  "title_status_frequency.csv",
  row.names = FALSE
)



# 7. PRICE SUMMARY BY TITLE STATUS


price_summary <- analysis_data %>%
  group_by(title_status) %>%
  summarise(
    number_of_vehicles = n(),
    mean_price = mean(price),
    median_price = median(price),
    standard_deviation = sd(price),
    minimum_price = min(price),
    maximum_price = max(price),
    standard_error = sd(price) / sqrt(n()),
    .groups = "drop"
  )

print(price_summary)

write.csv(
  price_summary,
  "price_summary_by_title_status.csv",
  row.names = FALSE
)



# 8. VISUALISATION 1: BOX PLOT


box_plot <- ggplot(
  analysis_data,
  aes(x = title_status, y = price, fill = title_status)
) +
  geom_boxplot(alpha = 0.8, outlier.colour = "red") +
  labs(
    title = "Vehicle Selling Prices by Title Status",
    x = "Vehicle Title Status",
    y = "Selling Price (USD)"
  ) +
  scale_y_continuous(labels = scales::label_comma()) +
  scale_fill_manual(
    values = c(
      "clean vehicle" = "lightgreen",
      "salvage insurance" = "lightcoral"
    )
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(box_plot)

ggsave(
  "box_plot_price_by_title_status.png",
  plot = box_plot,
  width = 9,
  height = 6
)



# 9. VISUALISATION 2: PRICE HISTOGRAM


price_histogram <- ggplot(
  analysis_data,
  aes(x = price, fill = title_status)
) +
  geom_histogram(
    bins = 30,
    colour = "black",
    alpha = 0.75
  ) +
  facet_wrap(~ title_status, scales = "free_y") +
  labs(
    title = "Distribution of Vehicle Prices by Title Status",
    x = "Selling Price (USD)",
    y = "Number of Vehicles"
  ) +
  scale_x_continuous(labels = scales::label_comma()) +
  scale_fill_manual(
    values = c(
      "clean vehicle" = "lightgreen",
      "salvage insurance" = "lightcoral"
    )
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(price_histogram)

ggsave(
  "price_histogram_by_title_status.png",
  plot = price_histogram,
  width = 10,
  height = 6
)



# 10. VISUALISATION 3: VEHICLE TITLE STATUS


title_bar_plot <- ggplot(
  title_frequency,
  aes(x = title_status, y = n, fill = title_status)
) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = n),
    vjust = -0.5,
    size = 4
  ) +
  labs(
    title = "Number of Vehicles by Title Status",
    x = "Vehicle Title Status",
    y = "Number of Vehicles"
  ) +
  scale_fill_manual(
    values = c(
      "clean vehicle" = "lightgreen",
      "salvage insurance" = "lightcoral"
    )
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(title_bar_plot)

ggsave(
  "title_status_bar_plot.png",
  plot = title_bar_plot,
  width = 9,
  height = 6
)



# 11. VISUALISATION 4: MEAN PRICE COMPARISON


mean_price_plot <- ggplot(
  price_summary,
  aes(x = title_status, y = mean_price, fill = title_status)
) +
  geom_col(width = 0.6) +
  geom_errorbar(
    aes(
      ymin = mean_price - standard_error,
      ymax = mean_price + standard_error
    ),
    width = 0.2
  ) +
  labs(
    title = "Average Vehicle Price by Title Status",
    x = "Vehicle Title Status",
    y = "Mean Selling Price (USD)"
  ) +
  scale_y_continuous(labels = scales::label_comma()) +
  scale_fill_manual(
    values = c(
      "clean vehicle" = "lightgreen",
      "salvage insurance" = "lightcoral"
    )
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(mean_price_plot)

ggsave(
  "mean_price_comparison.png",
  plot = mean_price_plot,
  width = 9,
  height = 6
)



# 12. VISUALISATION 5: PRICE AND MILEAGE


price_mileage_plot <- ggplot(
  analysis_data,
  aes(x = mileage, y = price)
) +
  geom_point(alpha = 0.5, colour = "darkgreen") +
  labs(
    title = "Relationship Between Vehicle Mileage and Price",
    x = "Mileage",
    y = "Selling Price (USD)"
  ) +
  scale_y_continuous(labels = scales::label_comma()) +
  scale_x_continuous(labels = scales::label_comma()) +
  theme_minimal()

print(price_mileage_plot)

ggsave(
  "price_vs_mileage.png",
  plot = price_mileage_plot,
  width = 9,
  height = 6
)



# 13. SUPPLEMENTARY CONTINGENCY TABLE


brand_title_table <- table(
  analysis_data$brand,
  analysis_data$title_status
)

print(brand_title_table)

brand_title_percentages <- prop.table(
  brand_title_table,
  margin = 1
) * 100

print(round(brand_title_percentages, 2))

write.csv(
  as.data.frame.matrix(brand_title_table),
  "brand_title_status_contingency_table.csv"
)

write.csv(
  as.data.frame.matrix(round(brand_title_percentages, 2)),
  "brand_title_status_percentages.csv"
)



# 14. VARIANCE COMPARISON


variance_summary <- analysis_data %>%
  group_by(title_status) %>%
  summarise(
    variance = var(price),
    standard_deviation = sd(price),
    sample_size = n(),
    .groups = "drop"
  )

print(variance_summary)

write.csv(
  variance_summary,
  "variance_summary.csv",
  row.names = FALSE
)



# 15. WELCH INDEPENDENT-SAMPLES T-TEST


t_test_result <- t.test(
  price ~ title_status,
  data = analysis_data,
  var.equal = FALSE,
  alternative = "two.sided",
  conf.level = 0.95
)

print(t_test_result)



# 16. HYPOTHESIS TESTING AND RESULTS


alpha <- 0.05

t_statistic <- as.numeric(t_test_result$statistic)

degrees_freedom <- as.numeric(t_test_result$parameter)

p_value <- t_test_result$p.value

confidence_lower <- t_test_result$conf.int[1]

confidence_upper <- t_test_result$conf.int[2]

clean_mean <- price_summary %>%
  filter(title_status == "clean vehicle") %>%
  pull(mean_price)

salvage_mean <- price_summary %>%
  filter(title_status == "salvage insurance") %>%
  pull(mean_price)

mean_difference <- clean_mean - salvage_mean

hypothesis_decision <- ifelse(
  p_value < alpha,
  "Reject the null hypothesis",
  "Fail to reject the null hypothesis"
)

statistical_interpretation <- ifelse(
  p_value < alpha,
  "There is a statistically significant difference in mean vehicle prices between the two title status groups.",
  "There is insufficient statistical evidence of a difference in mean vehicle prices between the two title status groups."
)

results_summary <- tibble(
  significance_level = alpha,
  clean_vehicle_mean = clean_mean,
  salvage_insurance_mean = salvage_mean,
  mean_difference = mean_difference,
  t_statistic = t_statistic,
  degrees_of_freedom = degrees_freedom,
  p_value = p_value,
  confidence_interval_lower = confidence_lower,
  confidence_interval_upper = confidence_upper,
  hypothesis_decision = hypothesis_decision,
  interpretation = statistical_interpretation
)

print(results_summary)

write.csv(
  results_summary,
  "welch_t_test_results.csv",
  row.names = FALSE
)



# 17. FINAL DATASET EXPORT


write.csv(
  analysis_data,
  "cleaned_cars_dataset.csv",
  row.names = FALSE
)



# 18. SESSION INFORMATION


capture.output(
  sessionInfo(),
  file = "R_session_information.txt"
)

cat("\n========================================\n")
cat("ANALYSIS COMPLETED SUCCESSFULLY\n")


cat("\nTotal vehicles analysed:", nrow(analysis_data), "\n")

cat("\nMean price of clean vehicles:",
    round(clean_mean, 2), "\n")

cat("Mean price of salvage insurance vehicles:",
    round(salvage_mean, 2), "\n")

cat("\nT-statistic:", round(t_statistic, 4), "\n")

cat("Degrees of freedom:", round(degrees_freedom, 4), "\n")

cat("P-value:", format.pval(p_value), "\n")

cat("\nDecision:", hypothesis_decision, "\n")

cat("\n", statistical_interpretation, "\n")


