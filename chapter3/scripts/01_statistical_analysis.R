local_lib <- Sys.getenv(
  "LORAWAN_R_LIB",
  unset = normalizePath(file.path(getwd(), "..", "..", ".r-lib"), mustWork = FALSE)
)
dir.create(local_lib, showWarnings = FALSE, recursive = TRUE)
.libPaths(c(local_lib, .libPaths()))

required_packages <- c("readr", "dplyr")
missing_packages <- required_packages[!sapply(required_packages, requireNamespace, quietly = TRUE)]
if (length(missing_packages) > 0) {
  install.packages(missing_packages, lib = local_lib, repos = "https://cran.rstudio.com")
}

library(readr)
library(dplyr)

DATA_DIR <- Sys.getenv("LORAWAN_PREPARED_DATA_DIR", unset = file.path("..", "chapter4", "ggplot2", "data"))
OUTPUT_DIR <- Sys.getenv("LORAWAN_CHAPTER3_OUTPUT_DIR", unset = "output")
dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)

wide_data <- readr::read_csv(file.path(DATA_DIR, "lorawan_hourly_wide.csv"), show_col_types = FALSE)
long_data <- readr::read_csv(file.path(DATA_DIR, "lorawan_hourly_long.csv"), show_col_types = FALSE)
node_summary <- readr::read_csv(file.path(DATA_DIR, "node_summary.csv"), show_col_types = FALSE)

format_p <- function(value) {
  ifelse(value < 0.001, "< 0.001", sprintf("%.3f", value))
}

correlation_tests <- lapply(c("temp", "hum", "bar", "rain"), function(feature) {
  test_result <- cor.test(wide_data[[feature]], wide_data$mean_rssi, use = "complete.obs")
  tibble::tibble(
    feature = feature,
    pearson_r = unname(test_result$estimate),
    p_value = test_result$p.value,
    p_value_label = format_p(test_result$p.value),
    observations = sum(complete.cases(wide_data[, c(feature, "mean_rssi")]))
  )
}) %>%
  bind_rows()

temperature_groups <- wide_data %>%
  mutate(temp_group = ntile(temp, 4)) %>%
  group_by(temp_group) %>%
  summarise(
    hours = n(),
    mean_rssi = mean(mean_rssi, na.rm = TRUE),
    temp_min = min(temp, na.rm = TRUE),
    temp_max = max(temp, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(temp_group = paste0("Q", temp_group))

anova_data <- wide_data %>%
  mutate(temp_group = factor(ntile(temp, 4)))
anova_fit <- aov(mean_rssi ~ temp_group, data = anova_data)
anova_table <- as.data.frame(summary(anova_fit)[[1]])
anova_summary <- tibble::tibble(
  term = rownames(anova_table),
  df = anova_table$Df,
  sum_sq = anova_table$`Sum Sq`,
  mean_sq = anova_table$`Mean Sq`,
  f_value = anova_table$`F value`,
  p_value = anova_table$`Pr(>F)`,
  p_value_label = format_p(anova_table$`Pr(>F)`)
)

regression_fit <- lm(mean_rssi ~ temp + hum + bar + rain, data = wide_data)
regression_summary_object <- summary(regression_fit)
coefficient_table <- as.data.frame(coef(regression_summary_object))
regression_coefficients <- tibble::tibble(
  feature = rownames(coefficient_table),
  estimate = coefficient_table$Estimate,
  std_error = coefficient_table$`Std. Error`,
  t_value = coefficient_table$`t value`,
  p_value = coefficient_table$`Pr(>|t|)`,
  p_value_label = format_p(coefficient_table$`Pr(>|t|)`)
)

f_stats <- regression_summary_object$fstatistic
regression_summary <- tibble::tibble(
  observations = nobs(regression_fit),
  r_squared = regression_summary_object$r.squared,
  adjusted_r_squared = regression_summary_object$adj.r.squared,
  f_value = unname(f_stats[["value"]]),
  df_model = unname(f_stats[["numdf"]]),
  df_residual = unname(f_stats[["dendf"]]),
  p_value = pf(f_stats[["value"]], f_stats[["numdf"]], f_stats[["dendf"]], lower.tail = FALSE),
  p_value_label = format_p(pf(f_stats[["value"]], f_stats[["numdf"]], f_stats[["dendf"]], lower.tail = FALSE))
)

node_correlations <- node_summary %>%
  select(node, node_id, distance_m, cor_temp, cor_hum, cor_bar, cor_rain)

readr::write_csv(correlation_tests, file.path(OUTPUT_DIR, "correlation_summary.csv"))
readr::write_csv(temperature_groups, file.path(OUTPUT_DIR, "temperature_groups.csv"))
readr::write_csv(anova_summary, file.path(OUTPUT_DIR, "anova_summary.csv"))
readr::write_csv(regression_coefficients, file.path(OUTPUT_DIR, "regression_coefficients.csv"))
readr::write_csv(regression_summary, file.path(OUTPUT_DIR, "regression_summary.csv"))
readr::write_csv(node_correlations, file.path(OUTPUT_DIR, "node_correlations.csv"))

message("Chapter 3 analysis saved to ", normalizePath(OUTPUT_DIR))
