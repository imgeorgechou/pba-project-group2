
# ============================================================
# Did Congestion Pricing Get More People on Citi Bikes?
# Author: Tina Yeh
# Section: Heterogeneity Analysis (H2)
# Method: Triple Difference (DDD)
# ============================================================

# Step 1: Load Packages and Data

# install.packages("fixest")
# install.packages("knitr")

library(data.table)
library(ggplot2)
library(fixest)
library(knitr)

peak_panel <- readRDS("rds/peak_offpeak_panel.rds")


# Step 2: Data Inspection

# Check dataset dimensions
dim(peak_panel)

# Check variable names
names(peak_panel)

# Preview the dataset
head(peak_panel)

# Check data structure
str(peak_panel)

# Check missing values
colSums(is.na(peak_panel))

# Check missing records
missing_table <- peak_panel[, .(
  observations = .N,
  missing_records = sum(missing_record),
  missing_rate = round(mean(missing_record) * 100, 2)
), by = .(group, year, period)]

print(kable(
  missing_table,
  caption = "Missing Records by Group, Year and Period"
))


# Step 3: Variable Preparation

# Create peak indicator
peak_panel[, peak := as.integer(period == "Peak")]

# Create DiD interaction
peak_panel[, did := treatment * post]

# Create DDD interaction
peak_panel[, ddd := treatment * post * peak]

# Create treatment-peak interaction
peak_panel[, treatment_peak := treatment * peak]

# Check variable combinations
peak_panel[, .N, by = .(
  group, treatment, post, period, peak, did, ddd
)]


# Step 4: Pre-trend Visualization

# Calculate weekly average log ridership
weekly_avg <- peak_panel[post == 0, .(
  avg_log_ridership = mean(log_ridership)
), by = .(week, group, period)]

# Calculate treatment-control gaps
weekly_gap <- dcast(
  weekly_avg,
  week + period ~ group,
  value.var = "avg_log_ridership"
)

weekly_gap[, gap := Treatment - Control]

# Calculate the difference between peak and off-peak gaps
weekly_ddd <- dcast(
  weekly_gap,
  week ~ period,
  value.var = "gap"
)

weekly_ddd[, ddd_gap := Peak - `Off-Peak`]

# Calculate average pre-policy DDD gap
mean(weekly_ddd$ddd_gap)

# Plot pre-policy DDD trend
pretrend_plot <- ggplot(
  weekly_ddd,
  aes(x = week, y = ddd_gap)
) +
  geom_line(
    color = "steelblue",
    linewidth = 0.8
  ) +
  geom_hline(
    yintercept = mean(weekly_ddd$ddd_gap),
    linetype = "dashed",
    color = "red"
  ) +
  labs(
    title = "Pre-policy DDD Trend",
    subtitle = "Difference between Peak and Off-Peak Ridership Gaps",
    x = "Week",
    y = "Peak Gap - Off-Peak Gap"
  ) +
  theme_minimal()

print(pretrend_plot)


# Step 5: Pre-trend Statistical Test

# Create relative month
peak_panel[, event_month := as.integer(
  (year - 2025) * 12 + (month - 1)
)]

# Estimate pre-policy event study model
pretrend_model <- feols(
  log_ridership ~
    i(event_month, treatment, ref = -1) +
    i(event_month, treatment_peak, ref = -1) |
    station_id^period + date^period,
  data = peak_panel[event_month < 0],
  cluster = ~station_id
)

# Joint Wald Test
wald_result <- wald(
  pretrend_model,
  keep = "event_month::.*:treatment_peak$"
)

# Create statistical results table
wald_table <- data.table(
  Statistic = c(
    "Reference Month",
    "F-statistic",
    "Degrees of Freedom (Numerator)",
    "Degrees of Freedom (Denominator)",
    "P-value",
    "Test Decision"
  ),
  Result = c(
    "December 2024",
    round(wald_result$stat, 4),
    wald_result$df1,
    wald_result$df2,
    format.pval(wald_result$p, digits = 4),
    ifelse(
      wald_result$p < 0.05,
      "Reject H0",
      "Fail to reject H0"
    )
  )
)

print(kable(
  wald_table,
  caption = "Joint Wald Test for Pre-policy DDD Coefficients"
))


# Step 6: Baseline DDD Model

ddd_model1 <- feols(
  log_ridership ~ did + ddd |
    station_id^period + date^period,
  data = peak_panel,
  cluster = ~station_id
)

summary(ddd_model1)


# Step 7: Seasonal-adjusted DDD Model

ddd_model2 <- feols(
  log_ridership ~ did + ddd +
    i(month, treatment, ref = 1) +
    i(month, treatment_peak, ref = 1) |
    station_id^period + date^period,
  data = peak_panel,
  cluster = ~station_id
)

summary(ddd_model2)


# Step 8: Adjusted Pre-trend Test

# Create pre-policy dataset
pre_panel <- copy(
  peak_panel[year %in% c(2023, 2024)]
)

# Create year-specific interactions
pre_panel[, treatment_2024 :=
            treatment * as.integer(year == 2024)]

pre_panel[, treatment_peak_2024 :=
            treatment_peak * as.integer(year == 2024)]

# Estimate year-over-year DDD differences
# after controlling for calendar-month seasonality
adjusted_pretrend_model <- feols(
  log_ridership ~
    i(month, treatment, ref = 1) +
    i(month, treatment_peak, ref = 1) +
    i(month, treatment_2024) +
    i(month, treatment_peak_2024) |
    station_id^period + date^period,
  data = pre_panel,
  cluster = ~station_id
)

# Joint Wald Test for year-over-year DDD differences
adjusted_wald <- wald(
  adjusted_pretrend_model,
  keep = "month::.*:treatment_peak_2024$"
)

# Compare original and adjusted pre-trend tests
pretrend_comparison <- data.table(
  Statistic = c(
    "Null Hypothesis",
    "F-statistic",
    "Numerator df",
    "Denominator df",
    "P-value",
    "Test Decision"
  ),
  Original = c(
    "All pre-policy DDD coefficients equal zero",
    round(wald_result$stat, 4),
    wald_result$df1,
    wald_result$df2,
    format.pval(wald_result$p, digits = 4),
    ifelse(
      wald_result$p < 0.05,
      "Reject H0",
      "Fail to reject H0"
    )
  ),
  Seasonal_Adjusted = c(
    "All same-month year-over-year DDD differences equal zero",
    round(adjusted_wald$stat, 4),
    adjusted_wald$df1,
    adjusted_wald$df2,
    format.pval(adjusted_wald$p, digits = 4),
    ifelse(
      adjusted_wald$p < 0.05,
      "Reject H0",
      "Fail to reject H0"
    )
  )
)

print(kable(
  pretrend_comparison,
  caption = "Original and Seasonal-adjusted Pre-trend Tests"
))

# Extract adjusted pre-trend coefficients
adjusted_names <- grep(
  "^month::[0-9]+:treatment_peak_2024$",
  names(coef(adjusted_pretrend_model)),
  value = TRUE
)

# Check that all 12 monthly differences are estimable
stopifnot(length(adjusted_names) == 12)

adjusted_ci <- confint(adjusted_pretrend_model)[
  adjusted_names, , drop = FALSE
]

adjusted_plot_data <- data.table(
  month = as.integer(
    sub(
      ":treatment_peak_2024$",
      "",
      sub("^month::", "", adjusted_names)
    )
  ),
  estimate = unname(
    coef(adjusted_pretrend_model)[adjusted_names]
  ),
  lower = adjusted_ci[, 1],
  upper = adjusted_ci[, 2]
)

setorder(adjusted_plot_data, month)

# Plot seasonal-adjusted pre-policy differences
adjusted_pretrend_plot <- ggplot(
  adjusted_plot_data,
  aes(x = month, y = estimate)
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "red"
  ) +
  geom_line(
    color = "steelblue",
    linewidth = 0.7
  ) +
  geom_pointrange(
    aes(ymin = lower, ymax = upper),
    color = "steelblue"
  ) +
  scale_x_continuous(
    breaks = 1:12,
    labels = month.abb
  ) +
  labs(
    title = "Seasonal-adjusted Pre-policy DDD Differences",
    subtitle = "2024 vs. 2023 within the Same Calendar Month",
    x = "Calendar Month",
    y = "Year-over-Year DDD Difference"
  ) +
  theme_minimal()

print(adjusted_pretrend_plot)


# Step 9: Model Comparison

# Store models
ddd_models <- list(
  "Baseline DDD" = ddd_model1,
  "Seasonal-adjusted DDD" = ddd_model2
)

# Create regression comparison table
regression_table <- data.table(
  Variable = c(
    "Treatment x Post",
    "Standard Error",
    "P-value",
    "Treatment x Post x Peak",
    "Standard Error",
    "P-value",
    "Station x Period FE",
    "Date x Period FE",
    "Seasonal Controls",
    "Weather Controls",
    "Observations",
    "R-squared",
    "Within R-squared"
  )
)

# Function to extract model results
extract_model_results <- function(
    model,
    seasonal = "No",
    weather = "No") {
  
  ct <- coeftable(model)
  
  c(
    sprintf("%.4f", ct["did", 1]),
    sprintf("(%.4f)", ct["did", 2]),
    format.pval(ct["did", 4], digits = 4),
    sprintf("%.4f", ct["ddd", 1]),
    sprintf("(%.4f)", ct["ddd", 2]),
    format.pval(ct["ddd", 4], digits = 4),
    "Yes",
    "Yes",
    seasonal,
    weather,
    format(nobs(model), big.mark = ","),
    sprintf("%.5f", r2(model, "r2")),
    sprintf("%.6f", r2(model, "wr2"))
  )
}

regression_table[, `Baseline DDD` :=
                   extract_model_results(ddd_model1)]

regression_table[, `Seasonal-adjusted DDD` :=
                   extract_model_results(
                     ddd_model2,
                     seasonal = "Yes"
                   )]

# Display regression comparison table
print(kable(
  regression_table,
  caption = "DDD Regression Results"
))

# Extract DDD coefficients for visualization
coef_plot_data <- rbindlist(lapply(
  names(ddd_models),
  function(model_name) {
    
    model <- ddd_models[[model_name]]
    
    ci <- confint(model, parm = "ddd")
    
    data.table(
      model = model_name,
      estimate = as.numeric(coef(model)["ddd"]),
      lower = as.numeric(ci[1, 1]),
      upper = as.numeric(ci[1, 2])
    )
  }
))

# Check plot data
print(coef_plot_data)

# Set model order
coef_plot_data[, model := factor(
  model,
  levels = rev(names(ddd_models))
)]

# Plot DDD coefficient comparison
ddd_coef_plot <- ggplot(
  coef_plot_data,
  aes(x = model, y = estimate)
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "red"
  ) +
  geom_pointrange(
    aes(ymin = lower, ymax = upper),
    color = "steelblue",
    linewidth = 0.8
  ) +
  coord_flip() +
  labs(
    title = "DDD Coefficient Estimates Across Models",
    subtitle = "Point Estimates with 95% Confidence Intervals",
    x = NULL,
    y = "DDD Coefficient"
  ) +
  theme_minimal()

print(ddd_coef_plot)


# Step 10: Peak vs. Off-Peak Effects

# Function to calculate linear combinations
calculate_effects <- function(model) {
  
  # Extract coefficients
  b <- coef(model)[c("did", "ddd")]
  
  # Extract variance-covariance matrix
  V <- vcov(model)[
    c("did", "ddd"),
    c("did", "ddd")
  ]
  
  # Define coefficient combinations
  L <- rbind(
    "Off-Peak" = c(1, 0),
    "Peak" = c(1, 1),
    "Peak minus Off-Peak" = c(0, 1)
  )
  
  # Calculate estimates
  estimates <- as.vector(L %*% b)
  
  # Calculate standard errors
  standard_errors <- sqrt(
    diag(L %*% V %*% t(L))
  )
  
  # Cluster-based degrees of freedom
  df <- degrees_freedom(model, type = "t")
  
  # Calculate t-statistics and p-values
  t_values <- estimates / standard_errors
  
  p_values <- 2 * pt(
    -abs(t_values),
    df = df
  )
  
  # Calculate 95% confidence intervals
  critical_value <- qt(0.975, df = df)
  
  lower <- estimates -
    critical_value * standard_errors
  
  upper <- estimates +
    critical_value * standard_errors
  
  # Return statistical results
  data.table(
    Effect = rownames(L),
    Estimate = estimates,
    SE = standard_errors,
    P_value = p_values,
    Lower_CI = lower,
    Upper_CI = upper,
    Percent_Effect = 100 * expm1(estimates),
    Percent_Lower = 100 * expm1(lower),
    Percent_Upper = 100 * expm1(upper)
  )
}

# Calculate effects for all models
effects_table <- rbindlist(lapply(
  ddd_models,
  calculate_effects
), idcol = "Model")

# Display statistical results
print(kable(
  effects_table[, .(
    Model,
    Effect,
    Estimate,
    SE,
    P_value,
    Lower_CI,
    Upper_CI,
    Percent_Effect
  )],
  digits = 4,
  caption = "Estimated Peak and Off-Peak Policy Effects"
))

# Prepare data for visualization
effects_plot_data <- copy(
  effects_table[
    Effect %in% c("Off-Peak", "Peak")
  ]
)

effects_plot_data[, Effect := factor(
  Effect,
  levels = c("Off-Peak", "Peak")
)]

effects_plot_data[, Model := factor(
  Model,
  levels = names(ddd_models)
)]

# Plot peak vs. off-peak policy effects
peak_effect_plot <- ggplot(
  effects_plot_data,
  aes(
    x = Model,
    y = Percent_Effect,
    fill = Effect
  )
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "red"
  ) +
  geom_col(
    position = position_dodge(width = 0.7),
    width = 0.6
  ) +
  geom_errorbar(
    aes(
      ymin = Percent_Lower,
      ymax = Percent_Upper
    ),
    position = position_dodge(width = 0.7),
    width = 0.15
  ) +
  geom_text(
    aes(
      label = sprintf("%.2f%%", Percent_Effect),
      y = Percent_Lower
    ),
    position = position_dodge(width = 0.7),
    vjust = 1.5,
    size = 3.5
  ) +
  scale_fill_manual(
    values = c(
      "Off-Peak" = "#94A3B8",
      "Peak" = "steelblue"
    )
  ) +
  scale_y_continuous(
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0.15, 0.1))
  ) +
  labs(
    title = "Estimated Policy Effects: Peak vs. Off-Peak",
    subtitle = "Point Estimates with 95% Confidence Intervals",
    x = NULL,
    y = "Estimated Change in Ridership + 1 (%)",
    fill = "Period"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top"
  )

print(peak_effect_plot)
