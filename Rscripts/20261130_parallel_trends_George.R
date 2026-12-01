# ============================================================
# NYC Congestion Pricing & Citi Bike
# Milestone 4 - (a) Descriptive Analysis: Parallel Trends Tests
# Uses rds/station_daily_panel.rds (Tina's data preparation)
# ============================================================

library(data.table)
library(fixest)    # install.packages("fixest") if needed
library(ggplot2)

daily_panel <- readRDS("rds/station_daily_panel.rds")
setDT(daily_panel)

# ------------------------------------------------------------
# Step 1: Descriptive table (average daily trips per station)
# ------------------------------------------------------------
desc_table <- daily_panel[
  ,
  .(
    stations = uniqueN(station_id),
    avg_daily_trips = round(mean(ridership), 1),
    avg_log_trips = round(mean(log_ridership), 3)
  ),
  by = .(group, year = year(date))
][order(group, year)]

desc_table

# Year-over-year growth by group
desc_table[, growth := round(avg_daily_trips / shift(avg_daily_trips) - 1, 3), by = group]
desc_table

# ------------------------------------------------------------
# Step 2: Station-month panel
# ------------------------------------------------------------
monthly_panel <- daily_panel[
  ,
  .(log_ridership = mean(log_ridership)),
  by = .(station_id, year_month, treatment)
]
monthly_panel[, year_month := as.Date(year_month)]
monthly_panel[, year := year(year_month)]
monthly_panel[, month_of_year := month(year_month)]

# ------------------------------------------------------------
# Step 3: Monthly event study
# Each coefficient = how much bigger the CRZ-Queens gap is in that
# month compared with December 2024 (the last month before the policy).
# Station FE + month FE, SE clustered by station.
# ------------------------------------------------------------
es_model <- feols(
  log_ridership ~ i(year_month, treatment, ref = as.Date("2024-12-01")) |
    station_id + year_month,
  data = monthly_panel,
  cluster = ~station_id
)

summary(es_model)
iplot(es_model, main = "Event study: CRZ vs. Queens")

# Figure 6: show each month relative to the 2024 average gap
# (December 2024 alone is a holiday month, so it is a noisy baseline)
es_coef <- coef(es_model)
es_vcov <- vcov(es_model)
all_months <- sort(unique(monthly_panel$year_month))
coef_names <- paste0("year_month::", all_months, ":treatment")
ref_month <- as.Date("2024-12-01")

# Check that the coefficient names look as expected
stopifnot(all(setdiff(coef_names, paste0("year_month::", ref_month, ":treatment")) %in% names(es_coef)))

# Contrast matrix: (month k coefficient) - (average of the 12 months of 2024)
L <- matrix(0, nrow = length(all_months), ncol = length(es_coef),
            dimnames = list(as.character(all_months), names(es_coef)))
months_2024 <- all_months[year(all_months) == 2024]
for (k in seq_along(all_months)) {
  if (all_months[k] != ref_month) L[k, coef_names[k]] <- 1
  for (j in seq_along(months_2024)) {
    if (months_2024[j] != ref_month) {
      nm <- paste0("year_month::", months_2024[j], ":treatment")
      L[k, nm] <- L[k, nm] - 1 / 12
    }
  }
}

es_plot_data <- data.table(
  month = all_months,
  estimate = as.vector(L %*% es_coef),
  se = sqrt(diag(L %*% es_vcov %*% t(L)))
)
es_plot_data[, period := ifelse(month < as.Date("2025-01-01"), "Pre-policy", "Post-policy")]
es_plot_data

fig6 <- ggplot(es_plot_data, aes(x = month, y = estimate, color = period)) +
  geom_hline(yintercept = 0, color = "grey50") +
  geom_vline(xintercept = as.Date("2024-12-20"), linetype = "dashed", color = "red") +
  geom_pointrange(aes(ymin = estimate - 1.96 * se, ymax = estimate + 1.96 * se)) +
  scale_color_manual(values = c("Pre-policy" = "#20A39E", "Post-policy" = "#8064A2")) +
  scale_x_date(date_breaks = "4 months", date_labels = "%Y-%m") +
  labs(
    title = "Event Study: CRZ vs. Queens, by Month",
    subtitle = "Difference in log ridership relative to the 2024 average gap, 95% CI (SE clustered by station)",
    x = "Month",
    y = "Treatment - Control (log points)",
    color = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))

print(fig6)

ggsave("figures/figure6_event_study.png", plot = fig6, width = 11, height = 5.5, dpi = 200)

# Joint test: are all 23 pre-policy coefficients equal to zero?
wald(es_model, keep = "year_month::2023|year_month::2024")

# ------------------------------------------------------------
# Step 4: Pre-trend tests that allow for seasonal swings
# (pre-policy data only: 2023-2024)
# ------------------------------------------------------------
pre_panel <- monthly_panel[year < 2025]
pre_panel[, t := (year - 2023) * 12 + month_of_year]

# 4a. Linear pre-trend: does the gap grow or shrink steadily over time?
trend_model <- feols(
  log_ridership ~ t:treatment |
    station_id + year_month + month_of_year^treatment,
  data = pre_panel,
  cluster = ~station_id
)
summary(trend_model)

# 4b. Placebo: pretend the policy started in January 2024
pre_panel[, fake_policy := as.integer(year == 2024) * treatment]
placebo_model <- feols(
  log_ridership ~ fake_policy | station_id + year_month,
  data = pre_panel,
  cluster = ~station_id
)
summary(placebo_model)

# 4c. Yearly version over the full sample (2024 = reference year)
monthly_panel[, treat_2023 := as.integer(year == 2023) * treatment]
monthly_panel[, treat_2025 := as.integer(year == 2025) * treatment]
yearly_model <- feols(
  log_ridership ~ treat_2023 + treat_2025 | station_id + year_month,
  data = monthly_panel,
  cluster = ~station_id
)
summary(yearly_model)

etable(trend_model, placebo_model, yearly_model)
