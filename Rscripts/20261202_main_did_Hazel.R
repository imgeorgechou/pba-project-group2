# ============================================================
# Did Congestion Pricing Get More People on Citi Bikes?
# Milestone 4 - (b) Main DiD Results
# Author: Hazel
# Data: rds/station_daily_panel.rds (Tina's data preparation)
#
# RQ1: Did congestion pricing (Jan 5, 2025) increase Citi Bike
#      ridership at CRZ stations?
# H1 : After the policy, ridership at CRZ stations rises relative
#      to Queens stations (DiD coefficient > 0).
#
# Structure of this script
#   Part 0  Setup: packages, data, variables, weather
#   Part 1  Baseline DiD              -> Model (1) + Figure: 2x2 DiD
#   Part 2  Two-Way Fixed Effects     -> Model (2)
#   Part 3  Weather / Calendar Controls -> Models (3), (4) + Table 4
#   Part 4  Answer RQ1, test H1       -> % effects, one-sided test,
#                                        Figure: DiD across models
#
# Outputs
#   rds/weather_daily.rds            (shared with Tina's DDD)
#   figures/figure_did_2x2.png
#   figures/table4_main_did.tex
#   figures/figure_main_did.png
# ============================================================


# ============================================================
# Part 0. Setup
# ============================================================

# --- 0.1 Packages (install once if missing) ---------------------
# install.packages(c("data.table", "fixest", "ggplot2", "jsonlite"))
library(data.table)
library(fixest)
library(ggplot2)
library(jsonlite)

# --- 0.2 Load data ----------------------------------------------
daily_panel <- readRDS("rds/station_daily_panel.rds")
setDT(daily_panel)
daily_panel[, date := as.IDate(date)]

# Check: 499 stations x 1,096 days = 546,904 rows (balanced panel)
nrow(daily_panel)
uniqueN(daily_panel$station_id)
range(daily_panel$date)
daily_panel[, .(stations = uniqueN(station_id)), by = group]   # 283 CRZ, 216 Queens

# --- 0.3 DiD variable -------------------------------------------
# treatment = 1 for CRZ stations, 0 for Queens
# post      = 1 on/after Jan 5, 2025
# did       = 1 only for CRZ stations after the policy  <- the effect we estimate
daily_panel[, did := treatment * post]

# Check: did = 1 only in the Treatment / post = 1 cell
daily_panel[, .N, by = .(group, post, did)][order(group, post)]

# --- 0.4 Calendar variables -------------------------------------
daily_panel[, month_of_year := month(date)]   # 1-12
daily_panel[, dow := wday(date)]              # 1 = Sunday ... 7 = Saturday

# US federal holidays (observed dates), 2023-2025
holidays <- as.IDate(c(
  "2023-01-02", "2023-01-16", "2023-02-20", "2023-05-29", "2023-06-19", "2023-07-04",
  "2023-09-04", "2023-10-09", "2023-11-10", "2023-11-23", "2023-12-25",
  "2024-01-01", "2024-01-15", "2024-02-19", "2024-05-27", "2024-06-19", "2024-07-04",
  "2024-09-02", "2024-10-14", "2024-11-11", "2024-11-28", "2024-12-25",
  "2025-01-01", "2025-01-20", "2025-02-17", "2025-05-26", "2025-06-19", "2025-07-04",
  "2025-09-01", "2025-10-13", "2025-11-11", "2025-11-27", "2025-12-25"
))
daily_panel[, holiday := as.integer(date %in% holidays)]
daily_panel[, treat_holiday := treatment * holiday]

daily_panel[, .(days = uniqueN(date)), by = holiday]   # 33 holiday days

# --- 0.5 Weather: Central Park daily data from Open-Meteo -------
# (free, no API key; needs internet)
weather_url <- paste0(
  "https://archive-api.open-meteo.com/v1/archive?",
  "latitude=40.7789&longitude=-73.9692",
  "&start_date=2023-01-01&end_date=2025-12-31",
  "&daily=temperature_2m_mean,precipitation_sum,snowfall_sum",
  "&timezone=America%2FNew_York"
)
weather_raw <- fromJSON(weather_url)$daily

weather <- data.table(
  date      = as.IDate(weather_raw$time),
  tavg      = weather_raw$temperature_2m_mean,   # daily mean temperature (C)
  precip_mm = weather_raw$precipitation_sum,     # precipitation (mm)
  snow_cm   = weather_raw$snowfall_sum           # snowfall (cm)
)
weather[, rain_day   := as.integer(precip_mm >= 1)]    # rainy day: >= 1 mm
weather[, heavy_rain := as.integer(precip_mm >= 10)]   # heavy rain: >= 10 mm
weather[, snow_day   := as.integer(snow_cm > 0)]       # any snowfall

nrow(weather)       # 1096
summary(weather)

# Save so the whole team uses the SAME weather data (e.g. Tina's DDD)
saveRDS(weather, "rds/weather_daily.rds")

# Merge weather into the panel
daily_panel <- merge(daily_panel, weather, by = "date", all.x = TRUE)
colSums(is.na(daily_panel[, .(tavg, precip_mm, snow_cm)]))   # all 0


# ============================================================
# Part 1. Baseline DiD
# ============================================================
# Model:  log_ridership = a + b1*CRZ + b2*Post + b3*(CRZ x Post) + e
#   b1 : CRZ vs. Queens gap before the policy
#   b2 : change for everyone after the policy date
#   b3 : EXTRA change for CRZ after the policy  -> DiD effect
# SE clustered by station (the same station's days are correlated)

m1 <- feols(
  log_ridership ~ treatment + post + did,
  data = daily_panel,
  cluster = ~station_id
)
summary(m1)

# --- 1.1 The 2x2 table behind the Baseline DiD ------------------
did_means <- daily_panel[
  ,
  .(avg_log = mean(log_ridership)),
  by = .(group, post)
][order(group, post)]
did_means

# Hand calculation: (CRZ after - CRZ before) - (Queens after - Queens before)
crz_change    <- did_means[group == "Treatment" & post == 1, avg_log] -
                 did_means[group == "Treatment" & post == 0, avg_log]
queens_change <- did_means[group == "Control" & post == 1, avg_log] -
                 did_means[group == "Control" & post == 0, avg_log]
did_by_hand   <- crz_change - queens_change

round(c(CRZ_change = crz_change, Queens_change = queens_change,
        DiD_by_hand = did_by_hand, DiD_model1 = unname(coef(m1)["did"])), 4)
# DiD_by_hand should equal DiD_model1

# --- 1.2 Figure: 2x2 DiD ----------------------------------------
# Plot each group's change relative to its own pre-policy level,
# so both lines start at 0 and the small gap becomes visible.
did_means[, change := avg_log - avg_log[post == 0], by = group]
did_means[, line := ifelse(group == "Treatment", "CRZ (actual)", "Queens (actual)")]

# Counterfactual: CRZ without the policy would have grown like Queens
counterfactual <- data.table(
  post   = c(0, 1),
  change = c(0, queens_change),
  line   = "CRZ (counterfactual)"
)

plot_2x2 <- rbind(
  did_means[, .(post, change, line)],
  counterfactual
)
plot_2x2[, line := factor(line, levels = c("Queens (actual)", "CRZ (actual)", "CRZ (counterfactual)"))]
fig_2x2 <- ggplot(plot_2x2, aes(x = post, y = change, color = line, linetype = line)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  # bracket showing the DiD gap at the post-policy point
  annotate(
    "segment",
    x = 1.04, xend = 1.04,
    y = crz_change, yend = queens_change,
    color = "red", linewidth = 0.8
  ) +
  annotate(
    "text",
    x = 1.07, y = (crz_change + queens_change) / 2,
    label = sprintf("DiD = %.3f", did_by_hand),
    hjust = 0, color = "red", size = 4
  ) +
  scale_x_continuous(
    breaks = c(0, 1),
    labels = c("Pre-policy\n(2023-2024)", "Post-policy\n(2025)"),
    expand = expansion(mult = c(0.1, 0.3))
  ) +
  scale_color_manual(values = c(
    "CRZ (actual)"         = "steelblue",
    "CRZ (counterfactual)" = "steelblue",
    "Queens (actual)"      = "#94A3B8"
  )) +
  scale_linetype_manual(values = c(
    "CRZ (actual)"         = "solid",
    "CRZ (counterfactual)" = "dashed",
    "Queens (actual)"      = "solid"
  )) +
  labs(
    title = "Baseline DiD: CRZ vs. Queens Before and After Congestion Pricing",
    subtitle = "Change in average log ridership relative to each group's pre-policy level",
    x = NULL,
    y = "Change in log(daily trips + 1)",
    color = NULL, linetype = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", plot.title = element_text(face = "bold"))

print(fig_2x2)
ggsave("figures/figure_did_2x2.png", plot = fig_2x2, width = 8, height = 5.5, dpi = 200)


# ============================================================
# Part 2. Two-Way Fixed Effects (TWFE)
# ============================================================
# Replace the two rough dummies with fixed effects:
#   CRZ  -> station FE : each station has its own baseline level
#   Post -> date FE    : each day has its own citywide shock
#                        (weather, holidays, system growth, ...)
# Model:  log_ridership = station FE + date FE + b*(CRZ x Post) + e

m2 <- feols(
  log_ridership ~ did | station_id + date,
  data = daily_panel,
  cluster = ~station_id
)
summary(m2)

# Note: in a balanced panel (every station observed on every day),
# TWFE gives exactly the same DiD estimate as the Baseline DiD.
round(c(baseline = unname(coef(m1)["did"]), twfe = unname(coef(m2)["did"])), 4)


# ============================================================
# Part 3. Weather / Calendar Controls (model comparison)
# ============================================================
# Date FE already removes anything that hits CRZ and Queens EQUALLY.
# Section a) showed the two groups have different seasonal swings,
# so we add controls that are allowed to DIFFER by group.

# --- 3.1 Model (3): + group-specific calendar controls ----------
#   treatment^month_of_year : each group gets its own seasonal pattern
#   treatment^dow           : each group gets its own weekday pattern
#   treat_holiday           : extra holiday drop for CRZ
m3 <- feols(
  log_ridership ~ did + treat_holiday |
    station_id + date + treatment^month_of_year + treatment^dow,
  data = daily_panel,
  cluster = ~station_id
)
summary(m3)

# --- 3.2 Model (4): + group-specific weather controls -----------
# Weather is the same for the whole city, so the date FE already
# removes its main effect. Only weather x CRZ can enter:
# does rain / snow / temperature affect CRZ differently from Queens?
m4 <- feols(
  log_ridership ~ did + treat_holiday +
    treatment:rain_day + treatment:heavy_rain +
    treatment:snow_day + treatment:tavg |
    station_id + date + treatment^month_of_year + treatment^dow,
  data = daily_panel,
  cluster = ~station_id
)
summary(m4)

# --- 3.3 Table 4: compare the four models -----------------------
var_labels <- c(
  did                       = "CRZ x Post (DiD effect)",
  treatment                 = "CRZ",
  post                      = "Post (after Jan 5, 2025)",
  treat_holiday             = "CRZ x Holiday",
  "treatment:rain_day"      = "CRZ x Rainy day",
  "treatment:heavy_rain"    = "CRZ x Heavy rain",
  "treatment:snow_day"      = "CRZ x Snow day",
  "treatment:tavg"          = "CRZ x Temperature (C)",
  station_id                = "Station FE",
  date                      = "Date FE",
  "treatment^month_of_year" = "Group x Calendar-month FE",
  "treatment^dow"           = "Group x Day-of-week FE"
)
model_headers <- c("Baseline DiD", "TWFE", "+ Calendar", "+ Weather")

etable(
  m1, m2, m3, m4,
  dict = var_labels,
  headers = model_headers,
  digits = 3,
  fitstat = ~ n + r2
)

# Save for the report (LaTeX table, works in Quarto)
etable(
  m1, m2, m3, m4,
  dict = var_labels,
  headers = model_headers,
  digits = 3,
  fitstat = ~ n + r2,
  file = "figures/table4_main_did.tex",
  replace = TRUE
)


# ============================================================
# Part 4. Answer RQ1 and test H1
# ============================================================

# --- 4.1 DiD effect in % with 95% CI ----------------------------
# log-point coefficient b  ->  % change = (exp(b) - 1) * 100
models <- list(
  "(1) Baseline DiD" = m1,
  "(2) TWFE"         = m2,
  "(3) + Calendar"   = m3,
  "(4) + Weather"    = m4
)

did_summary <- rbindlist(lapply(models, function(m) {
  b  <- unname(coef(m)["did"])
  se <- unname(se(m)["did"])
  t  <- b / se
  p2 <- unname(pvalue(m)["did"])           # two-sided p-value from fixest
  p1 <- ifelse(t > 0, p2 / 2, 1 - p2 / 2)  # one-sided p-value for H1: effect > 0
  data.table(
    estimate     = round(b, 4),
    se           = round(se, 4),
    t_value      = round(t, 2),
    p_two_sided  = round(p2, 3),   # H0: effect = 0
    p_one_sided  = round(p1, 3),   # H0: effect <= 0  vs.  H1: effect > 0
    pct_change   = round((exp(b) - 1) * 100, 2),
    ci_low_pct   = round((exp(b - 1.96 * se) - 1) * 100, 2),
    ci_high_pct  = round((exp(b + 1.96 * se) - 1) * 100, 2)
  )
}), idcol = "model")

did_summary

# --- 4.2 Test H1 ------------------------------------------------
# H1 is directional (congestion pricing INCREASED ridership), so the
# matching test is one-sided: H0: b <= 0  vs.  H1: b > 0.
# H1 is supported only if the estimate is positive AND p_one_sided < 0.05.
did_summary[, H1_supported := ifelse(estimate > 0 & p_one_sided < 0.05, "Yes", "No")]
did_summary[, .(model, estimate, pct_change, p_two_sided, p_one_sided, H1_supported)]

# --- 4.3 Figure: DiD effect across the four models --------------
did_summary[, model := factor(model, levels = model)]   # keep (1)-(4) order

fig_did <- ggplot(did_summary, aes(x = model, y = pct_change)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_col(fill = "steelblue", width = 0.6) +
  geom_errorbar(aes(ymin = ci_low_pct, ymax = ci_high_pct), width = 0.15) +
  geom_text(
    aes(label = sprintf("%.2f%%", pct_change), y = ci_low_pct),
    vjust = 1.5, size = 3.5
  ) +
  scale_y_continuous(
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0.15, 0.1))
  ) +
  labs(
    title = "Estimated Effect of Congestion Pricing on CRZ Citi Bike Ridership",
    subtitle = "DiD estimate (CRZ vs. Queens) with 95% confidence intervals, SE clustered by station",
    x = NULL,
    y = "Estimated Change in Ridership + 1 (%)"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

print(fig_did)
ggsave("figures/figure_main_did.png", plot = fig_did, width = 9, height = 5.5, dpi = 200)


# ============================================================
# Results (run on Dec 2, 2026)
#   (1) Baseline DiD : -0.020 (SE 0.017), p = 0.24
#   (2) TWFE         : -0.020 (SE 0.017), p = 0.24  [= (1), balanced panel]
#   (3) + Calendar   : -0.019 (SE 0.017);  CRZ x Holiday = -0.209***
#   (4) + Weather    : -0.019 (SE 0.017);  CRZ x Rain = -0.025***,
#                      CRZ x Heavy rain = -0.034***, CRZ x Snow = +0.024***,
#                      CRZ x Temp = +0.004***
# Answer to RQ1: no evidence that congestion pricing increased Citi Bike
# ridership at CRZ stations (about -2%, not significant). H1 not supported.
# ============================================================
