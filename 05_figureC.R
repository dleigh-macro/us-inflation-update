# =============================================================================
# 05_figureC.R -- Figure C. Predictions for Median CPI Inflation Since the
#                 Pandemic: Comparison Across Sample Periods
#                 (also the estimates in Table 1)
#
# Phillips curve, estimated by OLS on monthly data:
#   Median - pe = a + b1*x + b2*x^2 + b3*x^3 + c1*h + c2*h^2 + c3*h^3 + e
#   x = 12-month average of V/U
#   h = 12-month average of the headline shock (CPI - Median)
# Two samples: January 1985 - September 2022 (the BPEA paper's sample) and
# January 1985 - latest month (full sample). Fitted values plus pe are
# compared with actual median CPI inflation since 2020, as monthly
# annualized rates (left panel) and twelve-month rates (right panel).
# =============================================================================

source("setup.R")
dm <- add_phillips_vars(load_data())   # regression variables y, x, h, ... (see setup.R)
latest <- max(dm$date)

fit_bpea <- lm(phillips_curve, data = dm[dm$date >= est_start & dm$date <= bpea_end, ])
fit_full <- lm(phillips_curve, data = dm[dm$date >= est_start & dm$date <= latest, ])

# ---- Table 1: coefficients with Newey-West (12 lags) standard errors -------
table1_column <- function(fit) {
  se <- newey_west_se(fit, lag = 12)
  s  <- summary(fit)
  c(rbind(coef(fit), se), nobs(fit), s$r.squared, s$adj.r.squared)
}
terms <- c("Constant", "V/U", "V/U-squared", "V/U-cubed", "H", "H-squared", "H-cubed")
table1 <- data.frame(
  row = c(rbind(terms, paste0("  (s.e. ", terms, ")")), "Observations", "R2", "Adjusted R2"),
  sample_to_2022m9 = round(table1_column(fit_bpea), 3),
  full_sample      = round(table1_column(fit_full), 3))
names(table1)[3] <- paste0("sample_to_", format(latest, "%Y-%m"))
write.csv(table1, file.path(output_dir, "table1.csv"), row.names = FALSE)
cat("\nTable 1. Phillips curve estimates (Newey-West standard errors, 12 lags)\n")
print(table1, row.names = FALSE)

# ---- Fitted values ----------------------------------------------------------
# Predicted inflation gap plus expectations = predicted median CPI inflation.
dm$actual    <- dm$Median
dm$fit_full  <- predict(fit_full, newdata = dm) + dm$pe
dm$fit_bpea  <- predict(fit_bpea, newdata = dm) + dm$pe
for (v in c("actual", "fit_full", "fit_bpea")) dm[[paste0(v, "_12")]] <- twelve_month_rate(dm[[v]])

d <- dm[dm$date >= chart_start, ]

# ---- Chart ------------------------------------------------------------------
series_labels <- c(actual   = "Actual",
                   fit_bpea = "Fitted: Sample ending September 2022",
                   fit_full = "Fitted: Full sample")
series_colours <- c(actual = "black", fit_bpea = "blue", fit_full = "red")

panelC <- function(suffix, title) {
  p <- do.call(rbind, lapply(names(series_labels), function(s)
    data.frame(date = d$date, series = s, value = d[[paste0(s, suffix)]])))
  # draw actual last so it sits on top
  p$series <- factor(p$series, levels = c("fit_full", "fit_bpea", "actual"))
  ggplot(p, aes(date, value, colour = series)) +
    geom_hline(yintercept = 0, colour = "grey85", linewidth = 0.4) +
    geom_vline(xintercept = bpea_end, colour = "black", linewidth = 0.4) +
    geom_line(linewidth = 0.6) +
    scale_colour_manual(NULL, values = series_colours, labels = series_labels,
                        breaks = names(series_labels)) +
    scale_y_continuous(breaks = seq(0, 10, 2)) +
    coord_cartesian(ylim = c(0, 10)) +
    scale_x_monthly(chart_start, latest) +
    guides(x = guide_axis(minor.ticks = TRUE)) +
    labs(title = title, x = NULL, y = NULL) +
    theme_blm()
}

note <- paste0(
  "Sources: Federal Reserve Bank of Cleveland (median CPI); US Bureau of Labor Statistics (CPI-U; JOLTS ",
  "job openings; number unemployed; via FRED); Federal Reserve Bank of Philadelphia (Survey of Professional ",
  "Forecasters); Barnichon (2010); authors' calculations. ",
  "Note: \"Actual\" is median CPI inflation. Fitted values are predictions from the monthly Phillips curve ",
  "median CPI inflation - expectations = a + cubic in V/U + cubic in H + residual, where expectations are the ",
  "SPF median 10-year-ahead CPI inflation forecast and V/U and H are 12-month averages of the ratio of job ",
  "openings to unemployed and of the headline shock (headline minus median CPI inflation). The equation is ",
  "estimated by OLS for January 1985-September 2022 (blue; predictions after September 2022 are out of ",
  "sample) and for January 1985-", month_name(latest), " (red). Predictions use actual values of V/U, H, and ",
  "expectations; if job openings for the latest month are not yet published, V/U is set equal to its previous ",
  "value. Left panel: monthly annualized rates; right panel: twelve-month rates. Vertical line indicates ",
  "September 2022. Sample endpoint is ", month_name(latest), ".")
title <- title_lines(paste("Figure C. Predictions for Median CPI Inflation Since the Pandemic:",
                           "Comparison Across Sample Periods"), "percent")
save_two_panels(panelC("", "Monthly annualized inflation"),
                panelC("_12", "Twelve-month inflation"), "figureC", note = note, title = title)

# ---- Chart data and numbers for the text ------------------------------------
out <- data.frame(date = format(d$date, "%Y-%m"),
                  round(d[, c("actual", "fit_bpea", "fit_full",
                              "actual_12", "fit_bpea_12", "fit_full_12")], 3))
write.csv(out, file.path(output_dir, "figureC_data.csv"), row.names = FALSE)

cat("\nTwelve-month median CPI inflation, last 6 months:\n")
print(tail(out[, c("date", "actual_12", "fit_bpea_12", "fit_full_12")], 6), row.names = FALSE)
