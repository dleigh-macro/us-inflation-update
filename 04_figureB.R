# =============================================================================
# 04_figureB.R -- Figure B. Accounting for the Rise and Retreat of Headline
#                 Inflation
#
# Headline inflation = core inflation + headline shock, and core inflation is
# split with the Phillips curve estimated for January 1985 to the latest month
# (the full-sample estimates in Table 1):
#   Expectations = pe (long-term SPF inflation expectations)
#   V/U          = constant + cubic in the 12-month average of V/U
#   Passthrough  = cubic in the 12-month average of headline shocks
#   Residual     = core inflation gap minus the fitted value
#   Headline shock = CPI minus median CPI inflation
# Twelve-month panel: the mean of the inflation gap over
# the estimation sample is moved from the V/U term to the residual, and each
# component is converted to a twelve-month rate by compounding.
# =============================================================================

source("setup.R")
dm <- add_phillips_vars(load_data())
latest <- max(dm$date)

fit <- lm(phillips_curve, data = dm[dm$date >= est_start & dm$date <= latest, ])
b <- coef(fit)

# ---- Components (monthly annualized) ----------------------------------------
dm$Headline     <- dm$CPI
dm$Shock        <- dm$CPI - dm$Median
dm$Expectations <- dm$pe
dm$Slack        <- b["(Intercept)"] + b["x"] * dm$x + b["x2"] * dm$x2 + b["x3"] * dm$x3
dm$Passthrough  <- b["h"] * dm$h + b["h2"] * dm$h2 + b["h3"] * dm$h3
dm$Residual     <- dm$y - predict(fit, newdata = dm)

# ---- Components (twelve-month) ----------------------------------------------
mean_gap <- mean(model.frame(fit)$y)
m12 <- dm
m12$Slack    <- dm$Slack - mean_gap
m12$Residual <- dm$y - dm$Passthrough - m12$Slack
for (v in c("Expectations", "Slack", "Passthrough", "Residual", "Headline", "Shock"))
  m12[[v]] <- twelve_month_rate(m12[[v]])

# ---- Chart ------------------------------------------------------------------
parts <- c("Expectations", "Slack", "Passthrough", "Residual", "Shock")
stack_bars <- function(d) {
  pos <- cbind(Expectations = d$Expectations,
               sapply(parts[-1], function(p) pmax(d[[p]], 0)))
  neg <- sapply(c("Residual", "Passthrough", "Slack", "Shock"), function(p) pmin(d[[p]], 0))
  one_side <- function(v) {
    top <- t(apply(v, 1, cumsum)); bot <- top - v
    do.call(rbind, lapply(colnames(v), function(p)
      data.frame(date = d$date, part = p, ymin = bot[, p], ymax = top[, p])))
  }
  out <- rbind(one_side(pos), one_side(neg))
  out[!is.na(out$ymax) & out$ymin != out$ymax, ]
}

labels  <- c(Shock = "Headline shock", Passthrough = "Passthrough", Expectations = "Expectations",
             Slack = "V/U", Residual = "Residual")
fills   <- c(Expectations = "#3399FF", Slack = "#FF3333", Passthrough = "#F5D21F",
             Residual = "white", Shock = "#C4C4C4")
outline <- c(Expectations = NA, Slack = NA, Passthrough = NA, Residual = "#BFCAD6", Shock = NA)
legend_order <- c("Shock", "Passthrough", "Expectations", "Slack", "Residual")

panelB <- function(d, title, ybreaks, show_legend) {
  d <- d[d$date >= chart_start, ]
  bars <- stack_bars(d)
  ggplot() +
    geom_rect(data = bars, aes(xmin = bar_left(date), xmax = bar_right(date), ymin = ymin, ymax = ymax,
                               fill = part), colour = outline[bars$part], linewidth = 0.2) +
    geom_vline(xintercept = bpea_end, colour = "black", linewidth = 0.4) +
    geom_line(data = d, aes(date, Headline, colour = "Headline"), linewidth = 0.6) +
    scale_fill_manual(NULL, values = fills, labels = labels, breaks = legend_order) +
    scale_colour_manual(NULL, values = c(Headline = "black")) +
    guides(colour = guide_legend(order = 1),
           fill = guide_legend(order = 2, override.aes = list(colour = outline[legend_order])),
           x = guide_axis(minor.ticks = TRUE)) +
    scale_y_continuous(breaks = ybreaks) +
    coord_cartesian(ylim = range(ybreaks)) +
    scale_x_monthly(chart_start, latest) +
    labs(title = title, x = NULL, y = NULL) +
    theme_blm() +
    theme(legend.position = if (show_legend) "inside" else "none",
          legend.position.inside = c(0.98, 0.98), legend.justification = c(1, 1))
}

note <- paste0(
  "Sources: US Bureau of Labor Statistics (CPI-U; JOLTS job openings; number unemployed; via FRED); ",
  "Federal Reserve Bank of Cleveland (median CPI); Federal Reserve Bank of Philadelphia (Survey of ",
  "Professional Forecasters); Barnichon (2010); authors' calculations. ",
  "Note: Headline CPI inflation (black line) is the sum of core (median CPI) inflation and the headline ",
  "shock (headline minus core inflation). Core inflation is decomposed with the Phillips curve ",
  "core - expectations = a + cubic in V/U + cubic in H + residual, where V/U and H are 12-month averages of ",
  "the vacancy-unemployment ratio and the headline shock, estimated by OLS on monthly data for January ",
  "1985-", month_name(latest), ". \"Expectations\" denotes the contribution of long-term inflation ",
  "expectations (SPF median 10-year-ahead CPI inflation forecast). \"V/U\" denotes the contribution of the ",
  "ratio of job openings to unemployed (constant plus V/U terms; before December 2000, Barnichon's ",
  "vacancy rate divided by the unemployment rate). \"Passthrough\" denotes pass-through of headline shocks ",
  "to core inflation (H terms). \"Residual\" is core inflation not explained by the equation. In the right ",
  "panel, components are compounded to twelve-month rates and the sample-mean inflation gap is moved from ",
  "\"V/U\" to \"Residual\". Vertical line indicates September 2022. Sample endpoint is ", month_name(latest),
  ".")
title <- title_lines("Figure B. Accounting for the Rise and Retreat of Headline Inflation", "percentage points")

save_two_panels(panelB(dm,  "Monthly annualized inflation", seq(-10, 15, 5), TRUE),
                panelB(m12, "Twelve-month inflation",       seq(-5, 10, 5),  FALSE),
                "figureB", note = note, title = title)

# ---- Chart data and numbers for the text ------------------------------------
comp <- c("Headline", "Shock", "Expectations", "Slack", "Passthrough", "Residual")
sel <- dm$date >= chart_start
out <- data.frame(date = format(dm$date[sel], "%Y-%m"),
                  round(setNames(dm[sel, comp], paste0(comp, "_monthly")), 3),
                  round(setNames(m12[sel, comp], paste0(comp, "_12m")), 3))
write.csv(out, file.path(output_dir, "figureB_data.csv"), row.names = FALSE)

cat("\nTwelve-month components, selected months:\n")
pick <- format(m12$date, "%Y-%m") %in% c("2020-01", "2022-06", "2023-02", "2025-02", "2026-07", format(latest, "%Y-%m"))
print(data.frame(date = format(m12$date[pick], "%Y-%m"), round(m12[pick, comp], 2)), row.names = FALSE)
