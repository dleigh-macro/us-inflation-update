# =============================================================================
# 06_figureD.R -- Figure D. Decomposition of Headline Inflation Shocks
#                 (also the estimates in Table 2)
#
# Regression of the monthly headline-inflation shock (headline minus median
# CPI inflation, not annualized) on three factors, from January 2020:
#   energy   = energy CPI inflation minus median inflation (not annualized)
#   car      = auto-related CPI inflation minus median inflation (not annualized)
#   unfilled = 3-month average (months t-2 to t) of the unfilled orders index,
#              minus 50 (neutral level)
# Each factor's contribution is its coefficient times its value; "Other" is
# the rest of the shock (the constant plus the residual).
# Unfilled orders come from the Philadelphia Fed Manufacturing Business
# Outlook Survey (see 02_build_dataset.R). They stand in for the IHS
# Markit backlogs of work, which are not public; the 3-month average tracks
# backlogs more closely than the raw monthly index (correlation 0.63 vs 0.59,
# January 2020-July 2026) and gives a fit close to that in
# Ball, Leigh, and Mishra (2025).
# =============================================================================

source("setup.R")
dm <- load_data()
latest <- max(dm$date)

# ---- Variables --------------------------------------------------------------
# Relative inflation rates, then convert from annualized to monthly rates.
monthly <- function(x) 100 * ((1 + x / 100)^(1 / 12) - 1)
dm$z        <- monthly(dm$CPI - dm$Median)
dm$energy   <- monthly(dm$energy - dm$Median)
dm$car      <- monthly(dm$allcars - dm$Median)
dm <- dm[order(dm$date), ]
dm$unfilled <- as.numeric(stats::filter(dm$unfilled_orders, rep(1 / 3, 3), sides = 1)) - 50   # 3-month average

# ---- Table 2: regressions with Huber-White standard errors ------------------
shock_eq <- z ~ energy + car + unfilled
fit_bpea <- lm(shock_eq, data = dm[dm$date >= chart_start & dm$date <= bpea_end, ])
fit_full <- lm(shock_eq, data = dm[dm$date >= chart_start, ])

table2_column <- function(fit) {
  s <- summary(fit)
  c(rbind(coef(fit), robust_se(fit)), nobs(fit), s$r.squared, s$adj.r.squared)
}
terms <- c("Constant", "Energy price inflation", "Weighted average of car inflation rates",
           "Unfilled orders (3-month average)")
table2 <- data.frame(
  row = c(rbind(terms, paste0("  (s.e. ", terms, ")")), "Observations", "R2", "Adjusted R2"),
  sample_to_2022m9 = round(table2_column(fit_bpea), 3),
  full_sample      = round(table2_column(fit_full), 3))
names(table2)[3] <- paste0("sample_to_", format(latest, "%Y-%m"))
write.csv(table2, file.path(output_dir, "table2.csv"), row.names = FALSE)
cat("\nTable 2. Headline inflation shocks (Huber-White standard errors)\n")
print(table2, row.names = FALSE)

# ---- Contributions (full-sample estimates) ----------------------------------
b <- coef(fit_full)
d <- dm[dm$date >= chart_start & !is.na(dm$z), ]
d$Energy   <- b["energy"]   * d$energy
d$Auto     <- b["car"]      * d$car
d$Unfilled <- b["unfilled"] * d$unfilled
d$Other    <- d$z - d$Energy - d$Auto - d$Unfilled

# Stacked bars: positive parts stacked upward from zero and negative parts
# downward, in the order energy, auto, unfilled orders, other.
parts <- c("Energy", "Auto", "Unfilled", "Other")
bars <- do.call(rbind, lapply(c(1, -1), function(sgn) {
  vals <- sapply(parts, function(p) pmax(sgn * d[[p]], 0) * sgn)
  top  <- t(apply(vals, 1, cumsum))
  bot  <- top - vals
  do.call(rbind, lapply(seq_along(parts), function(j)
    data.frame(date = d$date, part = parts[j], ymin = bot[, j], ymax = top[, j])))
}))
bars <- bars[bars$ymin != bars$ymax & !is.na(bars$ymax), ]

labels  <- c(Energy = "Energy prices", Auto = "Auto prices",
             Unfilled = "Unfilled orders", Other = "Other")
colours <- c(Energy = "#FF3333", Auto = "#F5D21F", Unfilled = "#3333FF", Other = "#C4C4C4")

note <- paste0(
  "Sources: US Bureau of Labor Statistics (CPI-U and components, seasonally adjusted; via FRED and the BLS ",
  "public API); Federal Reserve Bank of Cleveland (median CPI); Federal Reserve Bank of Philadelphia ",
  "(Manufacturing Business Outlook Survey); authors' calculations. ",
  "Note: Headline-inflation shocks (black line) are headline CPI minus median CPI inflation, at monthly ",
  "(non-annualized) rates. Bars show each factor's contribution (coefficient times factor) from an OLS ",
  "regression of the shock on three factors, estimated for January 2020-", month_name(latest), ": energy ",
  "CPI inflation minus median inflation; auto-related CPI inflation minus median inflation (new vehicles, used ",
  "cars and trucks, car and truck rental, and motor vehicle insurance, weighted by CPI relative importance); ",
  "and unfilled orders (Philadelphia Fed survey, current unfilled orders diffusion index rescaled so that 50 = ",
  "no change; 3-month average of months t-2 to t, minus 50; a public measure used in place of IHS Markit backlogs ",
  "of work). \"Other\" is the constant plus the residual. Months affected by the October 2025 shutdown are ",
  "interpolated. Vertical line indicates September 2022. Sample endpoint is ", month_name(latest), ".")

g <- ggplot() +
  geom_rect(data = bars, aes(xmin = bar_left(date), xmax = bar_right(date), ymin = ymin, ymax = ymax,
                             fill = factor(part, levels = parts))) +
  geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.3) +
  geom_vline(xintercept = bpea_end, colour = "black", linewidth = 0.4) +
  geom_line(data = d, aes(date, z, colour = "shock"), linewidth = 0.7) +
  scale_fill_manual(NULL, values = colours, labels = labels, breaks = parts) +
  scale_colour_manual(NULL, values = c(shock = "black"), labels = "Headline-inflation shocks") +
  guides(colour = guide_legend(order = 1), fill = guide_legend(order = 2),
         x = guide_axis(minor.ticks = TRUE)) +
  scale_y_continuous(breaks = seq(-1, 1, 0.5)) +
  expand_limits(y = c(-1, 1)) +
  scale_x_monthly(chart_start, latest) +
  labs(x = NULL, y = NULL, caption = wrap_note(note, width_in = 7.5 - 0.25, fontsize = 8.5),
       title = "Figure D. Decomposition of Headline Inflation Shocks",
       subtitle = "(monthly non-annualized rate, percentage points)") +
  theme_blm() +
  theme(legend.position.inside = c(0.66, 0.98), legend.justification = c(0.5, 1),
        legend.text = element_text(size = 10),
        plot.title = element_text(face = "bold", size = 13, hjust = 0.5),
        plot.subtitle = element_text(size = 10.5, hjust = 0.5, margin = margin(b = 8)),
        plot.title.position = "plot",
        plot.caption = element_text(hjust = 0, size = 8.5, lineheight = 1.1),
        plot.caption.position = "plot")

for (ext in c("png", "pdf"))
  ggsave(file.path(output_dir, paste0("figureD.", ext)), g, width = 7.5, height = 7.4,
         dpi = 300, bg = "white")
cat("Saved", file.path(output_dir, "figureD.png/.pdf"), "\n")

out <- data.frame(date = format(d$date, "%Y-%m"),
                  round(d[, c("z", "Energy", "Auto", "Unfilled", "Other")], 4))
names(out) <- c("date", "headline_shock", "energy", "auto", "unfilled_orders_3m", "other")
write.csv(out, file.path(output_dir, "figureD_data.csv"), row.names = FALSE)
