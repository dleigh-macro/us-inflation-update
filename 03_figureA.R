# =============================================================================
# 03_figureA.R -- Figure A. CPI Inflation: Headline, Core, and Headline
#                 Inflation Shocks
#
# Headline inflation (black line) = core inflation (median CPI, blue area)
# + headline-inflation shock (headline minus core, red area).
# Left panel: monthly annualized rates. Right panel: twelve-month rates.
# =============================================================================

source("setup.R")
dm <- load_data()

# Twelve-month rates
dm$CPI_12    <- twelve_month_rate(dm$CPI)
dm$Median_12 <- twelve_month_rate(dm$Median)

d <- dm[dm$date >= chart_start, ]
latest <- max(d$date)

# One panel, drawn in three layers: (1) red from 0 to headline, (2) red from
# the shock to core, (3) blue from 0 to core on top. The red that remains
# visible is the headline shock: above core when positive, below zero when
# negative.
panelA <- function(headline, core, title, ybreaks, show_legend) {
  p <- data.frame(date = d$date, H = d[[headline]], C = d[[core]])
  p$S <- p$H - p$C
  ggplot(p, aes(date)) +
    geom_ribbon(aes(ymin = 0, ymax = H, fill = "shock")) +
    geom_ribbon(aes(ymin = S, ymax = C, fill = "shock")) +
    geom_ribbon(aes(ymin = 0, ymax = C, fill = "core")) +
    geom_vline(xintercept = bpea_end, colour = "black", linewidth = 0.4) +
    geom_line(aes(y = H, colour = "Headline"), linewidth = 0.6) +
    scale_fill_manual(NULL, values = c(shock = "#FF3333", core = "#3399FF"),
                      breaks = c("shock", "core"),
                      labels = c("Headline-inflation shocks", "Core inflation")) +
    scale_colour_manual(NULL, values = c(Headline = "black")) +
    guides(colour = guide_legend(order = 1), fill = guide_legend(order = 2),
           x = guide_axis(minor.ticks = TRUE)) +
    scale_y_continuous(breaks = ybreaks) +
    coord_cartesian(ylim = range(ybreaks)) +
    scale_x_monthly(chart_start, latest) +
    labs(title = title, x = NULL, y = NULL) +
    theme_blm() +
    theme(legend.position = if (show_legend) "inside" else "none")
}

left  <- panelA("CPI", "Median", "Monthly annualized inflation", seq(-10, 20, 5), TRUE)
right <- panelA("CPI_12", "Median_12", "Twelve-month inflation", seq(-5, 10, 5), FALSE)
note <- paste0(
  "Sources: US Bureau of Labor Statistics (CPI-U, all items, seasonally adjusted; FRED series CPIAUCSL); ",
  "Federal Reserve Bank of Cleveland (median CPI); authors' calculations. ",
  "Note: Headline inflation is CPI-U inflation. Core inflation is the weighted median CPI inflation rate ",
  "from the Federal Reserve Bank of Cleveland. Headline-inflation shocks are headline minus core inflation. ",
  "Left panel: monthly inflation at an annualized rate; right panel: twelve-month inflation. ",
  "The October 2025 CPI was not published because of the federal government shutdown; the annualized ",
  "two-month change to November 2025 is used for both months. Vertical line indicates September 2022, ",
  "the end of the sample in Ball, Leigh, and Mishra (2022, Brookings Papers on Economic Activity). ",
  "Sample endpoint is ", month_name(latest), ".")
title <- title_lines(paste0("Figure A. CPI Inflation: Headline, Core, and Headline Inflation Shocks, 2020–",
                            format(latest, "%Y")), "percent")
save_two_panels(left, right, "figureA", note = note, title = title)

# Chart data
out <- data.frame(date = format(d$date, "%Y-%m"),
                  headline_monthly = d$CPI, core_monthly = d$Median, shock_monthly = d$CPI - d$Median,
                  headline_12m = d$CPI_12, core_12m = d$Median_12, shock_12m = d$CPI_12 - d$Median_12)
out[-1] <- round(out[-1], 3)
write.csv(out, file.path(output_dir, "figureA_data.csv"), row.names = FALSE)

# Numbers for the text: last 13 months of twelve-month rates
cat("\nTwelve-month inflation, last 13 months:\n")
print(tail(data.frame(date = out$date, headline = round(out$headline_12m, 2),
                      core = round(out$core_12m, 2), shock = round(out$shock_12m, 2)), 13), row.names = FALSE)
