# =============================================================================
# setup.R -- settings and helper functions shared by all scripts
#
# Every script starts with source("setup.R"). Run the scripts with the
# working directory set to this "R" folder (00_run_all.R does this for you).
# =============================================================================

suppressPackageStartupMessages({
  library(readxl)   # read the Philadelphia Fed SPF Excel file
  library(haven)    # write a Stata copy of the dataset
  library(ggplot2)  # charts
})

# ---- Folders ----------------------------------------------------------------
raw_dir    <- "data/raw"   # downloaded source files (01_download_data.R)
data_dir   <- "data"       # constructed monthly dataset (02_build_dataset.R)
output_dir <- "output"     # figures, tables and chart data (03_, 04_)
for (d in c(raw_dir, data_dir, output_dir)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

# ---- Settings ---------------------------------------------------------------
# Last month used in the figures and the full-sample regression.
# NA (default) = update automatically to the latest month for which both headline
# CPI and median CPI have been released. Rerunning 00_run_all.R after a new CPI
# release therefore extends the figures by one month.
# To freeze a specific vintage instead, set e.g. latest_month <- as.Date("2026-10-01").
latest_month <- NA

# Last month of the sample in Ball, Leigh, and Mishra (2022, BPEA).
# Marked by the vertical line in the figures.
bpea_end <- as.Date("2022-09-01")

# First month of the Phillips curve estimation sample.
est_start <- as.Date("1985-01-01")

# First month saved in the dataset: the 12-month averages in the Phillips curve
# need the 11 months before est_start, so the data start in January 1984.
data_start <- as.Date("1984-01-01")

# First month shown in the figures.
chart_start <- as.Date("2020-01-01")

# ---- Helper functions -------------------------------------------------------

# Read a CSV downloaded from FRED: returns columns date and <id>.
read_fred <- function(id) {
  d <- read.csv(file.path(raw_dir, paste0(id, ".csv")), na.strings = c(".", "NA", ""))
  names(d) <- c("date", id)
  d$date <- as.Date(d$date)
  d
}

# Load the monthly dataset built by 02_build_dataset.R and keep months up to
# the latest month (see latest_month above).
load_data <- function() {
  dm <- read.csv(file.path(data_dir, "data_monthly.csv"))
  dm$date <- as.Date(dm$date)
  latest <- if (is.na(latest_month)) max(dm$date[!is.na(dm$CPI) & !is.na(dm$Median)]) else latest_month
  dm <- dm[dm$date <= latest, ]
  cat("Latest month:", format(latest, "%Y-%m"), "\n")
  dm
}

# Phillips curve, used in Figures B and C:
#   Median - pe = a + b1 x + b2 x^2 + b3 x^3 + c1 h + c2 h^2 + c3 h^3 + e
#   x = 12-month average of V/U; h = 12-month average of CPI - Median.
phillips_curve <- y ~ x + x2 + x3 + h + h2 + h3

# Add the Phillips curve variables to the monthly data. V/U for the latest
# month is often not yet published (JOLTS comes out with a lag): it is assumed
# unchanged from the previous month.
add_phillips_vars <- function(dm) {
  n <- nrow(dm)
  if (is.na(dm$vu[n]) && !is.na(dm$vu[n - 1])) {
    dm$vu[n] <- dm$vu[n - 1]
    cat("V/U for", format(dm$date[n], "%Y-%m"), "not yet available: set equal to previous month\n")
  }
  dm$y  <- dm$Median - dm$pe          # core inflation gap
  dm$x  <- ma12(dm$vu)                # V/U, 12-month average
  dm$h  <- ma12(dm$CPI - dm$Median)   # headline shock, 12-month average
  dm$x2 <- dm$x^2; dm$x3 <- dm$x^3
  dm$h2 <- dm$h^2; dm$h3 <- dm$h^3
  dm
}

# Twelve-month moving average of a monthly series (current month and the
# 11 previous months). Missing unless all 12 months are available.
ma12 <- function(x) as.numeric(stats::filter(x, rep(1 / 12, 12), sides = 1))

# Convert monthly annualized inflation rates (percent) into twelve-month
# inflation rates (percent) by compounding the 12 monthly growth factors.
twelve_month_rate <- function(x) {
  log_growth <- log(1 + x / 100) / 12
  100 * (exp(as.numeric(stats::filter(log_growth, rep(1, 12), sides = 1))) - 1)
}

# Newey-West standard errors for an lm() fit, as Stata's "newey ..., lag(L)":
# Bartlett weights 1 - l/(L+1) and the small-sample factor n/(n-k).
# Assumes the observations are consecutive months.
newey_west_se <- function(fit, lag = 12) {
  X <- model.matrix(fit)
  u <- X * residuals(fit)
  n <- nrow(X); k <- ncol(X)
  S <- crossprod(u)
  for (l in seq_len(lag)) {
    G <- crossprod(u[(l + 1):n, , drop = FALSE], u[1:(n - l), , drop = FALSE])
    S <- S + (1 - l / (lag + 1)) * (G + t(G))
  }
  B <- solve(crossprod(X))
  sqrt(diag(B %*% S %*% B) * n / (n - k))
}

# Huber-White (heteroskedasticity-robust) standard errors for an lm() fit, as
# Stata's "reg ..., r" (HC1: includes the small-sample factor n/(n-k)).
robust_se <- function(fit) {
  X <- model.matrix(fit)
  u <- X * residuals(fit)
  n <- nrow(X); k <- ncol(X)
  B <- solve(crossprod(X))
  sqrt(diag(B %*% crossprod(u) %*% B) * n / (n - k))
}

# Chart theme: white background, boxed panel, no gridlines, centred panel
# title, legend inside the top-left corner.
theme_blm <- function() {
  theme_classic(base_size = 12) +
    theme(panel.border = element_rect(fill = NA, colour = "black", linewidth = 0.5),
          axis.line = element_blank(),
          axis.text = element_text(colour = "black"),
          axis.text.y = element_text(angle = 90, hjust = 0.5),
          axis.ticks = element_line(colour = "black"),
          plot.title = element_text(hjust = 0.5, size = 12),
          legend.position = "inside",
          legend.position.inside = c(0.02, 0.98),
          legend.justification = c(0, 1),
          legend.background = element_blank(),
          legend.key = element_blank(),
          legend.key.height = unit(11, "pt"),
          legend.spacing.y = unit(0, "pt"),
          legend.margin = margin(0, 0, 0, 0),
          legend.text = element_text(size = 9),
          plot.margin = margin(6, 10, 6, 6))
}

# Left and right edges of monthly bars that fill the whole month, with no
# gaps between bars: each bar runs from halfway to the previous month to
# halfway to the next month.
# (Dates are the first day of each month.)
bar_left  <- function(date) date - as.numeric(date - as.Date(format(date - 1, "%Y-%m-01"))) / 2
bar_right <- function(date) date + as.numeric(as.Date(format(date + 31, "%Y-%m-01")) - date) / 2

# Date axis with a label every January and a minor tick every month.
scale_x_monthly <- function(from, to) {
  scale_x_date(breaks = seq(as.Date(format(from, "%Y-01-01")), to, by = "year"),
               minor_breaks = seq(from, to, by = "month"),
               date_labels = "%Y", expand = expansion(mult = 0.01))
}

# Wrap a source/note text so that it fills a given width (in inches) at a
# given font size: words are added to a line until the next one would not fit.
wrap_note <- function(text, width_in, fontsize) {
  grDevices::pdf(NULL); on.exit(grDevices::dev.off())
  inches <- function(s) grid::convertWidth(grid::grobWidth(grid::textGrob(
    s, gp = grid::gpar(fontsize = fontsize, fontfamily = "sans"))), "inches", valueOnly = TRUE)
  width_in <- 0.95 * width_in   # safety margin: font metrics differ slightly across devices
  lines <- character(0); cur <- ""
  for (w in strsplit(text, " ")[[1]]) {
    cand <- if (cur == "") w else paste(cur, w)
    if (cur != "" && inches(cand) > width_in) { lines <- c(lines, cur); cur <- w } else cur <- cand
  }
  paste(c(lines, cur), collapse = "\n")
}

# Name of a month for notes, e.g. "October 2026".
month_name <- function(date) format(date, "%B %Y")

# Figure title (bold) and units line, e.g.
#   Figure A. CPI Inflation: ...
#   (percent)
title_lines <- function(title, units) list(title = title, units = paste0("(", units, ")"))

# Save two ggplot panels side by side as PNG and PDF, with an optional title
# (from title_lines()) above and a source note underneath.
save_two_panels <- function(left, right, name, note = NULL, title = NULL, width = 10, height = 5.5) {
  note <- if (is.null(note)) NULL else wrap_note(note, width_in = width - 0.25, fontsize = 9)
  note_lines <- if (is.null(note)) 0 else length(strsplit(note, "\n")[[1]])
  title_h <- if (is.null(title)) 0 else if (!nzchar(title$units)) 0.4 else 0.6
  for (ext in c("png", "pdf")) {
    file <- file.path(output_dir, paste0(name, ".", ext))
    h <- height + title_h + 0.18 * note_lines
    if (ext == "png") png(file, width = width, height = h, units = "in", res = 300)
    else pdf(file, width = width, height = h)
    grid::grid.newpage()
    lay <- grid::grid.layout(3, 2, heights = grid::unit(c(title_h, 1, 0.18 * note_lines + 0.1),
                                                        c("inches", "null", "inches")))
    grid::pushViewport(grid::viewport(layout = lay))
    if (!is.null(title)) {
      vp_t <- grid::viewport(layout.pos.row = 1, layout.pos.col = 1:2)
      grid::grid.text(title$title, y = grid::unit(1, "npc") - grid::unit(0.12, "inches"), just = "top",
                      gp = grid::gpar(fontsize = 13, fontface = "bold"), vp = vp_t)
      if (nzchar(title$units))
        grid::grid.text(title$units, y = grid::unit(1, "npc") - grid::unit(0.37, "inches"), just = "top",
                        gp = grid::gpar(fontsize = 10.5), vp = vp_t)
    }
    print(left,  vp = grid::viewport(layout.pos.row = 2, layout.pos.col = 1))
    print(right, vp = grid::viewport(layout.pos.row = 2, layout.pos.col = 2))
    if (!is.null(note))
      grid::grid.text(note, x = grid::unit(0.1, "inches"), y = grid::unit(1, "npc") - grid::unit(0.02, "inches"),
                      just = c("left", "top"), gp = grid::gpar(fontsize = 9),
                      vp = grid::viewport(layout.pos.row = 3, layout.pos.col = 1:2))
    invisible(dev.off())
  }
  cat("Saved", file.path(output_dir, paste0(name, ".png/.pdf")), "\n")
}
