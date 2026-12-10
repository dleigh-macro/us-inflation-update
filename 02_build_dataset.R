# =============================================================================
# 02_build_dataset.R -- build the monthly dataset used by the figures
#
# Output: data/data_monthly.csv and data/data_monthly.dta (a Stata copy).
#
# Variables
#   CPI     headline CPI inflation, monthly annualized rate (percent)
#   Median  median CPI inflation, monthly annualized rate (percent)
#   pe      long-term (10-year-ahead) CPI inflation expectations, SPF (percent)
#   vu      ratio of job vacancies to unemployed persons (V/U)
#   energy  energy CPI inflation, monthly annualized (percent)
#   allcars weighted average of auto-related CPI inflation, monthly annualized
#   unfilled_orders  Philadelphia Fed manufacturing unfilled orders (50 = no change)
# =============================================================================

source("setup.R")

# ---- Headline CPI -----------------------------------------------------------
# Monthly annualized rate: 100*((P_t/P_{t-1})^12 - 1).
cpi <- read_fred("CPIAUCSL")
cpi$CPI <- 100 * ((cpi$CPIAUCSL / c(NA, head(cpi$CPIAUCSL, -1)))^12 - 1)

# October 2025 has no CPI (BLS closure during the government shutdown).
# For a single missing month, the following month gets the annualized
# two-month change and the missing month is set equal to it.
for (i in which(is.na(cpi$CPIAUCSL))) {
  if (i > 1 && i < nrow(cpi) && !is.na(cpi$CPIAUCSL[i - 1]) && !is.na(cpi$CPIAUCSL[i + 1])) {
    cpi$CPI[i + 1] <- 100 * ((cpi$CPIAUCSL[i + 1] / cpi$CPIAUCSL[i - 1])^6 - 1)
    cpi$CPI[i]     <- cpi$CPI[i + 1]
  }
}

# ---- Median CPI (Cleveland Fed) --------------------------------------------
# The file gives the monthly change as a fraction; annualize by compounding.
med <- read.csv(file.path(raw_dir, "cleveland_median_cpi.csv"))
med <- data.frame(date   = as.Date(trimws(med[[1]]), format = "%m/%d/%Y"),
                  Median = 100 * ((1 + med[[2]])^12 - 1))

# ---- Long-term inflation expectations (SPF) ---------------------------------
# As in Ball, Leigh, and Mishra (2022):
#   - 1991Q4 onward: median 10-year-ahead CPI inflation forecast from the SPF;
#   - 1979Q4-1991Q1: Blue Chip semiannual survey (as compiled by the
#     Philadelphia Fed), with interpolation between surveys.
# Each quarterly value is assigned to the middle month of the quarter, months
# in between are linearly interpolated, and the last value is carried forward
# to the end of the sample.
mid_quarter <- function(year, quarter) as.Date(sprintf("%d-%02d-01", as.integer(year), 3L * as.integer(quarter) - 1L))

spf <- read_excel(file.path(raw_dir, "spf_inflation.xlsx"), na = "#N/A")
spf <- data.frame(date = mid_quarter(spf$YEAR, spf$QUARTER),
                  spf10 = suppressWarnings(as.numeric(spf$INFCPI10YR)))
spf <- spf[!is.na(spf$spf10), ]

other <- as.data.frame(read_excel(file.path(raw_dir, "spf_additional_cpie10.xlsx")))
other <- data.frame(date = mid_quarter(substr(other[[1]], 1, 4), substr(other[[1]], 6, 6)),
                    spf10 = suppressWarnings(as.numeric(other$`Blue Chip`)))
other <- other[!is.na(other$spf10) & other$date < min(spf$date), ]

spf <- rbind(other, spf)   # column spf10 = quarterly 10-year CPI expectations

# ---- Vacancies and unemployment ---------------------------------------------
# From December 2000: JOLTS job openings / number of unemployed (both thousands).
# Before December 2000: Barnichon (2010) vacancy rate (percent of labor force)
# divided by the unemployment rate (percent of labor force).
jolts <- read_fred("JTSJOL")
unemp <- read_fred("UNEMPLOY")
unrate <- read_fred("UNRATE")

hwi <- read.csv(file.path(raw_dir, "barnichon_hwi.csv"), skip = 7)   # header row: year, V_hwi, V/LF
hwi <- hwi[!is.na(hwi[[1]]), ]
hwi <- data.frame(date = as.Date(sprintf("%d-%02d-01", floor(hwi[[1]] + 1e-6),
                                         round((hwi[[1]] - floor(hwi[[1]] + 1e-6)) * 12) + 1)),
                  vrate_barnichon = hwi[[3]])

# ---- Merge into one monthly data frame --------------------------------------
dm <- data.frame(date = seq(as.Date("1948-01-01"),
                            max(cpi$date, med$date, jolts$date, unemp$date), by = "month"))
dm <- merge(dm, cpi[, c("date", "CPIAUCSL", "CPI")], all.x = TRUE)
dm <- merge(dm, med, all.x = TRUE)
dm <- merge(dm, jolts, all.x = TRUE)
dm <- merge(dm, unemp, all.x = TRUE)
dm <- merge(dm, unrate, all.x = TRUE)
dm <- merge(dm, hwi, all.x = TRUE)
dm <- merge(dm, spf, all.x = TRUE)
dm <- dm[order(dm$date), ]

# Number unemployed is also missing for October 2025 (shutdown): use the
# average of the two adjacent months.
for (i in which(is.na(dm$UNEMPLOY))) {
  if (i > 1 && i < nrow(dm) && !is.na(dm$UNEMPLOY[i - 1]) && !is.na(dm$UNEMPLOY[i + 1]))
    dm$UNEMPLOY[i] <- (dm$UNEMPLOY[i - 1] + dm$UNEMPLOY[i + 1]) / 2
}

# Expectations: interpolate between mid-quarter months, then carry forward.
q <- !is.na(dm$spf10)
dm$pe <- approx(as.numeric(dm$date[q]), dm$spf10[q], xout = as.numeric(dm$date), rule = 1)$y
last_q <- max(dm$date[q])
dm$pe[dm$date > last_q] <- dm$spf10[dm$date == last_q]

# V/U
jolts_start <- as.Date("2000-12-01")
dm$vu <- ifelse(dm$date >= jolts_start, dm$JTSJOL / dm$UNEMPLOY, dm$vrate_barnichon / dm$UNRATE)

# ---- Energy, auto prices, unfilled orders -----------------------------------
# Monthly annualized inflation rate of a price index.
annualized <- function(p) 100 * ((p / c(NA, head(p, -1)))^12 - 1)

# Fill months missing because of the October 2025 shutdown by linear
# interpolation of the price index.
fill_gaps <- function(p) {
  ok <- !is.na(p)
  inside <- seq_along(p) > min(which(ok)) & seq_along(p) < max(which(ok))
  p[!ok & inside] <- approx(which(ok), p[ok], xout = which(!ok & inside))$y
  p
}

# Energy: CPI-U energy index (SA).
dm <- merge(dm, read_fred("CPIENGSL"), all.x = TRUE)
dm <- dm[order(dm$date), ]
dm$energy <- annualized(fill_gaps(dm$CPIENGSL))

# Auto prices: weighted average of inflation in new vehicles, used cars and
# trucks, car and truck rental, and motor vehicle insurance. Weights are the
# items' CPI-U relative importance in December of the previous year (BLS),
# rescaled to sum to one.
auto <- read.csv(file.path(raw_dir, "bls_auto_cpi.csv"))
auto$date <- as.Date(auto$date)
items <- c("new_vehicles", "used_cars_trucks", "car_truck_rental", "motor_vehicle_insurance")
for (v in items) auto[[v]] <- annualized(fill_gaps(auto[[v]]))
w <- read.csv(file.path(data_dir, "inputs", "cpi_relative_importance_autos.csv"))
w <- w[order(w$december_of), ]
# Row for December of the previous year (or the latest December available,
# until BLS publishes the next table and a row is added to the CSV file).
row <- findInterval(as.integer(format(auto$date, "%Y")) - 1, w$december_of)
row[row == 0] <- NA
w <- w[row, items]
auto$allcars <- rowSums(as.matrix(auto[, items]) * as.matrix(w)) / rowSums(w)
dm <- merge(dm, auto[, c("date", "allcars")], all.x = TRUE)

# Unfilled orders: Philadelphia Fed Manufacturing Business Outlook Survey,
# current unfilled orders. Its diffusion index (percent reporting increases
# minus percent reporting decreases) is converted to a scale on which 50 means
# no change: 50 + diffusion index / 2.
phil <- read_fred("UOCDFSA066MSFRBPHI")
phil$unfilled_orders <- 50 + phil$UOCDFSA066MSFRBPHI / 2
dm <- merge(dm, phil[, c("date", "unfilled_orders")], all.x = TRUE)
dm <- dm[order(dm$date), ]

# ---- Save -------------------------------------------------------------------
keep <- c("date", "CPI", "Median", "pe", "vu", "energy", "allcars", "unfilled_orders",
          "CPIAUCSL", "JTSJOL", "UNEMPLOY", "UNRATE", "vrate_barnichon", "spf10")
# Keep only the months needed for the results (from data_start in setup.R).
# Earlier survey values are still used above to interpolate expectations.
dm <- dm[dm$date >= data_start, keep]
write.csv(dm, file.path(data_dir, "data_monthly.csv"), row.names = FALSE, na = "")

# Stata copy: t = Stata monthly date (0 = 1960m1).
dta <- dm
dta$t <- as.integer((as.integer(format(dta$date, "%Y")) - 1960) * 12 + as.integer(format(dta$date, "%m")) - 1)
attr(dta$t, "format.stata") <- "%tm"
dta <- dta[, c("t", setdiff(keep, "date"))]
write_dta(dta, file.path(data_dir, "data_monthly.dta"))

cat("Saved data/data_monthly.csv and data/data_monthly.dta\n")
cat("Last available month:\n")
for (v in c("CPI", "Median", "pe", "vu", "energy", "allcars", "unfilled_orders"))
  cat(sprintf("  %-17s %s\n", v, format(max(dm$date[!is.na(dm[[v]])]), "%Y-%m")))
