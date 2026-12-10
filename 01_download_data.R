# =============================================================================
# 01_download_data.R -- download all source data from public websites
#
# Saves the files, unchanged, in data/raw/ and records the download date in
# data/raw/download_log.txt. Rerun to update the data to the latest release.
# =============================================================================

source("setup.R")

fred <- function(id) paste0("https://fred.stlouisfed.org/graph/fredgraph.csv?id=", id)

sources <- data.frame(
  file = c("cleveland_median_cpi.csv",
           "CPIAUCSL.csv", "JTSJOL.csv", "UNEMPLOY.csv", "UNRATE.csv",
           "spf_inflation.xlsx", "spf_additional_cpie10.xlsx",
           "barnichon_hwi.csv",
           "CPIENGSL.csv", "UOCDFSA066MSFRBPHI.csv"),
  url = c(
    # Median CPI, Federal Reserve Bank of Cleveland (revised seasonal factors)
    "https://www.clevelandfed.org/-/media/files/webcharts/mediancpi/mcpi_revised.csv",
    # FRED: CPI-U all items SA; JOLTS job openings; number unemployed; unemployment rate
    fred("CPIAUCSL"), fred("JTSJOL"), fred("UNEMPLOY"), fred("UNRATE"),
    # Survey of Professional Forecasters, Philadelphia Fed: historical inflation
    # forecasts, including 10-year-ahead CPI inflation (INFCPI10YR)
    "https://www.philadelphiafed.org/-/media/frbp/assets/surveys-and-data/survey-of-professional-forecasters/historical-data/inflation.xlsx",
    # Philadelphia Fed: 10-year CPI inflation forecasts from other surveys
    # (Blue Chip and Livingston), 1979Q4 onward -- Blue Chip is used before the SPF starts in 1991Q4
    "https://www.philadelphiafed.org/-/media/frbp/assets/surveys-and-data/survey-of-professional-forecasters/historical-data/additional-cpie10.xlsx",
    # Barnichon (2010) composite help-wanted index: vacancy rate 1951-2021
    # (Google Sheet linked from https://sites.google.com/site/regisbarnichon/research)
    "https://docs.google.com/spreadsheets/d/1fkMinSHkjTL99-bLZYFldQ8rHtgh8lxd/export?format=csv",
    # CPI-U energy index (SA)
    fred("CPIENGSL"),
    # Philadelphia Fed Manufacturing Business Outlook Survey, current
    # unfilled orders, diffusion index (SA)
    fred("UOCDFSA066MSFRBPHI")
  )
)

for (i in seq_len(nrow(sources))) {
  dest <- file.path(raw_dir, sources$file[i])
  download.file(sources$url[i], dest, mode = "wb", quiet = TRUE, method = "libcurl")
  cat(sprintf("Downloaded %-26s (%s KB)\n", sources$file[i], round(file.size(dest) / 1024)))
}

# ---- Auto-related CPI components (BLS public API) ---------------------------
# Seasonally adjusted CPI-U indexes for new vehicles, used cars and trucks,
# car and truck rental, and motor vehicle insurance. Not all of these are on
# FRED, so they come from the BLS API (no registration key needed; the API
# returns at most 10 years per request).
bls_series <- c(new_vehicles = "CUSR0000SETA01", used_cars_trucks = "CUSR0000SETA02",
                car_truck_rental = "CUSR0000SETA04", motor_vehicle_insurance = "CUSR0000SETE")
this_year <- as.integer(format(Sys.Date(), "%Y"))
auto <- do.call(rbind, lapply(names(bls_series), function(s) {
  url <- paste0("https://api.bls.gov/publicAPI/v2/timeseries/data/", bls_series[[s]],
                "?startyear=", this_year - 9, "&endyear=", this_year)
  bls <- jsonlite::fromJSON(url)
  if (bls$status != "REQUEST_SUCCEEDED") stop("BLS API request failed: ", paste(bls$message, collapse = " "))
  d <- bls$Results$series$data[[1]]
  d <- d[grepl("^M(0[1-9]|1[0-2])$", d$period), ]        # monthly observations only
  data.frame(date = as.Date(sprintf("%s-%s-01", d$year, substr(d$period, 2, 3))),
             series = s, value = suppressWarnings(as.numeric(d$value)))   # "-" (missing) -> NA
}))
auto <- reshape(auto, idvar = "date", timevar = "series", direction = "wide")
names(auto) <- sub("^value\\.", "", names(auto))
auto <- auto[order(auto$date), ]
write.csv(auto, file.path(raw_dir, "bls_auto_cpi.csv"), row.names = FALSE, na = "")
cat(sprintf("Downloaded %-26s (BLS API)\n", "bls_auto_cpi.csv"))

writeLines(c(paste("Downloaded on", format(Sys.Date())), "",
             paste(sources$file, sources$url, sep = "  <-  "),
             paste("bls_auto_cpi.csv  <-  BLS API, series", paste(bls_series, collapse = ", "))),
           file.path(raw_dir, "download_log.txt"))
