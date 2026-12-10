# Methodology and data

Details behind the monthly-updated figures in
[The Rise and Retreat of US Inflation: An Update](../README.md) by Laurence Ball, Daniel
Leigh, and Prachi Mishra.

## Scripts

Run `Rscript 00_run_all.R` from the repository root, or open `00_run_all.R` in RStudio
and click *Source*. It runs these scripts in order:

| Script | What it does | Output |
|---|---|---|
| `setup.R` | Settings (sample dates, latest month) and helper functions; every script loads it | — |
| `01_download_data.R` | Downloads the source data | `data/raw/` |
| `02_build_dataset.R` | Builds the monthly dataset | `data/data_monthly.csv`, `data/data_monthly.dta` |
| `03_figureA.R` | Figure A | `output/figureA.png`, `.pdf`, `figureA_data.csv` |
| `04_figureB.R` | Figure B | `output/figureB.png`, `.pdf`, `figureB_data.csv` |
| `05_figureC.R` | Figure C and Table 1 | `output/figureC.png`, `.pdf`, `figureC_data.csv`, `table1.csv` |
| `06_figureD.R` | Figure D and Table 2 | `output/figureD.png`, `.pdf`, `figureD_data.csv`, `table2.csv` |

The figures update automatically to the latest month for which both headline and median
CPI have been released.
Rerun `00_run_all.R` after each CPI release to extend them. To freeze a particular
vintage, set `latest_month` in `setup.R`, for example
`latest_month <- as.Date("2026-10-01")`. `data_monthly.dta` is a Stata copy of the dataset
(`t` is the Stata monthly date).

## Data sources

| Variable | Source |
|---|---|
| Headline CPI (`CPI`) | CPI-U, all items, seasonally adjusted (BLS, via FRED: `CPIAUCSL`) |
| Core inflation (`Median`) | Median CPI, Federal Reserve Bank of Cleveland (`mcpi_revised.csv`) |
| Expected inflation (`pe`) | Median 10-year-ahead CPI inflation forecast, Survey of Professional Forecasters, Federal Reserve Bank of Philadelphia (`INFCPI10YR`, from 1991Q4). Before then, Blue Chip survey (Philadelphia Fed, "Additional 10-Year-Ahead Inflation Forecasts") |
| Job openings (V) | JOLTS job openings (BLS, via FRED: `JTSJOL`), from December 2000 |
| Unemployed (U) | Number unemployed (BLS, via FRED: `UNEMPLOY`) |
| V/U before December 2000 | Vacancy rate from Barnichon (2010), "Building a Composite Help-Wanted Index", *Economics Letters* 109(3), divided by the unemployment rate (FRED: `UNRATE`) |
| Energy prices (`energy`) | CPI-U energy, seasonally adjusted (BLS, via FRED: `CPIENGSL`) |
| Auto prices (`allcars`) | CPI-U new vehicles, used cars and trucks, car and truck rental, motor vehicle insurance, seasonally adjusted (BLS public API: `CUSR0000SETA01`, `SETA02`, `SETA04`, `SETE`). Weights: BLS CPI-U relative importance in December of the previous year, stored in `data/inputs/cpi_relative_importance_autos.csv` |
| Unfilled orders (`unfilled_orders`) | Philadelphia Fed Manufacturing Business Outlook Survey, current unfilled orders, diffusion index, seasonally adjusted (FRED: `UOCDFSA066MSFRBPHI`). It is rescaled so that 50 means no change: 50 + diffusion index / 2. Figure D uses its 3-month average (months t-2 to t), a public measure in place of the IHS Markit backlogs of work used in Ball, Leigh, and Mishra (2025) |

BLS publishes the relative-importance table for each December in the following year
(https://www.bls.gov/cpi/tables/relative-importance/). Until a new row is added to
`cpi_relative_importance_autos.csv`, the code uses the latest December available.

## Construction

All rates are in percent. The dataset starts in January 1984, the first month needed for
the 12-month averages in the Phillips curve, whose estimation sample starts in January 1985.

- **CPI and Median.** Monthly inflation at annualized rates: `100*((P_t/P_{t-1})^12 - 1)`.
  Median CPI is given as a monthly change and is compounded to an annual rate.
  October 2025 has no CPI release because of the government shutdown. November 2025 is
  assigned the annualized two-month change, and October is set equal to it. The number
  unemployed for October 2025 is the average of September and November.
- **Expected inflation.** Each quarterly survey value is assigned to the middle month of
  its quarter. Months in between are linearly interpolated, and the last value is carried
  forward.
- **V/U.** From December 2000, JOLTS job openings divided by the number unemployed.
  Earlier months use Barnichon's vacancy rate divided by the unemployment rate.
- **Twelve-month rates.** The 12 monthly growth factors are compounded.

## Figures

- **Figure A** splits headline inflation (black line) into core inflation (median CPI,
  blue) and headline-inflation shocks (headline minus core, red). It covers January 2020
  to the latest month, as monthly annualized rates (left) and twelve-month rates (right).
  The vertical line marks September 2022.

- **Figure B** splits headline inflation into the headline shock and core inflation, and
  splits core inflation into contributions from expected inflation, V/U, pass-through of
  headline shocks, and a residual. It uses the Phillips curve estimated by OLS on
  monthly data for January 1985 to the latest month (the full-sample estimates in
  Table 1):

  `Median - pe = a + b1 x + b2 x^2 + b3 x^3 + c1 h + c2 h^2 + c3 h^3 + e`

  Here `x` is the 12-month average of V/U and `h` is the 12-month average of
  `CPI - Median`. The "V/U" contribution is the constant plus the cubic in V/U, and
  "Passthrough" is the cubic in the headline shock. The twelve-month panel moves the
  sample mean of the inflation gap from the V/U contribution to the residual, and
  converts each component to a twelve-month rate by compounding. If V/U for the latest
  month has not yet been published, it is set equal to the previous month.

- **Figure C** compares actual median CPI inflation with fitted values
  from the Phillips curve used in Figure B, estimated twice: for January 1985 to
  September 2022, and for January 1985 to the latest month. The fitted values plus `pe`
  are compared with actual inflation. Table 1 reports both estimates, with Newey–West
  standard errors (12 lags).

- **Figure D** splits the monthly headline-inflation shock (headline minus median CPI
  inflation, not annualized) into contributions from energy prices, auto prices,
  unfilled orders, and other factors. Energy and auto inflation are measured relative
  to median inflation. Unfilled orders enter as their 3-month average (months t-2 to t)
  relative to 50. The contributions are each factor's value times its coefficient from a
  regression estimated from January 2020 to the latest month. "Other" is the rest of the
  shock. Table 2 reports the same regression for January 2020–September 2022 and for the
  full sample, with Huber–White standard errors. Months missing because of the October
  2025 shutdown are filled by linear interpolation of the price indexes.
