# The Rise and Retreat of US Inflation: An Update — monthly-updated figures

Laurence Ball, Daniel Leigh, and Prachi Mishra

Why did US inflation rise over 2021-22 and what explains its evolution since then? Ball, Leigh, and
Mishra (2022), writing near the inflation peak, explained the rise with a framework in which
inflation depends on three factors: long-term expectations; the tightness of the labor market as
measured by the vacancy-to-unemployment (V/U) ratio; and large changes in relative prices in
particular industries such as energy and autos. Our updated results posted here show how the
same framework explains developments since our earlier work.

**Read more:** [VoxEU column](https://cepr.org/voxeu/columns/rise-and-retreat-us-inflation-update) ·
[NBER Working Paper 33806](https://www.nber.org/papers/w33806)

> *The views expressed here are those of the authors and do not necessarily represent those
> of the IMF, its Management and Executive Board, or IMF policy.*

**Latest data: November 2026** · [All four figures as one PDF](output/figures_A-D.pdf)

These four figures from the paper are updated each month when new CPI data are
released. Each figure's data can be downloaded as a CSV file.

| Figure | Title | Data |
|---|---|---|
| **A** | CPI Inflation: Headline, Core, and Headline Inflation Shocks | [CSV](output/figureA_data.csv) |
| **B** | Accounting for the Rise and Retreat of Headline Inflation | [CSV](output/figureB_data.csv) |
| **C** | Predictions for Median CPI Inflation Since the Pandemic: Comparison Across Sample Periods | [CSV](output/figureC_data.csv) |
| **D** | Decomposition of Headline Inflation Shocks | [CSV](output/figureD_data.csv) |

![Figure A](output/figureA.png)

![Figure B](output/figureB.png)

![Figure C](output/figureC.png)

![Figure D](output/figureD.png)

## Reproduce the figures

All the inputs are publicly available. The R code reproduces every figure, and the
regression estimates behind them, from scratch. With R 4.1 or later:

```r
install.packages(c("readxl", "haven", "ggplot2", "jsonlite", "qpdf"))
```

Then, from the repository's main folder, run `Rscript 00_run_all.R`. Rerun it after each CPI release to
extend the figures. Data sources, how the series are built, and how each figure is
estimated are described in [docs/methodology.md](docs/methodology.md).

## Citation

Ball, Laurence, Daniel Leigh, and Prachi Mishra. "The Rise and Retreat of US
Inflation: An Update." Figures updated monthly at
https://github.com/dleigh-macro/us-inflation-update.

The code is released under the MIT License (see [LICENSE](LICENSE)). The data remain
subject to their providers' terms.
