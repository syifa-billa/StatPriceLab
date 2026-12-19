# StatPriceLab

An R package for exploratory analysis of daily food prices.

StatPriceLab provides ten functions for exploring daily food price data, such as missing data, price changes, volatility, anomalies, and data coverage. The functions were applied to food price data of East Java from the National Strategic Food Price Information Center (PIHPS) of Bank Indonesia. Function names, output column names, and category labels are in Indonesian to follow PIHPS terminology.

## Installation

```r
# install.packages("remotes")
remotes::install_github("syifa-billa/StatPriceLab")
```

## Data format

Each function accepts a data frame whose first column contains dates and whose other columns contain commodity prices. The data used in the article (PIHPS East Java, 1 January 2020 to 31 August 2026) are in `JAWA_TIMUR_FINAL.xlsx`.

```r
library(StatPriceLab)
library(readxl)

data <- read_excel("JAWA_TIMUR_FINAL.xlsx", sheet = 1)
hasil_gap <- pangan_gap(data)
```

## Functions

| Function | Purpose |
|---|---|
| `pangan_gap()` | Summary of invalid data per commodity |
| `pangan_change()` | Nominal and percentage price changes |
| `pangan_volatility()` | Volatility and volatility category |
| `pangan_anomali()` | Flags price jumps and drops using z-scores |
| `pangan_momentum()` | Price direction compared with h rows earlier |
| `pangan_indeks()` | Price index relative to a base date |
| `pangan_sync()` | Synchrony of price change direction on each date |
| `pangan_disparitas()` | Lowest and highest price over the period |
| `pangan_gap_duration()` | Each episode of invalid data |
| `pangan_coverage()` | Percentage of valid commodities on each date |

## Authors

Syifa' Salsabilla (maintainer) and Fadhlul Mubarak, UIN Sulthan Thaha Saifuddin Jambi.

## License

GPL-3
