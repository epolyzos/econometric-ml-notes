# Econometric Methods and Machine Learning for Finance and Economics: Data and Code

This repository accompanies the book *Econometric Methods and Machine Learning for Finance and Economics* by Efstathios Polyzos (World Scientific, Lecture Notes in Economic Policy, forthcoming). It provides the datasets used in the worked examples and the R code that produces the figures in the book. The R code for each chapter will be added as it is released.

## Contents

- `data/countries_dataset.csv`: annual macroeconomic panel
- `data/financial_timeseries.csv`: daily financial time series
- `figures/`: R code for every figure produced in R, one script per chapter
- `CITATION.cff`: citation metadata
- `LICENSE`: licence terms

## Loading the data in R

The examples in the book read the data directly from GitHub, so no local paths are needed:

```r
library(data.table)

base_url  <- "https://raw.githubusercontent.com/epolyzos/econometric-ml-notes/main/data/"
countries <- fread(paste0(base_url, "countries_dataset.csv"))
financial <- fread(paste0(base_url, "financial_timeseries.csv"))
```

## Reproducing the figures

The `figures` folder contains one script per chapter (`ch01_figures.R`, `ch02_figures.R` and so on) and a shared style file (`_book_theme.R`). Each script reads the data from this repository, so no local data files are needed. To reproduce the figures:

1. Download the `figures` folder and set it as the working directory in R (in RStudio: Session > Set Working Directory > To Source File Location).
2. Run the script for the chapter you need.

Each figure is written to a `Figures` subfolder as a PDF and a PNG. The scripts use `ggplot2` and `patchwork`, together with the packages used in the relevant chapter, such as `forecast`, `tidysynth`, `rdrobust`, `pROC`, `ISLR2`, `class`, `rpart.plot`, `xgboost`, `glmnet`, `BMS` and `ggthemes`. A chapter script that is run on its own downloads the style file from this repository if no local copy is present.

The code in the book produces the same results with default styling; the scripts here add the common style used in print. Schematic diagrams that do not depend on data are not included.

## Data dictionary

### countries_dataset.csv

Unbalanced annual panel of 70 advanced and emerging economies in Europe, the Americas, Asia, Oceania and Africa, 1970 to 2025. All series come from the World Bank World Development Indicators (WDI), so units are consistent across countries. Coverage varies by country and variable.

| Variable | Description | WDI code |
|----------|-------------|----------|
| `country_code` | ISO 3166-1 alpha-2 country code | |
| `country` | Country name | |
| `year` | Calendar year | |
| `nominal_gdp` | GDP at current prices, local currency units | NY.GDP.MKTP.CN |
| `real_gdp` | GDP at constant prices, local currency units | NY.GDP.MKTP.KN |
| `cpi` | Consumer price index, 2010 = 100 | FP.CPI.TOTL |
| `population` | Total population, persons | SP.POP.TOTL |

### financial_timeseries.csv

Daily data for four cryptocurrencies (BTC-USD, ETH-USD, SOL-USD, XRP-USD) and four US equities and ETFs (SPY, NVDA, PLTR, SNOW), from January 2018 to December 2025. Cryptocurrencies trade every calendar day and equities on US trading days only. Later listings (SOL-USD, PLTR, SNOW) start at their first available date. Prices and volumes are downloaded from Yahoo Finance using `tidyquant`.

| Variable | Description |
|----------|-------------|
| `symbol` | Ticker |
| `date` | Trading date |
| `open`, `high`, `low`, `close` | Daily prices in US dollars |
| `volume` | Daily trading volume |
| `adjusted` | Closing price adjusted for splits and dividends |
| `asset_class` | Crypto or Stock |
| `year`, `month`, `weekday` | Calendar variables derived from `date` |
| `log_price` | Natural logarithm of `adjusted` |
| `log_volume` | Natural logarithm of `volume` plus one |
| `return` | Daily log return, the first difference of `log_price` |
| `abs_return` | Absolute value of `return` |
| `vix` | CBOE Volatility Index close; missing on days when US markets are closed |
| `fomc_day` | 1 on scheduled FOMC policy announcement days, 0 otherwise |

## Licence

The datasets are released under the Creative Commons Attribution 4.0 International licence (CC BY 4.0); see [LICENSE](LICENSE). WDI data are published by the World Bank under CC BY 4.0. Market data remain subject to their providers' terms of use.

## Citation

If you use these data, please cite the book:

Polyzos, E. (forthcoming). *Econometric Methods and Machine Learning for Finance and Economics*. Lecture Notes in Economic Policy. World Scientific. Data available at https://github.com/epolyzos/econometric-ml-notes

## Contact

Efstathios Polyzos, Associate Professor of Finance, Zayed University, UAE
Efstathios.Polyzos@zu.ac.ae
