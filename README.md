# psfplus

psfplus forecasts time series that repeat in cycles, such as hourly electricity load that repeats every day. It is built on the PSF package (version 0.5 on CRAN) by Bokde, Asencio-Cortés and Martínez-Álvarez, which implements the Pattern Sequence Based Forecasting algorithm. Like PSF, it is licensed under GPL (>= 2).

psfplus makes PSF work on series with missing values, chooses the window size on the last 28 cycles instead of only the last one, and adds prediction intervals, calendar information and a function that evaluates the forecasts.

The repository also contains the version history of PSF from its CRAN mirror (github.com/cran/PSF). The first six commits are the PSF versions 0.1 to 0.5, and the later ones are the changes of psfplus.

## Installation

From GitHub, with the remotes package:

```r
install.packages("remotes")
remotes::install_github("ouulcanakca/psfplus")
```

From a local copy of the repository, the package file is built first and then installed. `devtools::build()` is run in the package folder and writes the file to the parent folder:

```r
devtools::build()
install.packages("../psfplus_0.0.0.9000.tar.gz", repos = NULL, type = "source")
```

The package has no compiled code, so Rtools is not needed on Windows. With `repos = NULL` the dependencies are not installed, so the data.table package must be installed first. The cluster package comes with R.

To check the package, run the lines below in the package folder. On Windows, devtools may look for Rtools before building the package. The first line skips that check, which this package does not need:

```r
options(buildtools.check = function(action) TRUE)
devtools::check()
```

## Changes from PSF 0.5

| Input | PSF 0.5 | psfplus |
|---|---|---|
| `nottem` with its 5th value set to `NA` | Error: "more cluster centers than distinct data points" | The model is built. `na_action = "drop"` removes the cycle with the missing value and `"interpolate"` fills it by linear interpolation. Both give a warning |
| 30 values, `cycle = 12` | The last 6 values, that is the newest data, are cut | The first 6 values, that is the oldest data, are cut |
| Data frame with two columns, hour and consumption | The two columns are stacked into one series, without a warning | The column chosen with `value_col` is used. If it is not given, the last numeric column is used with a warning |
| `ts` with frequency 12 and `cycle = 24` | The cycle is taken as 12 and the given value is ignored | The cycle is 24 |
| Measuring the forecasts on past days | No function | `evaluate()` |

The same examples run with both packages are in `karsilastirma/ozet.md` (in Turkish), produced by `karsilastirma/onceki_sonraki.R`.

## New features

| Feature | How it works | Argument or function |
|---|---|---|
| Window size (W) | With each candidate W, the last test cycles are forecast one by one from the data before them, and the W with the smallest mean absolute error is chosen. There are 28 test cycles by default and never more than half of the series. PSF 0.5 looked only at the last cycle, which is `w_test_days = 1` | `psf(w_test_days = 28)`, errors in `p$w_errors` |
| Prediction intervals | Quantiles of the neighbors, the cycles that followed the matched pattern, at each position such as each hour. With fewer than 5 neighbors, the quantiles of the errors on the last test cycles are added to the forecast | `predict(level = c(80, 95), min_neighbors = 5)` |
| Calendar information | Each day is a weekday, Saturday, Sunday or holiday. Only the neighbors of the same type as the forecast day enter the average. If there is no such neighbor, all of them are used | `psf(dates = , holidays = )`, `day_type()`, `tr_holidays` |
| Evaluation | The last cycles are forecast one by one from the data before them. RMSE, MAPE, comparison with a naive forecast and coverage of the prediction intervals | `evaluate()` |

`tr_holidays` holds the national and religious public holidays of Türkiye from 2016 to 2026. The eves of the religious holidays and of Republic Day are holidays only in the afternoon and are marked with `half_day = TRUE`. The data is prepared by `data-raw/tr_holidays.R`.

## Usage

The examples use `nottem`, the monthly mean temperatures in Nottingham from 1920 to 1939. `p$w_errors` shows the error of each W on the last 10 years, and the second `predict()` adds 80% and 95% prediction intervals to the forecast:

```r
library(psfplus)
p <- psf(nottem)
p$w_errors
predict(p, n.ahead = 12)
predict(p, n.ahead = 12, level = c(80, 95))
plot(p, predict(p, n.ahead = 12, level = c(80, 95)))
```

`evaluate()` forecasts the last 3 cycles, which are 3 years for `nottem`, and computes RMSE, MAPE and the coverage of the intervals. Here the naive forecast repeats the previous year:

```r
evaluate(nottem, test_days = 3, naive_lag = 1)
```

The next example uses the hourly load of Türkiye with calendar information. In this data `yuk` is the load and `tarih` is the date. The `data-raw/` folder is not part of the installed package, so this example is run in the folder of a local copy of the repository:

```r
epias <- readRDS("data-raw/temiz/epias_yuk.rds")
p_tr <- psf(epias$yuk, cycle = 24, dates = epias$tarih, holidays = tr_holidays$date)
predict(p_tr, n.ahead = 24, level = c(80, 95))
evaluate(epias$yuk, cycle = 24, dates = epias$tarih, holidays = tr_holidays$date)
```

## Using psfplus together with PSF

The function names are the same as in PSF, but the model built by psfplus has the class "psfplus" and the one built by PSF has the class "psf". R chooses the `predict()` and `plot()` method from the class of the model, so each model works with the methods of its own package even when both packages are loaded. When both are attached with `library()`, `psf()` calls the function of the package attached last, so the package name is written before it:

```r
library(PSF)
library(psfplus)
m1 <- PSF::psf(nottem)
m2 <- psfplus::psf(nottem)
predict(m1, n.ahead = 12)
predict(m2, n.ahead = 12, level = 80)
```

Here `m1` has the class "psf" and is forecast by the method of PSF. `m2` has the class "psfplus" and is forecast by the method of psfplus, with prediction intervals.

## Data

The scripts in `data-raw/` prepare the data, check that every day is complete and save the result in `data-raw/temiz/`. They are run in the package folder.

| Script | Data | Output |
|---|---|---|
| `data-raw/vic_elec.R` | Victoria, Australia, every half hour, 2012 to 2014 (`tsibbledata::vic_elec`) | `vic_elec_yuk.rds`, 1,095 days |
| `data-raw/taylor.R` | England and Wales, every half hour, June to August 2000 (`forecast::taylor`) | `taylor_yuk.rds`, 84 days |
| `data-raw/epias.R` | Türkiye, hourly consumption and the EPİAŞ Load Estimation Plan, 1 January 2016 to 12 October 2026 | `epias_yuk.rds`, 3,938 days |
| `data-raw/tr_holidays.R` | Public holidays of Türkiye, 2016 to 2026 | Package data `data/tr_holidays.rda`, 184 days |

The data of Türkiye comes from the EPİAŞ Transparency Platform and is prepared in two steps. `data-raw/epias_indir.R` downloads the raw data and saves it to `data-raw/epias_ham.rds`. The service needs a login, so the script asks for the user name and password in the console and does not save them anywhere. `data-raw/epias.R` cleans the raw data, and if the raw file is missing it runs the download script first. To update the data:

```r
source("data-raw/epias_indir.R")
source("data-raw/epias.R")
```

## Comparison

`karsilastirma/sonuclar.R` tests the last 28 days of each data set. It compares PSF 0.5, psfplus without and with calendar information, a naive forecast that repeats the same day of the previous week and, for Türkiye, the EPİAŞ Load Estimation Plan. K and W are chosen with the days before the test period, and each test day is forecast from all the days before it. The result of PSF 0.5 can change from run to run, so the average of ten runs is used. The script takes about 15 minutes and installs PSF if it is not installed.

```r
source("karsilastirma/sonuclar.R")
```

MAPE (%):

| Method | Türkiye | Victoria | England and Wales |
|---|---|---|---|
| PSF 0.5 | 4.48 | 7.86 | 4.45 |
| psfplus without calendar | 4.18 | 8.10 | 2.68 |
| psfplus with calendar | 3.80 | 6.31 | 2.68 |
| Naive | 3.77 | 8.87 | 2.15 |
| EPİAŞ plan | 1.88 | | |

RMSE and the coverage of the prediction intervals are in `karsilastirma/sonuclar.md` (in Turkish). The Results section of the article reads the CSV files that the script saves.

## Article

The article that describes the package is written with rjtools in `makale/psfplus.Rmd`, and its references are in `makale/RJreferences.bib`. The built article is `makale/psfplus.pdf`, with an HTML version in `makale/psfplus.html`. Building it again needs pandoc, and TinyTeX for the PDF:

```r
source("makale/derle.R")
```

## Reference

Bokde, N., Asencio-Cortés, G., Martínez-Álvarez, F. and Kulat, K. (2017). PSF: Introduction to R Package for Pattern Sequence Based Forecasting Algorithm. The R Journal, 9(1), 324-333. https://doi.org/10.32614/RJ-2017-021
