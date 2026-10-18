# ngquantr

`ngquantr` is a personal quantitative research package that combines reusable market-data helpers, SQL Server read/write utilities, return analytics, strategy simulations, and financial plots. It builds on its sibling package [`nglib`](https://github.com/nitingupta2/nglib), which provides the ggplot2 themes, color scales, exploratory data analysis (EDA) plots, and small data helpers.

The package is organized around a few common workflows:

1. Read market data from the local `MarketData` SQL Server database.
2. Download or derive security returns where needed.
3. Simulate tactical allocation strategies and inspect their weights/returns.
4. Write strategy returns, weights, and index series back to the database.
5. Visualize performance, drawdowns, correlations, and portfolio weights (and, through `nglib`, exploratory data summaries).

## Installation

`ngquantr` depends on `nglib`. Install it first from GitHub or a local clone, then install `ngquantr` from the package directory:

```r
remotes::install_github("nitingupta2/nglib")   # or install.packages("../nglib", repos = NULL, type = "source")
install.packages(".", repos = NULL, type = "source")
library(ngquantr)
```

## Interactive Use

`ngquantr` is designed for interactive quantitative research. Loading it attaches the common downstream workflow packages used by the package, including `nglib`, `tidyverse`, `tidyquant`, `dplyr`, `tidyr`, `purrr`, `magrittr`, `ggplot2`, `highcharter`, `scales`, `lubridate`, `timetk`, `rvest`, `glue`, `rlang`, `kableExtra`, and (through `nglib`) `ggridges`.

That means common pipelines such as `%>%`, `full_join()`, `pivot_longer()`, `map()`, `ggplot()`, and `tq_get()` are available after `library(ngquantr)`. The tradeoff is a busier search path: some functions such as `filter()` and `lag()` are masked by data-analysis packages, and package startup can be slower. For this repo, the interactive workflow benefit is intentional.

Because `nglib` is attached, its themes (`theme_quant()`, `set_theme_quant()`, `theme_poster()`), scales (`scale_color_quant()`, `scale_fill_quant()`, ...), palettes (`get_palettes()`, `plot_colors()`), EDA plots (`eda_plot_*()`, `plot_correlations_gg()`), and data helpers (`find_mode()`, `%notin%`, `change_na_to()`, `significant_digits()`, `pct_diff_lagging()`, ...) are available after `library(ngquantr)`. See `?nglib` for the full list.

## Database Setup

Database helpers read market data from SQL Server and return analysis-ready data frames for returns, universes, strategy weights, and related datasets.

The write helpers use a `tempTbl` staging table and existing stored procedures such as `usp_MergeEquitiesData`, `usp_UpdateStrategiesReturns`, and `usp_MergeFuturesData`. These stored procedures are part of the database contract and are not created by the package.

## Yahoo Download Behavior

Historical stock price helpers intentionally fetch Yahoo price history one security at a time. If you pass multiple symbols to `market_get_ohlc_returns()`, `market_get_daily_returns()`, or `market_get_capital_gains()`, the package loops sequentially rather than batching symbols.

```r
prices <- market_get_ohlc_returns(c("SPY", "AGG"))
returns <- market_get_daily_returns("SPY")
```

Symbols containing `/` are special-cased and read from `EquitiesData` instead of Yahoo.

## Common Workflows

Read and plot benchmark data:

```r
returns <- db_read_benchmark_returns(c("SP500TR", "R2000TR", "ACWX"))
plot_performance_hc(returns)
performance_latest(returns, lPastYears = list("ALL", 10, 5, 1))
```

Simulate a strategy:

```r
sim <- strategy_daa(
    backtestStartDate = "2004-01-01",
    backtestEndDate = Sys.Date()
)

plot_performance_hc(sim$dfPortfolio)
plot_portfolio_weights_hc(sim$dfWeights)
```

Update database tables after reviewing a simulation:

```r
strategy_write_results(sim, strategyID = "Keller", univID = "DAA", weightMethod = "EQW")
strategy_write_index_vami(sim, univID = "DAA")
```

## Developer Onboarding

New contributors should start with the local interactive guide at [`docs/onboarding_guide.html`](docs/onboarding_guide.html). It includes a repo map, workflow diagrams, common change paths, and clickable source previews.

## API Guide and Function Map

A proposed package architecture and function-name map is available at [`docs/api-guide.html`](docs/api-guide.html). The guide keeps DB writes tied to the existing stored procedures and documents the special write rules that must be preserved.

## Help Topics

After loading the package, useful entry points are:

```r
?ngquantr
?ngquantr_db
?ngquantr_returns
?ngquantr_strategies
?ngquantr_plots
?ngquantr_utilities
```

The grouped help pages document the public function families and point out database and data-source assumptions.
