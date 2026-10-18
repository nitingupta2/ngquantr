\name{ngquantr}
\alias{ngquantr}
\alias{ngquantr-package}
\docType{package}
\title{Quantitative Research Helpers, Strategy Models, and Plotting Tools}
\description{
\pkg{ngquantr} combines reusable tools for market-data access, return analysis,
strategy simulation, database updates, and financial plotting. Plotting themes,
color scales, exploratory data analysis plots, and small data helpers come from
\pkg{nglib}, which is attached with \pkg{ngquantr}.
}
\details{
The package is organized into several public help topics:
\itemize{
  \item \code{?ngquantr_db}: SQL Server read and write helpers.
  \item \code{?ngquantr_market_data}: Yahoo, FRED, quote, and symbol helpers.
  \item \code{?ngquantr_returns}: return aggregation, drawdowns, performance, and correlations.
  \item \code{?ngquantr_strategies}: tactical allocation and portfolio simulation helpers.
  \item \code{?ngquantr_plots}: ggplot2 and highcharter plotting helpers.
  \item \code{?ngquantr_utilities}: date, symbol, futures, and highcharter theme helpers.
  \item \code{?nglib}: themes, color scales, EDA plots, and data helpers.
}

\strong{Interactive use.} \pkg{ngquantr} is designed for interactive
quantitative research. Loading it attaches the common downstream workflow
packages used by the package, including \pkg{nglib},
\pkg{tidyverse}, \pkg{tidyquant}, \pkg{dplyr}, \pkg{tidyr}, \pkg{purrr},
\pkg{magrittr}, \pkg{ggplot2}, \pkg{highcharter}, \pkg{scales},
\pkg{lubridate}, \pkg{timetk}, \pkg{rvest}, \pkg{glue}, \pkg{rlang},
\pkg{kableExtra}, and (through \pkg{nglib}) \pkg{ggridges}. This keeps pipelines such as
\code{\%>\%}, \code{full_join()}, \code{pivot_longer()}, \code{map()},
\code{ggplot()}, and \code{tq_get()} available after \code{library(ngquantr)}.
The tradeoff is a busier search path, possible function masks, and slower
startup; for this repo, the interactive workflow benefit is intentional.
Database helpers assume a private SQL Server \code{MarketData} database and a
keyring credential for the SQL Server password. Write helpers stage data in
\code{tempTbl} and call existing database stored procedures.

Yahoo historical price downloads intentionally remain one-symbol-at-a-time to
avoid unnecessary pressure on free endpoints. Passing multiple symbols to the
Yahoo price helpers loops sequentially.
}
\examples{
\dontrun{
library(ngquantr)

returns <- db_read_benchmark_returns(c("SP500TR", "R2000TR", "ACWX"))
plot_performance_hc(returns)

sim <- strategy_daa(backtestStartDate = "2004-01-01")
plot_portfolio_weights_hc(sim$dfWeights)
}
}
\seealso{
\code{\link{ngquantr_db}}, \code{\link{ngquantr_market_data}},
\code{\link{ngquantr_returns}}, \code{\link{ngquantr_strategies}},
\code{\link{ngquantr_plots}}, \code{\link{ngquantr_utilities}},
\code{\link[nglib:nglib-package]{nglib}}
}
