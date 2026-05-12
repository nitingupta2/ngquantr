\name{ngquantr_market_data}
\alias{ngquantr_market_data}
\alias{market_get_risk_free_returns}
\alias{is_mutual_or_index_fund}
\alias{market_get_capital_gains}
\alias{market_get_ohlc_returns}
\alias{market_get_daily_returns}
\alias{market_snapshot}
\alias{snapshot_field}
\alias{snapshot_trade_time}
\title{Market Data Download and Quote Helpers}
\description{
Helpers for downloading or formatting market data from external sources and for
normalizing downloaded data into ngquantr return workflows.
}
\details{
\code{market_get_risk_free_returns()} downloads FRED-style economic data through
\pkg{tidyquant} and converts annualized rates to daily/monthly return series.

\code{market_get_ohlc_returns()}, \code{market_get_daily_returns()}, and
\code{market_get_capital_gains()} are Yahoo-oriented helpers. They intentionally process
multiple symbols sequentially rather than batching requests. This keeps free API
usage conservative. Symbols containing \code{/} are treated as local database
securities and read from \code{EquitiesData} instead of Yahoo.

\code{market_snapshot()} formats current quote fields from \pkg{quantmod} for quick
inspection tables.
}
\section{Functions}{
\describe{
  \item{\code{market_get_ohlc_returns()}}{Return Yahoo OHLC, adjusted price, and return data for one or more symbols.}
  \item{\code{market_get_daily_returns()}}{Return daily arithmetic and log returns, optionally merging a prior symbol history.}
  \item{\code{market_get_capital_gains()}}{Scrape capital-gain events from Yahoo Finance.}
  \item{\code{market_get_risk_free_returns()}}{Download risk-free economic data and aggregate it to monthly returns.}
  \item{\code{market_snapshot()}}{Build a formatted quote snapshot table.}
  \item{\code{is_mutual_or_index_fund()}}{Identify symbols that look like mutual or index funds by ticker shape.}
}
}
\examples{
\dontrun{
spy <- market_get_daily_returns("SPY")
prices <- market_get_ohlc_returns(c("SPY", "AGG"))  # sequential requests
rf <- market_get_risk_free_returns("DTB3")
quotes <- market_snapshot(c("SPY", "AGG", "GLD"))
}
}
\seealso{
\code{\link{ngquantr_db}}, \code{\link{ngquantr_returns}}
}
