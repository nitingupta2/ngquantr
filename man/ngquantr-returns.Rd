\name{ngquantr_returns}
\alias{ngquantr_returns}
\alias{EPSILON}
\alias{performance_annualized_return}
\alias{performance_annualized_sd}
\alias{performance_annualized_semidev}
\alias{performance_cumulative_return_from_worst_drawdown}
\alias{analysis_date_range}
\alias{performance_data_list}
\alias{performance_metrics}
\alias{performance_recent_returns}
\alias{returns_monthly}
\alias{returns_weekly}
\alias{returns_calendar}
\alias{returns_cumulative_log}
\alias{returns_rolling_annualized_vec}
\alias{returns_rolling_annualized}
\alias{recession_intervals}
\alias{correlation_reorder_matrix}
\alias{performance_correlations_verbose}
\alias{performance_correlations}
\alias{performance_drawdowns}
\alias{performance_latest}
\title{Return Aggregation, Performance, Drawdown, and Correlation Helpers}
\description{
Functions for turning daily return data into monthly/weekly/calendar summaries,
computing common performance metrics, estimating drawdowns, and preparing
correlation summaries.
}
\details{
Most functions expect a data frame or tibble with a \code{Date} column followed
by numeric return columns. Daily returns are generally arithmetic returns. The
helpers use monthly compounding where appropriate and preserve missing values
when all observations in a period are missing.
}
\section{Return Aggregation}{
\describe{
  \item{\code{returns_monthly()}}{Compound daily returns to month-end returns.}
  \item{\code{returns_weekly()}}{Compound daily returns to weekly returns.}
  \item{\code{returns_calendar()}}{Create a calendar-year return table.}
  \item{\code{returns_cumulative_log()}}{Convert returns into cumulative log-return paths.}
}
}
\section{Performance and Risk}{
\describe{
  \item{\code{performance_annualized_return()}}{Annualize a return vector.}
  \item{\code{performance_annualized_sd()}}{Annualize volatility.}
  \item{\code{performance_annualized_semidev()}}{Annualize downside semideviation.}
  \item{\code{performance_metrics()}}{Compute return, volatility, Sharpe, drawdown, recovery, and related metrics.}
  \item{\code{performance_latest()}}{Build a compact recent-performance table across several lookback windows.}
  \item{\code{performance_drawdowns()}}{Return top drawdowns for one series.}
}
}
\section{Correlation and Rolling Returns}{
\describe{
  \item{\code{returns_rolling_annualized()}}{Compute rolling annualized returns for each series.}
  \item{\code{performance_correlations_verbose()}}{Return correlation test estimates and confidence intervals by lookback window.}
  \item{\code{performance_correlations()}}{Return a wide matrix of correlation estimates.}
  \item{\code{correlation_reorder_matrix()}}{Order a correlation matrix by hierarchical clustering.}
}
}
\examples{
\dontrun{
monthly <- returns_monthly(daily_returns)
performance_latest(daily_returns, lPastYears = list("ALL", 10, 5, 1))
performance_correlations(monthly, lPastYears = list("ALL", 5, 1), strategyName = "SPY")
}
}
\seealso{
\code{\link{ngquantr_plots}}, \code{\link{ngquantr_strategies}}
}
