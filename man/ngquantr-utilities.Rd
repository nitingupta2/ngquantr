\name{ngquantr_utilities}
\alias{ngquantr_utilities}
\alias{plot_date_breaks}
\alias{symbols_risk_free}
\alias{symbols_futures}
\alias{rebalance_most_recent_date}
\alias{futures_business_dates}
\alias{replace_by_month_char}
\alias{hc_theme_quant}
\title{Date, Symbol, Futures, and Highcharter Theme Helpers}
\description{
Small helpers used across the package for date breaks, futures contract naming,
symbol lists, and the highcharter theme.

General data helpers such as \code{find_mode()}, \code{\%notin\%},
\code{change_na_to()}, \code{median_by_grouping()}, \code{significant_digits()},
\code{pct_diff_lagging()} and \code{nearest_multiple()}, and the ggplot2 themes,
palettes and color scales, come from \pkg{nglib}, which is attached with
\pkg{ngquantr}.
}
\section{Dates, Symbols, and Futures}{
\describe{
  \item{\code{plot_date_breaks()}}{Choose reasonable date-axis breaks from a date span.}
  \item{\code{symbols_risk_free()}}{Return known risk-free and cash-like security IDs.}
  \item{\code{symbols_futures()}}{Return futures symbols grouped by sector.}
  \item{\code{rebalance_most_recent_date()}}{Pick the most recent completed rebalance date.}
  \item{\code{futures_business_dates()}}{Create a simple weekday futures calendar.}
  \item{\code{replace_by_month_char()}}{Convert futures contract month digits to month-code letters.}
}
}
\section{Highcharter Theme}{
\describe{
  \item{\code{hc_theme_quant}}{Highcharter theme object used by ngquantr charts.}
}
}
\examples{
symbols_risk_free()
futures_business_dates("2024-12-30", "2025-01-03")
}
\seealso{
\code{\link[nglib:nglib-package]{nglib}}, \code{\link{ngquantr_plots}}
}
