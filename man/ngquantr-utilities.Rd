\name{ngquantr_utilities}
\alias{ngquantr_utilities}
\alias{find_mode}
\alias{find_most_common_value}
\alias{most_common_value_by_grouping}
\alias{median_by_grouping}
\alias{change_na_to}
\alias{change_na_to_most_common_value}
\alias{nearest_multiple}
\alias{plot_date_breaks}
\alias{symbols_risk_free}
\alias{symbols_futures}
\alias{rebalance_most_recent_date}
\alias{futures_business_dates}
\alias{significant_digits}
\alias{pct_diff_lagging}
\alias{pct_diff_leading}
\alias{replace_by_month_char}
\alias{plot_colors}
\alias{convert_mm_to_pts}
\alias{theme_poster}
\alias{set_theme_poster}
\alias{hc_theme_quant}
\title{Utility, Symbol, Palette, and Theme Helpers}
\description{
Small helpers used across the package for common vector operations, date breaks,
futures contract naming, symbol lists, color extraction, and plotting themes.
}
\section{Vector and Data Helpers}{
\describe{
  \item{\code{find_mode()}, \code{find_most_common_value()}}{Return the most common value in a vector.}
  \item{\code{most_common_value_by_grouping()}}{Summarize modal values by groups.}
  \item{\code{median_by_grouping()}}{Summarize medians by groups.}
  \item{\code{change_na_to()}, \code{change_na_to_most_common_value()}}{Replace missing values with a fixed or modal value.}
  \item{\code{pct_diff_lagging()}, \code{pct_diff_leading()}}{Compute lagging or leading percent differences.}
}
}
\section{Dates, Symbols, and Futures}{
\describe{
  \item{\code{plot_date_breaks()}}{Choose reasonable date-axis breaks from a date span.}
  \item{\code{symbols_risk_free()}}{Return known risk-free and cash-like security IDs.}
  \item{\code{symbols_futures()}}{Return futures symbols grouped by sector.}
  \item{\code{futures_business_dates()}}{Create a simple weekday futures calendar.}
  \item{\code{replace_by_month_char()}}{Convert futures contract month digits to month-code letters.}
}
}
\section{Plot Theme Utilities}{
\describe{
  \item{\code{plot_colors()}}{Return a vector of colors from an ngquantr palette.}
  \item{\code{convert_mm_to_pts()}}{Convert plot text units.}
  \item{\code{theme_poster()}, \code{set_theme_poster()}}{Poster-oriented ggplot2 theme and setter.}
  \item{\code{hc_theme_quant}}{Highcharter theme object used by ngquantr charts.}
}
}
\examples{
symbols_risk_free()
nearest_multiple(123, 25)
plot_colors("metro", n = 5)
}
\seealso{
\code{\link{get_palettes}}, \code{\link{theme_quant}}, \code{\link{ngquantr_plots}}
}
