\name{ngquantr_plots}
\alias{ngquantr_plots}
\alias{plot_performance_gg}
\alias{plot_add_recessions_gg}
\alias{plot_rolling_excess_returns_gg}
\alias{plot_portfolio_weights_gg}
\alias{plot_yearly_rankings_gg}
\alias{plot_yearly_rankings_hc}
\alias{plot_portfolio_weights_hc}
\alias{plot_correlations_hc}
\alias{plot_correlation_confidence_intervals_hc}
\alias{plot_rolling_excess_returns_hc}
\alias{hc_tooltip_sorted}
\alias{hc_tooltip_sorted_table}
\alias{plot_lines_hc}
\alias{plot_returns_hc}
\alias{plot_performance_hc}
\alias{plot_add_recessions_hc}
\title{Financial and Interactive Plotting Helpers}
\description{
Plot helpers for financial return analysis, portfolio weights, correlations,
and yearly rankings. Static plots use \pkg{ggplot2}; interactive plots use
\pkg{highcharter}.

Exploratory data analysis plots (\code{eda_plot_*()}), the static correlation
heat map \code{plot_correlations_gg()}, and the ggplot2 themes, palettes and
color scales used here come from \pkg{nglib}, which is attached with
\pkg{ngquantr}.
}
\details{
Financial plotting helpers generally expect a \code{Date} column followed by
numeric return, weight, or indicator columns. Recession overlays expect a data
frame with matching monthly/daily dates and a recession flag.
}
\section{Financial Charts}{
\describe{
  \item{\code{plot_performance_gg()}}{Static cumulative-return and drawdown chart.}
  \item{\code{plot_performance_hc()}}{Interactive cumulative-return and drawdown chart.}
  \item{\code{plot_returns_hc()}}{Interactive growth-of-100 chart.}
  \item{\code{plot_portfolio_weights_gg()}}{Static stacked portfolio weights.}
  \item{\code{plot_portfolio_weights_hc()}}{Interactive stacked portfolio weights.}
  \item{\code{plot_rolling_excess_returns_gg()}}{Static rolling excess-return bar chart.}
  \item{\code{plot_rolling_excess_returns_hc()}}{Interactive rolling excess-return chart.}
  \item{\code{plot_yearly_rankings_gg()}}{Static yearly return ranking heat map.}
  \item{\code{plot_yearly_rankings_hc()}}{Interactive yearly return ranking heat map.}
  \item{\code{plot_correlations_hc()}}{Interactive clustered correlation heat map.}
}
}
\examples{
\dontrun{
plot_performance_hc(returns)
plot_portfolio_weights_hc(sim$dfWeights)
plot_correlations_gg(returns_monthly(returns))
}
}
\seealso{
\code{\link[nglib:nglib-package]{nglib}}, \code{\link{ngquantr_returns}}
}
