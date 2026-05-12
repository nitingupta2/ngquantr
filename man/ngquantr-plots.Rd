\name{ngquantr_plots}
\alias{ngquantr_plots}
\alias{plot_performance_gg}
\alias{plot_add_recessions_gg}
\alias{plot_rolling_excess_returns_gg}
\alias{plot_portfolio_weights_gg}
\alias{plot_yearly_rankings_gg}
\alias{plot_correlations_gg}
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
\alias{eda_plot_histograms}
\alias{eda_plot_column}
\alias{eda_plot_missing_counts}
\alias{eda_plot_missing_values}
\alias{eda_plot_normal_qq}
\alias{eda_plot_scatter}
\alias{eda_plot_box}
\alias{eda_plot_bar}
\alias{eda_plot_density}
\alias{eda_plot_stacked_bar}
\alias{eda_plot_scatter_cat}
\alias{eda_plot_scatter_cat_facets}
\alias{eda_plot_heatmap}
\alias{eda_plot_correlation_matrix}
\title{Financial, Interactive, and Exploratory Plotting Helpers}
\description{
Plot helpers for financial return analysis, portfolio weights, correlations,
yearly rankings, and exploratory data analysis. Static plots use \pkg{ggplot2};
interactive plots use \pkg{highcharter}.
}
\details{
Financial plotting helpers generally expect a \code{Date} column followed by
numeric return, weight, or indicator columns. Recession overlays expect a data
frame with matching monthly/daily dates and a recession flag.

EDA helpers accept a data frame plus column names as character strings. They are
intended for quick inspection of missingness, distributions, categorical splits,
scatter plots, and heat maps.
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
  \item{\code{plot_correlations_gg()}}{Static clustered correlation heat map.}
  \item{\code{plot_correlations_hc()}}{Interactive clustered correlation heat map.}
}
}
\section{EDA Charts}{
\describe{
  \item{\code{eda_plot_histograms()}}{Histogram or density facets for numeric variables.}
  \item{\code{eda_plot_missing_counts()}}{Column chart of missing-value counts.}
  \item{\code{eda_plot_missing_values()}}{Visual missingness map using \pkg{visdat}.}
  \item{\code{eda_plot_column()}, \code{eda_plot_bar()}, \code{eda_plot_box()}, \code{eda_plot_density()}}{Categorical summaries against counts or numeric variables.}
  \item{\code{eda_plot_scatter()}, \code{eda_plot_scatter_cat()}, \code{eda_plot_scatter_cat_facets()}}{Numeric scatter plots with optional categorical splits.}
  \item{\code{eda_plot_heatmap()}}{Categorical-categorical heat map of a numeric median.}
  \item{\code{eda_plot_correlation_matrix()}}{Convenience wrapper around the financial correlation plot for EDA data.}
}
}
\examples{
\dontrun{
plot_performance_hc(returns)
plot_portfolio_weights_hc(sim$dfWeights)
eda_plot_histograms(mtcars, c("mpg", "wt", "disp"))
eda_plot_scatter(mtcars, vFeaturesNum = c("wt", "disp"), feature_y = "mpg")
}
}
\seealso{
\code{\link{theme_quant}}, \code{\link{scale_color_quant}}, \code{\link{ngquantr_returns}}
}
