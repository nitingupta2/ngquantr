\name{ngquantr_strategies}
\alias{ngquantr_strategies}
\alias{rebalance_endpoints}
\alias{strategy_config}
\alias{portfolio_returns}
\alias{portfolio_weights_from_strategies}
\alias{coalesce_by_column}
\alias{portfolio_returns_from_strategies}
\alias{portfolio_weights_at_rebalance}
\alias{strategy_write_results}
\alias{strategy_write_index_vami}
\alias{strategy_weighted_returns}
\alias{strategy_moving_average_of_returns}
\alias{strategy_risk_parity_weights}
\alias{strategy_mvo_risky_weights}
\alias{regression_coefficient_r2}
\alias{strategy_mom_dual_scores}
\alias{strategy_fip_scores}
\alias{strategy_equal_weights}
\alias{strategy_60_40}
\alias{strategy_moving_average_momentum}
\alias{strategy_btc}
\alias{strategy_nifty_tr}
\alias{strategy_threeway}
\alias{strategy_gtaa_5}
\alias{strategy_gtaa_13}
\alias{strategy_daa}
\alias{strategy_vaa}
\alias{strategy_paa}
\alias{strategy_qsf}
\alias{strategy_gem}
\alias{strategy_adm}
\alias{strategy_kda}
\alias{strategy_aaa}
\alias{strategy_mvo}
\alias{strategy_mom_dual}
\alias{strategy_fip}
\alias{strategy_ff10}
\alias{strategy_uis}
\title{Strategy Simulation and Portfolio Construction Helpers}
\description{
Functions for building rebalance schedules, preparing simulation inputs, running
tactical allocation strategies, calculating portfolio returns and weights, and
writing reviewed results back to the database.
}
\details{
Simulation functions generally return a list with at least:
\describe{
  \item{\code{dfPortfolio}}{A date-indexed portfolio return tibble.}
  \item{\code{dfWeights}}{Signal date, rebalance date, security ID, and weight rows.}
  \item{\code{lParam}}{Some strategies also include the parameter list used during simulation.}
}

Strategy helpers read security data through \code{db_read_equity_returns()} and
risk-free data through \code{db_read_risk_free_rates()}. The DB-backed workflow
means the caller should verify database coverage for each input ticker before
running long simulations.
}
\section{Simulation Families}{
\describe{
  \item{Equal/static allocation}{\code{strategy_equal_weights()}, \code{strategy_60_40()}.}
  \item{Moving-average momentum}{\code{strategy_moving_average_momentum()}, \code{strategy_btc()}, \code{strategy_nifty_tr()}, \code{strategy_threeway()}, \code{strategy_gtaa_5()}, \code{strategy_gtaa_13()}.}
  \item{Ranking and defensive allocation}{\code{strategy_daa()}, \code{strategy_vaa()}, \code{strategy_paa()}, \code{strategy_qsf()}, \code{strategy_gem()}, \code{strategy_adm()}, \code{strategy_kda()}, \code{strategy_aaa()}.}
  \item{Sector strategies}{\code{strategy_mom_dual()}, \code{strategy_fip()}, \code{strategy_ff10()}.}
  \item{Optimization and UIS}{\code{strategy_mvo()}, \code{strategy_uis()}.}
}
}
\section{Post-Simulation Helpers}{
\describe{
  \item{\code{portfolio_returns()}}{Calculate portfolio returns from xts returns and weights.}
  \item{\code{portfolio_weights_from_strategies()}}{Combine stored strategy weights, with optional leverage through mapped 2x ETFs or margin.}
  \item{\code{portfolio_returns_from_strategies()}}{Read stored strategy weights and compute portfolio returns.}
  \item{\code{strategy_write_results()}}{Write simulation returns and weights to the database.}
  \item{\code{strategy_write_index_vami()}}{Convert strategy returns to a VAMI/index series and write it to raw index data.}
}
}
\examples{
\dontrun{
sim <- strategy_daa(
    backtestStartDate = "2004-01-01",
    backtestEndDate = Sys.Date()
)

plot_performance_hc(sim$dfPortfolio)
plot_portfolio_weights_hc(sim$dfWeights)

strategy_write_results(sim, strategyID = "Keller", univID = "DAA", weightMethod = "EQW")
}
}
\seealso{
\code{\link{ngquantr_db}}, \code{\link{ngquantr_returns}}, \code{\link{ngquantr_plots}}
}
