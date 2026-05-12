\name{ngquantr_db}
\alias{ngquantr_db}
\alias{db_connection_string}
\alias{db_read_test_data}
\alias{db_read_benchmark_returns}
\alias{db_read_equity_returns}
\alias{db_read_query}
\alias{db_read_leveraged_etfs}
\alias{db_read_capital_gains}
\alias{db_read_equity_universe}
\alias{db_read_strategy_equity_universes}
\alias{db_read_index_raw}
\alias{db_read_index_returns}
\alias{db_read_futures}
\alias{db_read_futures_universe}
\alias{db_read_fx_rates}
\alias{db_read_risk_free_rates}
\alias{db_read_strategy_returns}
\alias{db_read_strategy_weights}
\alias{db_write_strategy_returns}
\alias{db_write_strategy_weights}
\alias{db_write_benchmark_returns}
\alias{db_write_equity_prices}
\alias{db_write_risk_free_rates}
\alias{db_write_fx_rates}
\alias{db_write_index_raw}
\alias{db_write_capital_gains}
\alias{db_write_futures}
\title{Database Read and Write Helpers}
\description{
Functions for reading from and writing to the private SQL Server \code{MarketData}
database. The helpers return tibbles or data frames arranged for return analysis,
strategy simulation, and downstream plotting.
}
\details{
\strong{Connection contract.} \code{db_connection_string()} builds an
RODBC SQL Server connection string for \code{PREDATOR\\SQLEXPRESS} and database
\code{MarketData}. The SQL Server password is read with
\code{keyring::key_get("SQL Server", username = "nitin")}.

\strong{Read helpers.} The \code{db_read_*} functions convert database rows into
analysis-ready formats. Equity, benchmark, index, risk-free, and FX readers pivot
security IDs into columns where appropriate. Universe readers call stored
procedures that live in the database.

\strong{Write helpers.} The \code{db_write_*} functions coerce columns to the
expected database shape, save rows into the staging table \code{tempTbl}, and
call existing merge/update stored procedures. They preserve the special cases
for strategies, futures, capital gains, risk-free rates, FX rates, and raw index
values.
}
\section{Common Read Functions}{
\describe{
  \item{\code{db_read_benchmark_returns()}}{Read monthly benchmark returns.}
  \item{\code{db_read_equity_returns()}}{Read daily equity returns, optionally keeping rows with missing values.}
  \item{\code{db_read_risk_free_rates()}}{Read daily risk-free or margin return series.}
  \item{\code{db_read_strategy_returns()}}{Read strategy returns for a set of strategy/universe/weight-method keys.}
  \item{\code{db_read_strategy_weights()}}{Read stored strategy weights.}
  \item{\code{db_read_strategy_equity_universes()}}{Read and combine equity universes for a strategy key table, adding the strategy identifier as \code{Model}.}
  \item{\code{db_read_index_returns()}}{Convert raw index values into returns.}
  \item{\code{db_read_query()}}{Run a custom SQL query and return the result.}
}
}
\section{Common Write Functions}{
\describe{
  \item{\code{db_write_equity_prices()}}{Merge equity price and return rows.}
  \item{\code{db_write_strategy_returns()}}{Update simulated strategy return rows.}
  \item{\code{db_write_strategy_weights()}}{Update simulated strategy weights.}
  \item{\code{db_write_index_raw()}}{Merge raw index values, often VAMI series derived from strategies.}
  \item{\code{db_write_futures()}}{Compute and merge futures contract return/index fields.}
}
}
\examples{
\dontrun{
returns <- db_read_equity_returns(c("SPY", "AGG"))
benchmarks <- db_read_benchmark_returns(c("SP500TR", "R2000TR"))
weights <- db_read_strategy_weights(data.frame("Keller", "DAA", "EQW"))
universes <- db_read_strategy_equity_universes(strategy_keys)

# Writes call database stored procedures after staging rows in tempTbl.
db_write_strategy_returns(strategy_returns)
}
}
\seealso{
\code{\link{ngquantr_strategies}}, \code{\link{ngquantr_market_data}}
}
