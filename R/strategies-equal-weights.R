strategy_equal_weights <- function(lParam,
                                          univID,
                                          transCostPercent = 0.2) {

  sprintf("Simulating Strategy EqualWts, Universe %s", univID) %>% print()

  backtestStartDate <- lParam$backtestStartDate
  backtestEndDate <- lParam$backtestEndDate

  rebFreq <- lParam$rebalanceFrequency
  maxLookBackMonths <- lParam$maxLookBackMonths
  dfLookBacks <- lParam$dfLookBacks

  vRiskFreeID <- lParam$vRiskFreeID

  # Invest in universe securities except Cash
  vInvestIDs <- lParam$vInvestIDs %>% setdiff(symbols_risk_free())

  dfReturnsAll <- lParam$dfReturnsAll
  xtReturnsAll <- lParam$xtReturnsAll
  xtCumReturnsAll <- lParam$xtCumReturnsAll

  vRebalanceEndPoints <- lParam$vRebalanceEndPoints
  vSignalDates <- lParam$vSignalDates

  # determine returns to universe of investments
  xtReturns <- tk_xts(dfReturnsAll %>% select(Date, one_of(vInvestIDs)), date_var = Date, silent = TRUE)

  # Set signals to 1, NA values exist
  xtSignals <- (xtReturns + EPSILON) > xtReturns
  xtSignals <- xtSignals * 1L
  xtSignals <- xtSignals[vRebalanceEndPoints,]

  # Set weights
  xtWeights <- xtSignals/(rowSums(xtSignals, na.rm = T) + EPSILON)

  # Set NA values to 0 in returns and weights
  xtReturns[is.na(xtReturns)] <- 0
  xtWeights[is.na(xtWeights)] <- 0

  # Compute portfolio returns
  dfPortfolio <- portfolio_returns(xtReturns, xtWeights, univID, transCostPercent) %>%
    dplyr::filter(Date >= backtestStartDate & Date <= backtestEndDate)

  # Determine weights applicable at the beginning of rebalance period
  dfWeights <- portfolio_weights_at_rebalance(xtWeights, vSignalDates, backtestStartDate, backtestEndDate, rebFreq, vRiskFreeID)

  # Return portfolio equity returns and weights
  return(list(dfPortfolio = dfPortfolio, dfWeights = dfWeights))
}


strategy_60_40 <- function(strategyID = "60-40",
                                   univID = "60-40",
                                   backtestStartDate = "1987-01-31",
                                   backtestEndDate = "2023-05-31",
                                   rebalanceFrequency = c("months","weeks"),
                                   signalOffsetDays = 0,
                                   rebalanceOffsetDays = 1,
                                   vRiskySecIDs = c("SPY","AGG"),
                                   vSaferSecIDs = NA,
                                   vCanarySecIDs = NA,
                                   numSelectRisky = 2,
                                   numSelectSafer = 1,
                                   vLookBackMonths = 12,
                                   vLookBackWeights = c(60,40),
                                   transCostPercent = 0.2) {

  sprintf("Simulating Strategy %s, Portfolio %s", strategyID, univID) %>% print()

  lParam <- strategy_config(backtestStartDate, backtestEndDate,
                                      rebalanceFrequency, signalOffsetDays, rebalanceOffsetDays,
                                      vRiskySecIDs, vSaferSecIDs, vCanarySecIDs,
                                      numSelectRisky, numSelectSafer,
                                      vLookBackMonths, vLookBackWeights)

  backtestStartDate <- lParam$backtestStartDate
  backtestEndDate <- lParam$backtestEndDate

  rebFreq <- lParam$rebalanceFrequency
  maxLookBackMonths <- lParam$maxLookBackMonths
  dfLookBacks <- lParam$dfLookBacks

  vRiskFreeID <- lParam$vRiskFreeID

  # Invest in universe securities except Cash
  vInvestIDs <- lParam$vInvestIDs %>% setdiff(symbols_risk_free())

  dfReturnsAll <- lParam$dfReturnsAll
  xtReturnsAll <- lParam$xtReturnsAll
  xtCumReturnsAll <- lParam$xtCumReturnsAll

  vRebalanceEndPoints <- lParam$vRebalanceEndPoints
  vSignalDates <- lParam$vSignalDates

  # determine returns to universe of investments
  xtReturns <- tk_xts(dfReturnsAll %>% select(Date, one_of(vInvestIDs)), date_var = Date, silent = TRUE)

  # Set signals to 1, NA values exist
  xtSignals <- (xtReturns + EPSILON) > xtReturns
  xtSignals <- xtSignals * 1L
  xtSignals <- xtSignals[vRebalanceEndPoints,]

  # Set weights
  xtWeights <- apply(xtSignals, MARGIN = 1, function(x) {x * vLookBackWeights}) %>% t() %>% as.xts()
  xtWeights <- xtWeights/(rowSums(xtWeights, na.rm = T) + EPSILON)

  # Set NA values to 0 in returns and weights
  xtReturns[is.na(xtReturns)] <- 0
  xtWeights[is.na(xtWeights)] <- 0

  # Compute portfolio returns
  dfPortfolio <- portfolio_returns(xtReturns, xtWeights, univID, transCostPercent) %>%
    dplyr::filter(Date >= backtestStartDate & Date <= backtestEndDate)

  # Determine weights applicable at the beginning of rebalance period
  dfWeights <- portfolio_weights_at_rebalance(xtWeights, vSignalDates, backtestStartDate, backtestEndDate, rebFreq, vRiskFreeID)

  # Return portfolio equity returns and weights
  return(list(dfPortfolio = dfPortfolio, dfWeights = dfWeights))
}
