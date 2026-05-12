
########################################################################################################################################
# Code block for Uniform Investment Strategy
########################################################################################################################################
strategy_uis <- function(strategyID = "Grossmann",
                                 univID = "UIS",
                                 backtestStartDate = "1986-08-01",
                                 backtestEndDate = "2021-09-30",
                                 rebalanceFrequency = c("months","weeks"),
                                 signalOffsetDays = 0,
                                 rebalanceOffsetDays = 1,
                                 vRiskySecIDs = c("SPY"),
                                 vSaferSecIDs = c("TLT"),
                                 vCanarySecIDs = NA,
                                 numSelectRisky = 1,
                                 numSelectSafer = 1,
                                 vLookBackMonths = c(3),
                                 vLookBackWeights = c(1),
                                 transCostPercent = 0.2) {

  sprintf("Simulating Strategy %s, Universe %s", strategyID, univID) %>% print()

  lParam <- strategy_config(backtestStartDate, backtestEndDate,
                                      rebalanceFrequency, signalOffsetDays, rebalanceOffsetDays,
                                      vRiskySecIDs, vSaferSecIDs, vCanarySecIDs,
                                      numSelectRisky, numSelectSafer,
                                      vLookBackMonths, vLookBackWeights)

  rebFreq <- lParam$rebalanceFrequency
  maxLookBackMonths <- lParam$maxLookBackMonths
  dfLookBacks <- lParam$dfLookBacks

  vRiskFreeID <- lParam$vRiskFreeID
  vInvestIDs <- lParam$vInvestIDs
  vSecIDs <- lParam$vSecIDs

  dfReturnsAll <- lParam$dfReturnsAll
  xtReturnsAll <- lParam$xtReturnsAll
  xtCumReturnsAll <- lParam$xtCumReturnsAll

  firstSignalDateIndex <- lParam$firstSignalDateIndex
  vSignalEndPoints <- lParam$vSignalEndPoints
  vSignalDates <- lParam$vSignalDates
  vRebalanceDates <- lParam$vRebalanceDates

  vWeightsRisky <- seq(0, 1, 0.1)
  lPortfolioReturns <- map(vWeightsRisky, ~ Return.rebalancing(xtReturnsAll, weights = c(.x, 1-.x), rebalance_on = "months"))
  xtPortfolioReturns <- do.call(cbind, lPortfolioReturns)

  lWeights <- list()
  i <- 0
  # Get returns in 1, 3, 6, 12 month time frames to calculate momentum scores
  # Multiply the returns by corresponding weight to compute the return in a 12 months time frame
  for(idx in firstSignalDateIndex:length(vSignalDates)) {

    i <- i + 1
    signalDate <- vSignalDates[idx]
    rebalanceDate <- vRebalanceDates[idx]

    # determine the annualized sharpe by for 11 models in the lookback period, pick the model with the best sharpe
    xtSub <- window(xtPortfolioReturns,
                    start = (signalDate %m-% months(dfLookBacks$Lookbacks[1]) %>% ceiling_date(unit = rebFreq)),
                    end = signalDate)

    # vSharpe <- SharpeRatio.annualized(xtSub)
    vSharpe <- apply(xtSub, 2, performance_annualized_return, series_scale = 252) / apply(xtSub, 2, performance_annualized_sd, series_scale = 252)

    # Weight Allocation: by model with best sharpe
    ###################################################################################
    vRiskyWgts <- vWeightsRisky[which.max(vSharpe)] ; names(vRiskyWgts) <- vRiskySecIDs
    vSaferWgts <- 1 - vRiskyWgts ; names(vSaferWgts) <- vSaferSecIDs

    # create weights tibble with percent risk allocation
    dfWtsSub <- tibble(Date = rebalanceDate, SecurityID = names(vRiskyWgts), Weight = vRiskyWgts) %>%
      bind_rows(tibble(Date = rebalanceDate, SecurityID = names(vSaferWgts), Weight = vSaferWgts)) %>%
      group_by(Date, SecurityID) %>%
      summarise(Weight = sum(Weight), .groups = "drop") %>%
      mutate(Weight = replace_na(Weight, 0)) %>%
      spread(SecurityID, Weight) %>%
      select(Date, one_of(vInvestIDs))

    # append to list of monthly allocations
    xtWtsSub <- tk_xts(dfWtsSub, date_var = Date)
    lWeights[[i]] <- xtWtsSub
  }

  # put all weights together and compute cash allocation
  xtWeights <- do.call(rbind, lWeights)

  # determine returns to universe of investments
  xtReturns <- tk_xts(dfReturnsAll %>% select(Date, one_of(vInvestIDs)), date_var = Date, silent = TRUE)
  xtReturns[is.na(xtReturns)] <- 0

  # Compute portfolio returns
  dfPortfolio <- portfolio_returns(xtReturns, xtWeights, univID, transCostPercent) %>%
    dplyr::filter(Date >= backtestStartDate & Date <= backtestEndDate)

  # Determine weights applicable at the beginning of rebalance period
  dfWeights <- portfolio_weights_at_rebalance(xtWeights, vSignalDates, backtestStartDate, backtestEndDate, rebFreq, vRiskFreeID)

  # Return portfolio equity returns and weights
  return(list(dfPortfolio = dfPortfolio, dfWeights = dfWeights, lParam = lParam))
}
