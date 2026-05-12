
########################################################################################################################################
# Single code block for Price - Moving Average based strategies
########################################################################################################################################
# 1. SPY Momentum
# 2. BTC Momentum
# 3. NiftyTR Momentum
# 4. Threeway: Three Asset Momentum - Meb Faber
# 5. GTAA_5: 5 Asset Momentum (static weights) - Meb Faber
# 6. GTAA_13: 13 Asset Momentum (static weights) - Meb Faber
########################################################################################################################################
strategy_moving_average_momentum <- function(strategyID = "MomSMA",
                                                   univID = "SPY",
                                                   backtestStartDate = "1981-01-01",
                                                   backtestEndDate = "2021-09-30",
                                                   rebalanceFrequency = c("months","weeks"),
                                                   signalOffsetDays = 0,
                                                   rebalanceOffsetDays = 1,
                                                   vRiskySecIDs = c("SPY"),
                                                   vSaferSecIDs = c("TBILLS"),
                                                   vCanarySecIDs = NA,
                                                   numSelectRisky = 1,
                                                   numSelectSafer = 1,
                                                   vLookBackMonths = c(9),
                                                   vLookBackWeights = c(1),
                                                   transCostPercent = 0.2) {

  sprintf("Simulating Strategy %s, Portfolio %s", strategyID, univID) %>% print()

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

  lWeights <- list()
  i <- 0

  # Get returns in 1, 3, 6, 12 month time frames to calculate momentum scores
  # Multiply the returns by corresponding weight to compute the return in a 12 months time frame
  for(idx in firstSignalDateIndex:length(vSignalDates)) {

    i <- i + 1
    signalDate <- vSignalDates[idx]
    rebalanceDate <- vRebalanceDates[idx]

    # determine the return ranges by rebalance frequency and look back months and add the weighted cumulative returns
    vCumReturns <- xtCumReturnsAll[signalDate,] %>% colSums()
    if(univID == "BTC") {
      vCumReturnsSMA <- window(xtCumReturnsAll,
                               start = (signalDate %m-% months(dfLookBacks$Lookbacks[1])),
                               end = signalDate) %>% colMeans()
    } else {
      vCumReturnsSMA <- window(xtCumReturnsAll,
                               start = (signalDate %m-% months(dfLookBacks$Lookbacks[1]) %>% ceiling_date(unit = rebFreq)),
                               end = signalDate) %>% colMeans()
    }

    # select securities whose cumulative returns are higher than its moving average
    vSelectRisky <- ((vCumReturns + EPSILON) > vCumReturnsSMA)[vRiskySecIDs]

    # determine the proportion to allocate to risky and safer securities
    # based on the model: VAA|QSF, GEM, ADM, DAA
    #########################################################################
    # pctRisky <- sum(vSelectRisky, na.rm = T)/length(vSelectRisky)

    # Weight Allocation:
    # For GTAA - weights are fixed
    # For other models - Equal weights for risky securities
    #########################################################################
    if(str_starts(univID, "GTAA")) {
      vRiskyWgts <- vSelectRisky * 1 * vLookBackWeights/sum(vLookBackWeights)
    } else {
      vRiskyWgts <- vSelectRisky * 1 * vLookBackWeights
      vRiskyWgts <- vRiskyWgts/(sum(vRiskyWgts, na.rm = T) + EPSILON)
    }
    vSaferWgts <- 1 - sum(vRiskyWgts, na.rm = T); names(vSaferWgts) <- vRiskFreeID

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
########################################################################################################################################

strategy_btc <- function(strategyID = "MomSMA",
                                 univID = "BTC",
                                 backtestStartDate = "2014-12-16",
                                 backtestEndDate = "2021-09-30",
                                 rebalanceFrequency = c("weeks"),
                                 signalOffsetDays = 0,
                                 rebalanceOffsetDays = 1,
                                 vRiskySecIDs = c("BTC"),
                                 vSaferSecIDs = c("TBILLS"),
                                 vCanarySecIDs = NA,
                                 numSelectRisky = 1,
                                 numSelectSafer = 1,
                                 vLookBackMonths = c(3),
                                 vLookBackWeights = c(1),
                                 transCostPercent = 1.0) {

  strategy_moving_average_momentum(strategyID = strategyID, univID = univID,
                                         backtestStartDate = backtestStartDate, backtestEndDate = backtestEndDate,
                                         rebalanceFrequency = rebalanceFrequency,
                                         signalOffsetDays = signalOffsetDays, rebalanceOffsetDays = rebalanceOffsetDays,
                                         vRiskySecIDs = vRiskySecIDs, vSaferSecIDs = vSaferSecIDs, vCanarySecIDs = vCanarySecIDs,
                                         numSelectRisky = numSelectRisky, numSelectSafer = numSelectSafer,
                                         vLookBackMonths = vLookBackMonths, vLookBackWeights = vLookBackWeights,
                                         transCostPercent = transCostPercent)
}
########################################################################################################################################


strategy_nifty_tr <- function(strategyID = "MomSMA",
                                     univID = "NiftyTR",
                                     backtestStartDate = "2000-04-01",
                                     backtestEndDate = "2021-09-30",
                                     rebalanceFrequency = c("months"),
                                     signalOffsetDays = -1,
                                     rebalanceOffsetDays = 1,
                                     vRiskySecIDs = c("NiftyTR"),
                                     vSaferSecIDs = c("IND90D"),
                                     vCanarySecIDs = NA,
                                     numSelectRisky = 1,
                                     numSelectSafer = 1,
                                     vLookBackMonths = c(9),
                                     vLookBackWeights = c(1),
                                     transCostPercent = 0.5) {

  strategy_moving_average_momentum(strategyID = strategyID, univID = univID,
                                         backtestStartDate = backtestStartDate, backtestEndDate = backtestEndDate,
                                         rebalanceFrequency = rebalanceFrequency,
                                         signalOffsetDays = signalOffsetDays, rebalanceOffsetDays = rebalanceOffsetDays,
                                         vRiskySecIDs = vRiskySecIDs, vSaferSecIDs = vSaferSecIDs, vCanarySecIDs = vCanarySecIDs,
                                         numSelectRisky = numSelectRisky, numSelectSafer = numSelectSafer,
                                         vLookBackMonths = vLookBackMonths, vLookBackWeights = vLookBackWeights,
                                         transCostPercent = transCostPercent)
}
########################################################################################################################################


strategy_threeway <- function(strategyID = "Faber",
                                      univID = "Threeway",
                                      backtestStartDate = "1981-01-01",
                                      backtestEndDate = "2021-09-30",
                                      rebalanceFrequency = c("months","weeks"),
                                      signalOffsetDays = 0,
                                      rebalanceOffsetDays = 1,
                                      vRiskySecIDs = c("AGG","GLD","SPY"),
                                      vSaferSecIDs = c("TBILLS"),
                                      vCanarySecIDs = NA,
                                      numSelectRisky = 1,
                                      numSelectSafer = 1,
                                      vLookBackMonths = c(9),
                                      vLookBackWeights = c(1,1,1),
                                      transCostPercent = 0.2) {

  strategy_moving_average_momentum(strategyID = strategyID, univID = univID,
                                         backtestStartDate = backtestStartDate, backtestEndDate = backtestEndDate,
                                         rebalanceFrequency = rebalanceFrequency,
                                         signalOffsetDays = signalOffsetDays, rebalanceOffsetDays = rebalanceOffsetDays,
                                         vRiskySecIDs = vRiskySecIDs, vSaferSecIDs = vSaferSecIDs, vCanarySecIDs = vCanarySecIDs,
                                         numSelectRisky = numSelectRisky, numSelectSafer = numSelectSafer,
                                         vLookBackMonths = vLookBackMonths, vLookBackWeights = vLookBackWeights,
                                         transCostPercent = transCostPercent)
}


strategy_gtaa_5 <- function(strategyID = "Faber",
                                    univID = "GTAA_5",
                                    backtestStartDate = "1981-01-01",
                                    backtestEndDate = "2021-09-30",
                                    rebalanceFrequency = c("months","weeks"),
                                    signalOffsetDays = 0,
                                    rebalanceOffsetDays = 1,
                                    vRiskySecIDs = c("SPY","EFA","TLT","VNQ","DBC"),
                                    vSaferSecIDs = c("TBILLS"),
                                    vCanarySecIDs = NA,
                                    numSelectRisky = 1,
                                    numSelectSafer = 1,
                                    vLookBackMonths = c(9),
                                    vLookBackWeights = c(20,20,20,20,20),
                                    transCostPercent = 0.2) {

  strategy_moving_average_momentum(strategyID = strategyID, univID = univID,
                                         backtestStartDate = backtestStartDate, backtestEndDate = backtestEndDate,
                                         rebalanceFrequency = rebalanceFrequency,
                                         signalOffsetDays = signalOffsetDays, rebalanceOffsetDays = rebalanceOffsetDays,
                                         vRiskySecIDs = vRiskySecIDs, vSaferSecIDs = vSaferSecIDs, vCanarySecIDs = vCanarySecIDs,
                                         numSelectRisky = numSelectRisky, numSelectSafer = numSelectSafer,
                                         vLookBackMonths = vLookBackMonths, vLookBackWeights = vLookBackWeights,
                                         transCostPercent = transCostPercent)
}


strategy_gtaa_13 <- function(strategyID = "Faber",
                                     univID = "GTAA_13",
                                     backtestStartDate = "1981-01-01",
                                     backtestEndDate = "2021-09-30",
                                     rebalanceFrequency = c("months","weeks"),
                                     signalOffsetDays = 0,
                                     rebalanceOffsetDays = 1,
                                     vRiskySecIDs = c("IWD","MTUM","IWN","IWM","EFA","EEM","IEF","BWX","LQD","TLT","DBC","GLD","VNQ"),
                                     vSaferSecIDs = c("TBILLS"),
                                     vCanarySecIDs = NA,
                                     numSelectRisky = 1,
                                     numSelectSafer = 1,
                                     vLookBackMonths = c(9),
                                     vLookBackWeights = c(5, 5, 5, 5, 10, 10, 5, 5, 5, 5, 10, 10, 20),
                                     transCostPercent = 0.2) {

  strategy_moving_average_momentum(strategyID = strategyID, univID = univID,
                                         backtestStartDate = backtestStartDate, backtestEndDate = backtestEndDate,
                                         rebalanceFrequency = rebalanceFrequency,
                                         signalOffsetDays = signalOffsetDays, rebalanceOffsetDays = rebalanceOffsetDays,
                                         vRiskySecIDs = vRiskySecIDs, vSaferSecIDs = vSaferSecIDs, vCanarySecIDs = vCanarySecIDs,
                                         numSelectRisky = numSelectRisky, numSelectSafer = numSelectSafer,
                                         vLookBackMonths = vLookBackMonths, vLookBackWeights = vLookBackWeights,
                                         transCostPercent = transCostPercent)
}
