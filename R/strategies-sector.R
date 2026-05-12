
########################################################################################################################################
# Auto-regressed coefficient and R2 values for a sector
regression_coefficient_r2 <- function(xtSector) {
  coeff <- NA ; rsq <- NA
  xtSector <- xtSector %>% na.omit()

  numberOfDays <- length(xtSector)
  if(numberOfDays > 0) {
    X <- as.matrix(cbind(intercept = 1, 1:numberOfDays))
    y <- as.vector(xtSector)
    fit <- lm.fit(X, y)
    coeff <- fit$coefficients[2]
    rsq <- cor(fit$fitted.values, y)^2
  }
  return(list(coeff = coeff, rsq = rsq, numberOfDays = numberOfDays))
}

# Get a list of slope and r squared values
strategy_mom_dual_scores <- function(xtCumReturnsAll, signalDate, rebFreq, lookbackMonths) {
  # Uses lm.fit for 12X better performance

  startDate_REIT <- as.Date("2016-09-01")
  xtSub <- window(xtCumReturnsAll, start = (signalDate %m-% months(lookbackMonths) %>% ceiling_date(rebFreq)), end = signalDate)

  # REIT should not be included until it was added as a separate sector
  if("VNQ" %in% colnames(xtSub)) {
    xtSub[index(xtSub) < startDate_REIT,"VNQ"] <- NA
  }
  if("FRESX" %in% colnames(xtSub)) {
    xtSub[index(xtSub) < startDate_REIT,"FRESX"] <- NA
  }

  lSmryFit <- apply(xtSub, 2, regression_coefficient_r2)

  # Ranking metric is projected annualized return * r-squared value
  vAnlReturnProj <- map_dbl(lSmryFit, function(Z) 100 * (exp(Z$coeff)^252 - 1))
  vReturnScores <- map_dbl(lSmryFit, function(Z) (100 * (exp(Z$coeff)^252 - 1) * Z$rsq))

  return(list(vReturnScores, vAnlReturnProj))
}

########################################################################################################################################
# Single code block for Sector Momentum Strategies
########################################################################################################################################
# 1. MomDual: Dual Momentum - Nitin Gupta
# 2. FIP: Frog In The Pan - AlphaArchitect
########################################################################################################################################
strategy_mom_dual <- function(strategyID = "MomDual",
                                     univID = "Vanguard",
                                     backtestStartDate = "1991-01-01",
                                     backtestEndDate = "2021-09-30",
                                     rebalanceFrequency = c("months","weeks"),
                                     signalOffsetDays = -1,
                                     rebalanceOffsetDays = 1,
                                     vRiskySecIDs = c("VCR","VDC","VDE","VFH","VHT","VIS","VAW","VGT","VOX","VPU","VNQ"),
                                     vSaferSecIDs = c("TBILLS"),
                                     vCanarySecIDs = c("SPY"),
                                     numSelectRisky = 5,
                                     numSelectSafer = 1,
                                     vLookBackMonths = c(9),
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

  lWeights <- list()
  i <- 0
  # Get returns in 1, 3, 6, 12 month time frames to calculate momentum scores
  # Multiply the returns by corresponding weight to compute the return in a 12 months time frame
  for(idx in firstSignalDateIndex:length(vSignalDates)) {

    i <- i + 1
    signalDate <- vSignalDates[idx]
    rebalanceDate <- vRebalanceDates[idx]

    # determine the return scores by model
    if(str_starts(strategyID, "MomDual")) {
      lReturnScores <- strategy_mom_dual_scores(xtCumReturnsAll, signalDate, rebFreq, dfLookBacks$Lookbacks[1])
      vReturnScores <- lReturnScores[[1]]
      vAnlReturnProj <- lReturnScores[[2]]

      # determine the return ranges by rebalance frequency and look back months and add the weighted cumulative returns
      benchmarkCumReturn <- xtCumReturnsAll[signalDate, vCanarySecIDs] %>% colSums()
      benchmarkCumReturnSMA <- window(xtCumReturnsAll[, vCanarySecIDs],
                                      start = (signalDate %m-% months(dfLookBacks$Lookbacks[1]) %>% ceiling_date(unit = rebFreq)),
                                      end = signalDate) %>% colMeans()

      # any risky asset is eligible for selection only if SPY is higher than its moving average of last 10 months
      isBullTrend <- (benchmarkCumReturn + EPSILON) > benchmarkCumReturnSMA
      if(isBullTrend) {
        # risky asset is eligible for selection only if its projected annual return is greater than projected cash return
        vReturnScores[vRiskySecIDs] <- ifelse((vAnlReturnProj[vRiskySecIDs] + EPSILON) > vAnlReturnProj[vRiskFreeID], vReturnScores[vRiskySecIDs], NA)

      } else {
        vReturnScores[vRiskySecIDs] <- NA
      }
    } else if(str_starts(strategyID, "FIP")) {
      vReturnScores <- strategy_fip_scores(xtReturnsAll, signalDate, rebFreq, dfLookBacks$Lookbacks[1])
    }

    # recent returns are weighted higher
    vRiskyScores <- vReturnScores[vRiskySecIDs] ; names(vRiskyScores) <- vRiskySecIDs
    vSaferScores <- vReturnScores[vSaferSecIDs] ; names(vSaferScores) <- vSaferSecIDs

    vSelectRisky <- rank(-vRiskyScores, na.last="keep", ties.method="average") <= numSelectRisky # top risk assets
    vSelectSafer <- rank(-vSaferScores) == numSelectSafer # safer asset to be selected

    # determine the proportion to allocate to risky and safer securities
    #########################################################################
    numEligibleRisky <- sum(vSelectRisky, na.rm = T)
    pctRisky <- ifelse(str_starts(strategyID, "MomDual"), numEligibleRisky / max(numEligibleRisky, 2), numEligibleRisky/numSelectRisky)

    # Weight Allocation: Equal weights
    #########################################################################
    vRiskyWgts <- vSelectRisky * 1/(sum(vSelectRisky, na.rm = T) + EPSILON)
    vSaferWgts <- vSelectSafer * 1/(sum(vSelectSafer, na.rm = T) + EPSILON)

    # create weights tibble with percent risk allocation
    dfWtsSub <- tibble(Date = rebalanceDate, SecurityID = names(vRiskyWgts), Weight = vRiskyWgts * pctRisky) %>%
      bind_rows(tibble(Date = rebalanceDate, SecurityID = names(vSaferWgts), Weight = vSaferWgts * (1 - pctRisky))) %>%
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
# Get a vector of number of days with positive returns to all days
strategy_fip_scores <- function(xtReturnsAll, signalDate, rebFreq, lookbackMonths) {

  startDate_REIT <- as.Date("2016-09-01")
  xtSub <- window(xtReturnsAll, start = (signalDate %m-% months(lookbackMonths) %>% ceiling_date(rebFreq)), end = signalDate)

  # REIT should not be included until it was added as a separate sector
  if("VNQ" %in% colnames(xtSub)) {
    xtSub[index(xtSub) < startDate_REIT,"VNQ"] <- NA
  }
  if("FRESX" %in% colnames(xtSub)) {
    xtSub[index(xtSub) < startDate_REIT,"FRESX"] <- NA
  }

  vPosReturns <- apply(xtSub, 2, function(Z) Z > 0) %>% colSums()
  vAllReturns <- apply(xtSub, 2, function(Z) !is.na(Z)) %>% colSums()

  vReturnScores <- apply(xtSub, 2, function(Z) cumprod(1 + Z))[nrow(xtSub),] - 1
  # vReturnScores <- Return.cumulative(xtSub) %>% colSums()
  vReturnScores <- ifelse((vReturnScores + EPSILON) > 0, vReturnScores, NA)
  vReturnScores <- vReturnScores * vPosReturns/(vAllReturns + EPSILON)
  return(vReturnScores)
}


strategy_fip <- function(strategyID = "FIP",
                                 univID = "Vanguard",
                                 backtestStartDate = "1991-01-01",
                                 backtestEndDate = "2021-09-30",
                                 rebalanceFrequency = c("months","weeks"),
                                 signalOffsetDays = -1,
                                 rebalanceOffsetDays = 1,
                                 vRiskySecIDs = c("VCR","VDC","VDE","VFH","VHT","VIS","VAW","VGT","VOX","VPU","VNQ"),
                                 vSaferSecIDs = c("TBILLS"),
                                 vCanarySecIDs = NA,
                                 numSelectRisky = 5,
                                 numSelectSafer = 1,
                                 vLookBackMonths = c(12),
                                 vLookBackWeights = c(1),
                                 transCostPercent = 0.2) {

  strategy_mom_dual(strategyID = strategyID, univID = univID,
                           backtestStartDate = backtestStartDate, backtestEndDate = backtestEndDate,
                           rebalanceFrequency = rebalanceFrequency,
                           signalOffsetDays = signalOffsetDays, rebalanceOffsetDays = rebalanceOffsetDays,
                           vRiskySecIDs = vRiskySecIDs, vSaferSecIDs = vSaferSecIDs, vCanarySecIDs = vCanarySecIDs,
                           numSelectRisky = numSelectRisky, numSelectSafer = numSelectSafer,
                           vLookBackMonths = vLookBackMonths, vLookBackWeights = vLookBackWeights,
                           transCostPercent = transCostPercent)
}


#######################################################################################################################################################
strategy_ff10 <- function(strategyID = "FIP",
                                  univID = "FF10",
                                  backtestStartDate = "1927-01-01",
                                  backtestEndDate = "2021-09-30",
                                  rebalanceFrequency = c("months","weeks"),
                                  signalOffsetDays = -1,
                                  rebalanceOffsetDays = 1,
                                  vRiskySecIDs = c("NoDur_10","Durbl_10","Manuf_10","Enrgy_10","HiTec_10",
                                                   "Telcm_10","Shops_10","Hlth_10","Utils_10","Other_10"),
                                  vSaferSecIDs = c("TBILLS"),
                                  vCanarySecIDs = NA,
                                  numSelectRisky = 5,
                                  numSelectSafer = 1,
                                  vLookBackMonths = c(12),
                                  vLookBackWeights = c(1),
                                  transCostPercent = 0.2) {

  strategy_mom_dual(strategyID = strategyID, univID = univID,
                           backtestStartDate = backtestStartDate, backtestEndDate = backtestEndDate,
                           rebalanceFrequency = rebalanceFrequency,
                           signalOffsetDays = signalOffsetDays, rebalanceOffsetDays = rebalanceOffsetDays,
                           vRiskySecIDs = vRiskySecIDs, vSaferSecIDs = vSaferSecIDs, vCanarySecIDs = vCanarySecIDs,
                           numSelectRisky = numSelectRisky, numSelectSafer = numSelectSafer,
                           vLookBackMonths = vLookBackMonths, vLookBackWeights = vLookBackWeights,
                           transCostPercent = transCostPercent)
}
