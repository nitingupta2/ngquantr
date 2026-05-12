
strategy_weighted_returns <- function(xtCumReturnsAll, vRebalanceDates, signalDate, rebFreq, lookbackMonths, lookbackWeight) {
  # print(glue::glue("{lookbackMonths}:{lookbackWeight}"))
  firstDateInWindow <- signalDate %m-% months(lookbackMonths) %>% ceiling_date(unit = rebFreq)
  laggedDate <- (vRebalanceDates <= firstDateInWindow) %>% max(which(. == T)) %>% vRebalanceDates[.]
  cumReturnDiff <- coredata(xtCumReturnsAll[signalDate,])
  if(length(laggedDate) > 0) {
    cumReturnDiff <- coredata(xtCumReturnsAll[signalDate,]) - coredata(xtCumReturnsAll[laggedDate,])
  }
  weightedReturn <- cumReturnDiff[1,] * lookbackWeight
  # print(weightedReturn)
  return(weightedReturn)
}


strategy_moving_average_of_returns <- function(xtCumReturnsAll, signalDate, rebFreq, lookbackMonths, lookbackWeight) {
  xtSub <- window(xtCumReturnsAll, start = (signalDate %m-% months(lookbackMonths) %>% ceiling_date(rebFreq)), end = signalDate)
  return(colMeans(xtSub))
}
#######################################################################################################################################################
# Single code block for Asset Ranking based strategies
#######################################################################################################################################################
# 1. DAA: Defensive Asset Allocation - Keller - https://indexswingtrader.blogspot.com/2018/07/announcing-defensive-asset-allocation.html
# 2. VAA: Vigilant Asset Allocation - Keller - https://allocatesmartly.com/vigilant-asset-allocation-dr-wouter-keller-jw-keuning/
# 3. PAA: Protective Asset Allocation - Keller - https://indexswingtrader.blogspot.com/2016/04/introducing-protective-asset-allocation.html
# 4. QSF: Quint Switching Filtered - Glenn - https://allocatesmartly.com/quint-switching-filtered-not-as-simple-as-it-appears-to-be/
# 5. GEM: Global Equities Momentum - Antonacci - https://www.optimalmomentum.com/global-equities-momentum/
# 6. ADM: Accelerating Dual Momentum - EngrPortfolio - https://engineeredportfolio.com/2018/05/02/accelerating-dual-momentum-investing/
# 7. KDA: Kipnis Defensive Allocation - Kipnis - https://quantstrattrader.wordpress.com/2019/01/24/right-now-its-kda-asset-allocation/
# 8. AAA: Adaptive Asset Allocation - Resolve - https://www.gestaltu.com/2012/05/adaptive-asset-allocation-a-true-revolution-in-portfolio-management.html/
#######################################################################################################################################################
strategy_daa <- function(strategyID = "Keller",
                                 univID = "DAA",
                                 backtestStartDate = "2003-05-01",
                                 backtestEndDate = "2021-09-30",
                                 rebalanceFrequency = c('months','weeks'),
                                 signalOffsetDays = -1,
                                 rebalanceOffsetDays = 1,
                                 vRiskySecIDs = c('SPY','IWM','QQQ','EFA','EWJ','EEM','VNQ','DBC','GLD','TLT','HYG','LQD'),
                                 vSaferSecIDs = c('SHY','IEF','LQD'),
                                 vCanarySecIDs = c('EEM','AGG'),
                                 numSelectRisky = 5,
                                 numSelectSafer = 1,
                                 vLookBackMonths = c(1, 3, 6, 12),
                                 vLookBackWeights = c(12, 4, 2, 1),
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

    vReturnScores <- dfLookBacks %>%
      pmap(list(Lookbacks, Weights), .f = ~ strategy_weighted_returns(xtCumReturnsAll, vRebalanceDates, signalDate, rebFreq, .x, .y)) %>%
      do.call(rbind, .) %>%
      colSums()

    if(str_starts(univID, "PAA")) {
      vReturnScores <- xtCumReturnsAll[signalDate,] %>% coredata() %>% .[1,]
      vMovAvg <- strategy_moving_average_of_returns(xtCumReturnsAll, signalDate, rebFreq, dfLookBacks$Lookbacks[1], dfLookBacks$Weights[1])
      vReturnScores <- vReturnScores * sign(vReturnScores)/(vMovAvg + EPSILON)
    }

    # recent returns are weighted higher
    vRiskyScores <- vReturnScores[vRiskySecIDs] ; names(vRiskyScores) <- vRiskySecIDs
    vSaferScores <- vReturnScores[vSaferSecIDs] ; names(vSaferScores) <- vSaferSecIDs
    vCanaryScores <- vReturnScores[vCanarySecIDs] ; names(vCanaryScores) <- vCanarySecIDs

    # top risk assets
    vSelectRisky <- (rank(-vRiskyScores, na.last="keep", ties.method="average") <= numSelectRisky) %>% replace_na(FALSE)
    # best performing safer asset
    vSelectSafer <- (rank(-vSaferScores) == numSelectSafer) %>% replace_na(FALSE)

    # determine the proportion to allocate to risky and safer securities
    # based on the model: VAA|QSF, GEM, ADM, DAA
    #########################################################################
    if(str_starts(univID, "VAA|QSF")) {
      pctRisky <- ifelse(all((vRiskyScores + EPSILON) > 0), 1, 0)

    } else if(str_starts(univID, "PAA")) {
      pctRisky <- mean((vRiskyScores + EPSILON) > 1, na.rm = T)

    } else if(str_starts(univID, "GEM")) {
      pctRisky <- ifelse(all((vRiskyScores - EPSILON) < vCanaryScores), 0, 1)

    } else if(str_starts(univID, "ADM")) {
      pctRisky <- ifelse(((vRiskyScores[vSelectRisky] + EPSILON) > 0), 1, 0)

    } else if(str_starts(univID, "AAA")) {
      pctRisky <- 1

    } else {  # DAA|KDA
      pctRisky <- mean((vCanaryScores + EPSILON) > 0, na.rm = T)
    }

    # Weight Allocation by model
    # KDA: Minimum variance weights by covariance matrix optimization
    # All Other models: Equal weights
    #########################################################################
    # Invest pctRisky in risky assets, (1 - pctRisky) in safer assets
    vRiskyWgts <- vSelectRisky * 1/(sum(vSelectRisky, na.rm = T) + EPSILON)
    vSaferWgts <- vSelectSafer * 1/(sum(vSelectSafer, na.rm = T) + EPSILON)

    if(str_starts(univID, "AAA")) {
      vRiskyWgts <- strategy_risk_parity_weights(vSelectRisky, xtReturnsAll, signalDate, rebFreq, dfLookBacks, univID = univID)
    }
    else if(str_starts(univID, "KDA")) {
      # update selection criteria (top 5 and positive momentum scores)
      vSelectRisky <- vSelectRisky & (vRiskyScores > 0)
      vRiskyWgts <- strategy_risk_parity_weights(vSelectRisky, xtReturnsAll, signalDate, rebFreq, dfLookBacks, univID = univID)
    }

    # create weights tibble with percent risk allocation
    dfWtsSub <- tibble(Date = rebalanceDate, SecurityID = names(vRiskyWgts), Weight = vRiskyWgts * pctRisky) %>%
      bind_rows(tibble(Date = rebalanceDate, SecurityID = names(vSaferWgts), Weight = vSaferWgts * (1 - pctRisky))) %>%
      group_by(Date, SecurityID) %>%
      summarise(Weight = sum(Weight, na.rm = T), .groups = "drop") %>%
      mutate(Weight = replace_na(Weight, 0)) %>%
      drop_na() %>%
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
strategy_vaa <- function(strategyID = "Keller",
                                 univID = "VAA",
                                 backtestStartDate = "2004-04-01",
                                 backtestEndDate = "2021-10-31",
                                 rebalanceFrequency = c('months','weeks'),
                                 signalOffsetDays = -1,
                                 rebalanceOffsetDays = 1,
                                 vRiskySecIDs = c('AGG','EEM','EFA','SPY'),
                                 vSaferSecIDs = c('IEF','LQD','SHY'),
                                 vCanarySecIDs = NA,
                                 numSelectRisky = 1,
                                 numSelectSafer = 1,
                                 vLookBackMonths = c(1, 3, 6, 12),
                                 vLookBackWeights = c(12, 4, 2, 1),
                                 transCostPercent = 0.2) {

  strategy_daa(strategyID = strategyID, univID = univID,
                       backtestStartDate = backtestStartDate, backtestEndDate = backtestEndDate,
                       rebalanceFrequency = rebalanceFrequency,
                       signalOffsetDays = signalOffsetDays, rebalanceOffsetDays = rebalanceOffsetDays,
                       vRiskySecIDs = vRiskySecIDs, vSaferSecIDs = vSaferSecIDs, vCanarySecIDs = vCanarySecIDs,
                       numSelectRisky = numSelectRisky, numSelectSafer = numSelectSafer,
                       vLookBackMonths = vLookBackMonths, vLookBackWeights = vLookBackWeights,
                       transCostPercent = transCostPercent)
}


########################################################################################################################################
strategy_paa <- function(strategyID = "Keller",
                                 univID = "PAA",
                                 backtestStartDate = "2004-04-01",
                                 backtestEndDate = "2021-09-30",
                                 rebalanceFrequency = c('months','weeks'),
                                 signalOffsetDays = -1,
                                 rebalanceOffsetDays = 1,
                                 vRiskySecIDs = c('SPY','QQQ','IWM','EFA','EWJ','EEM','VNQ','DBC','GLD','HYG','LQD','TLT'),
                                 vSaferSecIDs = c('IEF'),
                                 vCanarySecIDs = NA,
                                 numSelectRisky = 6,
                                 numSelectSafer = 1,
                                 vLookBackMonths = 12,
                                 vLookBackWeights = 1,
                                 transCostPercent = 0.2) {

  strategy_daa(strategyID = strategyID, univID = univID,
                       backtestStartDate = backtestStartDate, backtestEndDate = backtestEndDate,
                       rebalanceFrequency = rebalanceFrequency,
                       signalOffsetDays = signalOffsetDays, rebalanceOffsetDays = rebalanceOffsetDays,
                       vRiskySecIDs = vRiskySecIDs, vSaferSecIDs = vSaferSecIDs, vCanarySecIDs = vCanarySecIDs,
                       numSelectRisky = numSelectRisky, numSelectSafer = numSelectSafer,
                       vLookBackMonths = vLookBackMonths, vLookBackWeights = vLookBackWeights,
                       transCostPercent = transCostPercent)
}

########################################################################################################################################
strategy_qsf <- function(strategyID = "Glenn",
                                 univID = "QSF",
                                 backtestStartDate = "2003-07-01",
                                 backtestEndDate = "2021-09-30",
                                 rebalanceFrequency = c('months','weeks'),
                                 signalOffsetDays = -1,
                                 rebalanceOffsetDays = 1,
                                 vRiskySecIDs = c('SPY','QQQ','EFA','EEM','TLT'),
                                 vSaferSecIDs = c('IEF'),
                                 vCanarySecIDs = c('IEF'),
                                 numSelectRisky = 1,
                                 numSelectSafer = 1,
                                 vLookBackMonths = c(3),
                                 vLookBackWeights = c(1),
                                 transCostPercent = 0.2) {

  strategy_daa(strategyID = strategyID, univID = univID,
                       backtestStartDate = backtestStartDate, backtestEndDate = backtestEndDate,
                       rebalanceFrequency = rebalanceFrequency,
                       signalOffsetDays = signalOffsetDays, rebalanceOffsetDays = rebalanceOffsetDays,
                       vRiskySecIDs = vRiskySecIDs, vSaferSecIDs = vSaferSecIDs, vCanarySecIDs = vCanarySecIDs,
                       numSelectRisky = numSelectRisky, numSelectSafer = numSelectSafer,
                       vLookBackMonths = vLookBackMonths, vLookBackWeights = vLookBackWeights,
                       transCostPercent = transCostPercent)
}


########################################################################################################################################
strategy_gem <- function(strategyID = "Antonacci",
                                 univID = "GEM",
                                 backtestStartDate = "1997-04-01",
                                 backtestEndDate = "2021-09-30",
                                 rebalanceFrequency = c('months','weeks'),
                                 signalOffsetDays = -1,
                                 rebalanceOffsetDays = 1,
                                 vRiskySecIDs = c('SPY','CWI'),
                                 vSaferSecIDs = c('AGG'),
                                 vCanarySecIDs = c('TBILLS'),
                                 numSelectRisky = 1,
                                 numSelectSafer = 1,
                                 vLookBackMonths = c(12),
                                 vLookBackWeights = c(1),
                                 transCostPercent = 0.2) {

  strategy_daa(strategyID = strategyID, univID = univID,
                       backtestStartDate = backtestStartDate, backtestEndDate = backtestEndDate,
                       rebalanceFrequency = rebalanceFrequency,
                       signalOffsetDays = signalOffsetDays, rebalanceOffsetDays = rebalanceOffsetDays,
                       vRiskySecIDs = vRiskySecIDs, vSaferSecIDs = vSaferSecIDs, vCanarySecIDs = vCanarySecIDs,
                       numSelectRisky = numSelectRisky, numSelectSafer = numSelectSafer,
                       vLookBackMonths = vLookBackMonths, vLookBackWeights = vLookBackWeights,
                       transCostPercent = transCostPercent)
}


########################################################################################################################################
strategy_adm <- function(strategyID = "EngrPortfolio",
                                 univID = "ADM",
                                 backtestStartDate = "1997-04-01",
                                 backtestEndDate = "2021-09-30",
                                 rebalanceFrequency = c('months','weeks'),
                                 signalOffsetDays = -1,
                                 rebalanceOffsetDays = 1,
                                 vRiskySecIDs = c('SPY','SCZ'),
                                 vSaferSecIDs = c('TLT'),
                                 vCanarySecIDs = c('SCZ'),
                                 numSelectRisky = 1,
                                 numSelectSafer = 1,
                                 vLookBackMonths = c(1, 3, 6),
                                 vLookBackWeights = c(1, 1, 1),
                                 transCostPercent = 0.2) {

  strategy_daa(strategyID = strategyID, univID = univID,
                       backtestStartDate = backtestStartDate, backtestEndDate = backtestEndDate,
                       rebalanceFrequency = rebalanceFrequency,
                       signalOffsetDays = signalOffsetDays, rebalanceOffsetDays = rebalanceOffsetDays,
                       vRiskySecIDs = vRiskySecIDs, vSaferSecIDs = vSaferSecIDs, vCanarySecIDs = vCanarySecIDs,
                       numSelectRisky = numSelectRisky, numSelectSafer = numSelectSafer,
                       vLookBackMonths = vLookBackMonths, vLookBackWeights = vLookBackWeights,
                       transCostPercent = transCostPercent)
}


########################################################################################################################################
# Get KDA model weight allocation for risky securities
strategy_risk_parity_weights <- function(vSelectRisky, xtReturnsAll, signalDate, rebFreq, dfLookBacks, univID = c('KDA','AAA')) {
  vRiskyWgts <- vSelectRisky * 1/(sum(vSelectRisky, na.rm = T) + EPSILON)

  if(sum(vSelectRisky, na.rm = T) > 1) {

    xtReturnsSub <- xtReturnsAll[, names(vSelectRisky)[vSelectRisky]]

    # determine the weighted correlation matrix for KDA model
    mCorrWgtd <- dfLookBacks %>%
      pmap(list(Lookbacks, Weights), .f = ~ cor(window(xtReturnsSub,
                                                       start = (signalDate %m-% months(.x) %>% ceiling_date(rebFreq)),
                                                       end = signalDate), use = "pairwise.complete.obs") * .y) %>%
      Reduce('+', .)
    mCorrWgtd <- mCorrWgtd / sum(dfLookBacks$Weights)

    # do standard min vol optimization and allocate to risky assets
    if(univID[1] == "KDA") {
      # determine the last 1 month standard deviation of returns for KDA model
      mVol <- StdDev(window(xtReturnsSub,
                            start = (signalDate %m-% months(1) %>% ceiling_date(rebFreq)),
                            end = signalDate))

      # determine the covariance matrix
      mCovar <- t(mVol) %*% mVol * mCorrWgtd

      mSelectReturns <- t(matrix(rep(1, sum(vSelectRisky))))
      vRiskParityWgts <- tseries::portfolio.optim(x=mSelectReturns, covmat = mCovar)$pw
      names(vRiskParityWgts) <- colnames(mCovar)
    } else {
      # determine the last 3 months standard deviation of returns for AAA model
      mVol <- StdDev(window(xtReturnsSub,
                            start = (signalDate %m-% months(3) %>% ceiling_date(rebFreq)),
                            end = signalDate))

      # determine the covariance matrix
      mCovar <- t(mVol) %*% mVol * mCorrWgtd
      vRiskParityWgts <- riskParityPortfolio::riskParityPortfolio(Sigma = mCovar)$w
      names(vRiskParityWgts) <- colnames(mCovar)
    }

    # allocate weights to selected assets
    vRiskyWgts <- vSelectRisky * 1/(sum(vSelectRisky) + EPSILON)
    vRiskyWgts[vSelectRisky] <- vRiskParityWgts
  }

  return(vRiskyWgts)
}


strategy_kda <- function(strategyID = "Kipnis",
                                 univID = "KDA",
                                 backtestStartDate = "2004-04-01",
                                 backtestEndDate = "2021-10-31",
                                 rebalanceFrequency = c('months','weeks'),
                                 signalOffsetDays = -1,
                                 rebalanceOffsetDays = 1,
                                 vRiskySecIDs = c('SPY','VGK','EWJ','EEM','VNQ','RWX','IEF','TLT','DBC','GLD'),
                                 vSaferSecIDs = c('IEF'),
                                 vCanarySecIDs = c('VWO','AGG'),
                                 numSelectRisky = 5,
                                 numSelectSafer = 1,
                                 vLookBackMonths = c(1, 3, 6, 12),
                                 vLookBackWeights = c(12, 4, 2, 1),
                                 transCostPercent = 0.2) {

  strategy_daa(strategyID = strategyID, univID = univID,
                       backtestStartDate = backtestStartDate, backtestEndDate = backtestEndDate,
                       rebalanceFrequency = rebalanceFrequency,
                       signalOffsetDays = signalOffsetDays, rebalanceOffsetDays = rebalanceOffsetDays,
                       vRiskySecIDs = vRiskySecIDs, vSaferSecIDs = vSaferSecIDs, vCanarySecIDs = vCanarySecIDs,
                       numSelectRisky = numSelectRisky, numSelectSafer = numSelectSafer,
                       vLookBackMonths = vLookBackMonths, vLookBackWeights = vLookBackWeights,
                       transCostPercent = transCostPercent)
}


strategy_aaa <- function(strategyID = "Resolve",
                                 univID = "AAA",
                                 backtestStartDate = "2004-04-01",
                                 backtestEndDate = "2021-09-30",
                                 rebalanceFrequency = c('months','weeks'),
                                 signalOffsetDays = -1,
                                 rebalanceOffsetDays = 1,
                                 vRiskySecIDs = c('SPY','EFA','EWJ','EEM','VNQ','RWX','IEF','TLT','DBC','GLD'),
                                 vSaferSecIDs = NA,
                                 vCanarySecIDs = NA,
                                 numSelectRisky = 5,
                                 numSelectSafer = 1,
                                 vLookBackMonths = 6,
                                 vLookBackWeights = 1,
                                 transCostPercent = 0.2) {

  strategy_daa(strategyID = strategyID, univID = univID,
                       backtestStartDate = backtestStartDate, backtestEndDate = backtestEndDate,
                       rebalanceFrequency = rebalanceFrequency,
                       signalOffsetDays = signalOffsetDays, rebalanceOffsetDays = rebalanceOffsetDays,
                       vRiskySecIDs = vRiskySecIDs, vSaferSecIDs = vSaferSecIDs, vCanarySecIDs = vCanarySecIDs,
                       numSelectRisky = numSelectRisky, numSelectSafer = numSelectSafer,
                       vLookBackMonths = vLookBackMonths, vLookBackWeights = vLookBackWeights,
                       transCostPercent = transCostPercent)
}
