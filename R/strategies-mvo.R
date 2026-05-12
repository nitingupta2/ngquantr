

# cl <- makeCluster(4)
# registerDoParallel(cl)

strategy_mvo_risky_weights <- function(vSelectRisky, xtReturnsAll, signalDate, rebFreq, dfLookBacks, annualTargetVol) {
  vRiskyWgts <- vSelectRisky * 1/(sum(vSelectRisky, na.rm = T) + EPSILON)

  if(sum(vSelectRisky, na.rm = T) > 1) {
    # determine the return range by rebalance frequency and look back months
    xtReturnsSub <- window(xtReturnsAll,
                           start = (signalDate %m-% months(dfLookBacks$Lookbacks[1]) %>% ceiling_date(rebFreq)),
                           end = signalDate)

    # determine weights by portfolio optimization
    port_spec <- portfolio.spec(assets = colnames(xtReturnsSub)) %>%
      add.constraint(type = "weight_sum", min_sum = 0.99, max_sum = 1.01) %>%
      add.constraint(type = "long_only") %>%
      add.objective(type = "return", name = "mean") %>%
      add.objective(type = "risk", name = "StdDev", target = annualTargetVol/sqrt(252))

    rp <- random_portfolios(port_spec, 100, "sample")
    port_optim <- optimize.portfolio(R = xtReturnsSub, portfolio = port_spec,
                                     optimize_method = "random", rp = rp, trace = F)
    # port_optim <- optimize.portfolio(R = xtReturnsSub, portfolio = port_spec, optimize_method = "DEoptim", search_size = 1000, trace = F, traceDE = 0)

    vRiskyWgts <- port_optim$weights/(sum(port_optim$weights, na.rm = T) + EPSILON)
  }

  return(vRiskyWgts)
}


strategy_mvo <- function(strategyName = "Keller",
                                  portfolioName = "MVO2",
                                  backtestStartDate = "1987-05-01",
                                  backtestEndDate = "2021-09-30",
                                  rebalanceFrequency = c("months","weeks"),
                                  signalOffsetDays = 0,
                                  rebalanceOffsetDays = 1,
                                  vRiskySecIDs = c("SPY","TLT","AGG","GLD"),
                                  vSaferSecIDs = NA,
                                  vCanarySecIDs = NA,
                                  numSelectRisky = 4,
                                  numSelectSafer = 1,
                                  vLookBackMonths = c(4),
                                  vLookBackWeights = c(1),
                                  annualTargetVol = 0.12,
                                  transCostPercent = 0.2) {

  sprintf("Simulating Strategy %s, Universe %s", strategyName, portfolioName) %>% print()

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

  set.seed(1000)
  lWeights <- list()
  i <- 0
  # Get returns in 1, 3, 6, 12 month time frames to calculate momentum scores
  # Multiply the returns by corresponding weight to compute the return in a 12 months time frame
  for(idx in firstSignalDateIndex:length(vSignalDates)) {

    i <- i + 1
    signalDate <- vSignalDates[idx]
    rebalanceDate <- vRebalanceDates[idx]

    # Weight Allocation by model
    #########################################################################
    vSelectRisky <- !is.na(xtCumReturnsAll[signalDate,])
    vRiskyWgts <- strategy_mvo_risky_weights(vSelectRisky, xtReturnsAll, signalDate, rebFreq, dfLookBacks, annualTargetVol)

    # create weights tibble with percent risk allocation
    dfWtsSub <- tibble(Date = rebalanceDate, SecurityID = names(vRiskyWgts), Weight = vRiskyWgts) %>%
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
  dfPortfolio <- portfolio_returns(xtReturns, xtWeights, portfolioName, transCostPercent) %>%
    dplyr::filter(Date >= backtestStartDate & Date <= backtestEndDate)

  # Determine weights applicable at the beginning of rebalance period
  dfWeights <- portfolio_weights_at_rebalance(xtWeights, vSignalDates, backtestStartDate, backtestEndDate, rebFreq, vRiskFreeID)

  # Return portfolio equity returns and weights
  return(list(dfPortfolio = dfPortfolio, dfWeights = dfWeights))
}
