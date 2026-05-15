#PRE: x is a numeric or character/factor vector
#POST: returns the value that has the highest frequency, i.e. mode
find_most_common_value <- function(x) {
    ux <- unique(x)
    ux[which.max(tabulate(match(x, ux)))]
}

# function to find most common values by grouping
most_common_value_by_grouping <- function(dfInput, varsGrouping, varsMode) {
    dfSummary <- dfInput %>%
        select(one_of(c(varsGrouping, varsMode))) %>%
        group_by_at(vars(varsGrouping)) %>%
        summarise_at(vars(varsMode), find_mode)

    return(dfSummary)
}

# function to find median values by grouping
median_by_grouping <- function(dfInput, varsGrouping, varsMedian) {
    dfSummary <- dfInput %>%
        select(one_of(c(varsGrouping, varsMedian))) %>%
        group_by_at(vars(varsGrouping)) %>%
        summarise_at(vars(varsMedian), median, na.rm = T)

    return(dfSummary)
}

# function to change NA values to that passed in the argument
change_na_to <- function(x, value) {x = ifelse(is.na(x), value, x)}
change_na_to_most_common_value <- function(x, value) {x = ifelse(is.na(x), find_most_common_value(x) %>% as.character(), x)}


# Returns a numeric vector of indices matching the rebalance dates
# getRebalanceEndPoints <- function(xtReturns, rebalanceFrequency = c("months","weeks"), rebalanceOffsetDays = 0) {
#
#     vEndPoints <- xts::endpoints(xtReturns, on = rebalanceFrequency[1])
#
#     last_value <- dplyr::last(vEndPoints)
#
#     vEndPoints <- vEndPoints + rebalanceOffsetDays
#     vEndPoints[vEndPoints < 1] <- 1
#     vEndPoints[vEndPoints > last_value] <- last_value
#     vEndPoints <- unique(vEndPoints)
#     return(vEndPoints)
# }


# Returns a numeric vector of indices matching the rebalance dates
# signalOffsetDays - Number of days prior to month end (weekend) when the signal and weights are computed
# rebalanceOffsetDays - Number of days after signal when the trade execution is done
rebalance_endpoints <- function(xtReturns, rebalanceFrequency = c("months","weeks"), signalOffsetDays = 0, rebalanceOffsetDays = 1) {

    lEndPoints <- list()
    vEndPoints <- xts::endpoints(xtReturns, on = rebalanceFrequency[1])
    last_value <- dplyr::last(vEndPoints)

    vSignalEndPoints <- vEndPoints + signalOffsetDays
    vSignalEndPoints[vSignalEndPoints < 1] <- 1
    vSignalEndPoints[vSignalEndPoints > last_value] <- last_value
    vSignalEndPoints[length(vSignalEndPoints)] <- last_value
    vSignalEndPoints <- unique(vSignalEndPoints)

    # Assuming t + 1 execution for signal at t
    vRebalanceEndPoints <- vSignalEndPoints + rebalanceOffsetDays
    vRebalanceEndPoints[vRebalanceEndPoints < 1] <- 1
    vRebalanceEndPoints[vRebalanceEndPoints > last_value] <- last_value
    vRebalanceEndPoints <- unique(vRebalanceEndPoints)

    # drop the last signal end point where two distinct signal end points give the same rebalance end point
    vSignalEndPoints <- vSignalEndPoints[1:length(vRebalanceEndPoints)]

    lEndPoints$Signal <- vSignalEndPoints
    lEndPoints$Rebalance <- vRebalanceEndPoints

    return(lEndPoints)
}


# Get a list of parameters for the strategy
strategy_config <- function(backtestStartDate, backtestEndDate,
                                      rebalanceFrequency, signalOffsetDays, rebalanceOffsetDays,
                                      vRiskySecIDs, vSaferSecIDs, vCanarySecIDs,
                                      numSelectRisky, numSelectSafer,
                                      vLookBackMonths, vLookBackWeights) {
    lParam <- list()

    # Backtest start and end dates
    lParam$backtestStartDate <- backtestStartDate
    lParam$backtestEndDate <- backtestEndDate

    # rebalance frequency and offset
    lParam$rebalanceFrequency <- rebalanceFrequency[1]
    lParam$signalOffsetDays <- signalOffsetDays
    lParam$rebalanceOffsetDays <- rebalanceOffsetDays

    # create a look back tibble
    lParam$maxLookBackMonths <- max(vLookBackMonths)
    lParam$dfLookBacks <- tibble(Lookbacks = vLookBackMonths, Weights = vLookBackWeights)

    # Read any risk free returns
    vRiskFreeRates <- symbols_risk_free()
    lParam$vRiskFreeID <- c(vCanarySecIDs[vCanarySecIDs %in% vRiskFreeRates], vSaferSecIDs[vSaferSecIDs %in% vRiskFreeRates]) %>%
        unique() %>%
        purrr::discard(is.na)

    # Read asset returns
    lParam$vInvestIDs <- c(vRiskySecIDs, vSaferSecIDs) %>% unique() %>% purrr::discard(is.na)
    lParam$vSecIDs <- c(vRiskySecIDs, vSaferSecIDs, vCanarySecIDs) %>% unique() %>% purrr::discard(is.na)

    # read all available equities data including NA values when number of risky securities to select > 5
    # else read equities data where no securities have any NA values
    dfReturns <- db_read_equity_returns(lParam$vSecIDs, removeNAs = numSelectRisky < 5)

    # Combine with risk free returns if needed
    dfReturnsAll <- dfReturns
    if(length(lParam$vRiskFreeID) > 0) {
        dfRiskFree <- db_read_risk_free_rates(lParam$vRiskFreeID) %>% dplyr::filter(Date >= min(dfReturns$Date) & Date <= max(dfReturns$Date))

        # Equities and RiskFree dates don't match so full join in needed
        dfReturnsAll <- dfReturns %>%
            full_join(dfRiskFree, by = "Date") %>%
            mutate_at(all_of(lParam$vSecIDs), ~ replace_na(., 0)) %>%
            arrange(Date)
    }

    # Truncate data from 12 months prior to the backtest start date
    dataStartDate <- as.Date(backtestStartDate) %m-% months(lParam$maxLookBackMonths + 1)
    lParam$dfReturnsAll <- dfReturnsAll %>% dplyr::filter(Date >= dataStartDate) %>% as_tibble()
    lParam$dfCumReturnsAll <- dfReturnsAll %>% returns_cumulative_log() %>% mutate_if(is_bare_double, na.locf, na.rm = F)

    # compute xts objects
    lParam$xtReturnsAll <- tk_xts(lParam$dfReturnsAll, date_var = Date, silent = TRUE)
    lParam$xtCumReturnsAll <- tk_xts(lParam$dfCumReturnsAll, date_var = Date, silent = TRUE)

    # Get rebalance end points
    # lParam$vRebalanceEndPoints <- getRebalanceEndPoints(lParam$xtReturnsAll, lParam$rebalanceFrequency, signalOffsetDays)
    # lParam$vRebalanceDates <- lParam$dfReturnsAll %>% slice(lParam$vRebalanceEndPoints) %>% pull(Date)
    lEndPoints <- rebalance_endpoints(lParam$xtReturnsAll, lParam$rebalanceFrequency, signalOffsetDays, rebalanceOffsetDays)
    lParam$vSignalEndPoints <- lEndPoints$Signal
    lParam$vRebalanceEndPoints <- lEndPoints$Rebalance

    lParam$vRebalanceDates <- lParam$dfReturnsAll %>% slice(lParam$vRebalanceEndPoints) %>% pull(Date)
    lParam$vSignalDates <- lParam$dfReturnsAll %>% slice(lParam$vSignalEndPoints) %>% pull(Date)
    names(lParam$vSignalDates) <- lParam$vRebalanceDates

    # determine the earliest date from which the signal could be computed
    x <- lParam$vSignalDates > (lParam$vSignalDates[1] %m+% months(lParam$maxLookBackMonths))
    lParam$firstSignalDateIndex <- min(which(x == TRUE)) - 1

    return(lParam)
}


# Function to calculate portfolio returns
portfolio_returns <- function(xtReturns, xtWeights, univID, transCostPercent) {

    vRiskFreeRates <- symbols_risk_free()
    vSymbols <- setdiff(colnames(xtReturns), vRiskFreeRates)

    xtWeights <- xtWeights %>% na.omit()

    firstReturnDate <- first(index(xtReturns))
    lastReturnDate <- last(index(xtReturns))
    xtWeights <- xtWeights[index(xtWeights) >= firstReturnDate & index(xtWeights) <= lastReturnDate, ]

    if (nrow(xtWeights) == 0L) {
        stop("No portfolio weights overlap the return series date range.", call. = FALSE)
    }

    firstWeightDate <- first(index(xtWeights))
    xtReturns <- xtReturns[index(xtReturns) >= firstWeightDate, ]

    # calculate monthly turn over
    lPortfolio <- Return.portfolio(R = xtReturns, weights = xtWeights, verbose = TRUE)
    beginWeights <- lPortfolio$BOP.Weight
    endWeights <- lPortfolio$EOP.Weight
    xtTransactions <- beginWeights - lag.xts(endWeights)
    xtTurnOver <- xts(rowSums(abs(xtTransactions[,vSymbols])), order.by=index(xtTransactions))

    # calculate transaction costs
    xtTransCosts <- xtTurnOver * transCostPercent/100
    xtReturnsWithTC <- lPortfolio$returns - xtTransCosts

    dfPortfolio <- xtReturnsWithTC %>% tk_tbl(preserve_index = T) %>%
        set_names(c("Date", univID)) %>%
        mutate(Date = as.Date(Date))

    return(dfPortfolio)
}


# calculate portfolio weights from strategies, using leveraged ETFs or margin
portfolio_weights_from_strategies <- function(dfStrategies, leverageFactor = 1, useMargin = FALSE) {
    dfETFs <- db_read_leveraged_etfs()
    vLevIDs_all <- dfETFs %>% pull(Lev2X)
    names(vLevIDs_all) <- dfETFs %>% pull(SecurityID)

    dfWts <- db_read_strategy_weights(dfStrategies) %>%
        as_tibble() %>%
        mutate(SignalDate = as.Date(SignalDate),
               RebalanceDate = as.Date(RebalanceDate)) %>%
        select(SignalDate, RebalanceDate, SecurityID, Weight) %>%
        group_by(SignalDate, RebalanceDate, SecurityID) %>%
        summarise(Weight = sum(Weight, na.rm = T)/nrow(dfStrategies)) %>%
        ungroup()

    vSecIDs <- dfWts %>% pull(SecurityID) %>% unique() %>% setdiff("Cash")
    vLevIDs <- vLevIDs_all[vSecIDs] %>% unname()

    dfWeights <- dfWts %>% spread(SecurityID, Weight) %>% arrange(SignalDate)
    if(leverageFactor > 1) {
        if(!useMargin) {
            # allocate to leveraged ETFs and recompute weights
            dfWeights <- dfWts %>%
                mutate(LeveragedID = vLevIDs[match(SecurityID, vSecIDs)]) %>%
                mutate(LeveragedWeight = ifelse(is.na(LeveragedID), 0, (leverageFactor - 1) * Weight)) %>%
                mutate(Weight = ifelse(is.na(LeveragedID), Weight, (2 - leverageFactor) * Weight)) %>%
                select(SignalDate, RebalanceDate, S1 = SecurityID, S2 = LeveragedID, W1 = Weight, W2 = LeveragedWeight) %>%
                pivot_longer(!c(SignalDate, RebalanceDate), names_to = c(".value", "ID"), names_pattern = "(.)(.)") %>%
                select(-ID) %>%
                drop_na(S) %>%
                group_by(SignalDate, RebalanceDate, S) %>%
                summarise(W = sum(W, na.rm = T)) %>%
                ungroup() %>%
                spread(S, W) %>%
                arrange(SignalDate)

        } else {
            # compute weights using margin
            dfWeights <- dfWts %>%
                mutate(LeveragedID = "Margin") %>%
                mutate(LeveragedWeight = (1 - leverageFactor) * Weight) %>%
                mutate(Weight = leverageFactor * Weight) %>%
                select(SignalDate, RebalanceDate, S1 = SecurityID, S2 = LeveragedID, W1 = Weight, W2 = LeveragedWeight) %>%
                pivot_longer(!c(SignalDate, RebalanceDate), names_to = c(".value", "ID"), names_pattern = "(.)(.)") %>%
                select(-ID) %>%
                drop_na(S) %>%
                group_by(SignalDate, RebalanceDate, S) %>%
                summarise(W = sum(W, na.rm = T)) %>%
                ungroup() %>%
                spread(S, W) %>%
                arrange(SignalDate) %>%
                mutate(Cash = Cash + Margin) %>%
                select(-Margin) %>%
                mutate(Margin = ifelse(Cash < 0, Cash, 0),
                       Cash = ifelse(Cash < 0, 0, Cash)) %>%
                select(SignalDate, RebalanceDate, Margin, everything())
        }
    }
    return(dfWeights)
}

# coalesce column values when grouped by a grouping variable
coalesce_by_column <- function(df) {
    return(dplyr::coalesce(!!! as.list(df)))
}



.strategy_common_return_date_range <- function(dfStrategies) {
    strategyKeys <- dfStrategies
    requiredHeaders <- c("StrategyID", "UniverseID", "WeightMethod")

    if (!all(requiredHeaders %in% names(strategyKeys))) {
        names(strategyKeys)[seq_along(requiredHeaders)] <- requiredHeaders
    }

    if (!"Identifier" %in% names(strategyKeys)) {
        strategyKeys$Identifier <- paste0("Strategy", seq_len(nrow(strategyKeys)))
    }

    dfStrategyReturns <- db_read_strategy_returns(strategyKeys, removeNAs = FALSE, monthlyReturns = FALSE)
    if (!.db_has_rows(dfStrategyReturns) || ncol(dfStrategyReturns) <= 1L) {
        return(as.Date(c(NA, NA)))
    }

    dfCompleteReturns <- dfStrategyReturns %>%
        dplyr::filter(!dplyr::if_any(dplyr::everything(), ~ is.na(.x)))

    if (nrow(dfCompleteReturns) == 0L) {
        return(as.Date(c(NA, NA)))
    }

    range(as.Date(dfCompleteReturns$Date))
}

# calculate portfolio returns from strategies weights, using leveraged ETFs or margin
portfolio_returns_from_strategies <- function(dfStrategies, univID, leverageFactor = 1, useMargin = FALSE, transCostPercent = 0.2) {

    if(leverageFactor > 1) univID <- glue::glue("{univID}_{leverageFactor}")

    strategyDateRange <- .strategy_common_return_date_range(dfStrategies)

    dfWeights <- portfolio_weights_from_strategies(dfStrategies, leverageFactor, useMargin)
    xtWeights <- dfWeights %>%
        select(-SignalDate) %>%
        group_by(RebalanceDate) %>%
        summarise_all(coalesce_by_column) %>%
        ungroup() %>%
        tk_xts(date_var = RebalanceDate)

    dfDailyReturns <- db_read_equity_returns(colnames(xtWeights))
    returnsDateRange <- analysis_date_range(dfDailyReturns)

    if("CASH" %in% str_to_upper(colnames(xtWeights))) {
        dfDailyReturns <- db_read_risk_free_rates("TBILLS") %>%
            full_join(dfDailyReturns, by = "Date") %>%
            filter(Date >= returnsDateRange[1] & Date <= returnsDateRange[2]) %>%
            rename(Cash = TBILLS) %>%
            mutate_if(is_bare_double, ~ replace_na(.x, 0)) %>%
            arrange(Date)
    }

    if("MARGIN" %in% str_to_upper(colnames(xtWeights))) {
        dfDailyReturns <- db_read_risk_free_rates("MARGIN") %>%
            full_join(dfDailyReturns, by = "Date") %>%
            filter(Date >= returnsDateRange[1] & Date <= returnsDateRange[2]) %>%
            rename(Margin = MARGIN) %>%
            mutate_if(is_bare_double, ~ replace_na(.x, 0)) %>%
            arrange(Date)
    }

    xtReturns <- dfDailyReturns %>% select(Date, one_of(colnames(xtWeights))) %>% tk_xts(date_var = Date)

    dfPortfolioReturns <- portfolio_returns(xtReturns, xtWeights, univID, transCostPercent) %>% tk_tbl(rename_index = Date) %>% drop_na()

    if (!any(is.na(strategyDateRange))) {
        dfPortfolioReturns <- dfPortfolioReturns %>%
            dplyr::filter(Date >= strategyDateRange[1] & Date <= strategyDateRange[2])
    }

    return(dfPortfolioReturns)
}


# Get weights at the beginning of rebalance period
portfolio_weights_at_rebalance <- function(xtWeights, vSignalDates, backtestStartDate, backtestEndDate, rebalanceFrequency, vRiskFreeID) {
    dfWeights <- xtWeights %>%
        tk_tbl(preserve_index = T, rename_index = "RebalanceDate") %>%
        mutate(SignalDate = vSignalDates[as.character(RebalanceDate)]) %>%
        # mutate(Date = ceiling_date(SignalDate, unit = rebalanceFrequency, week_start = 1)) %>%
        # dplyr::filter(Date >= backtestStartDate & Date <= backtestEndDate) %>%
        # select(-Date) %>%
        dplyr::filter(SignalDate >= backtestStartDate & SignalDate <= backtestEndDate) %>%
        gather(SecurityID, Weight, -SignalDate, -RebalanceDate, na.rm = TRUE) %>%
        mutate(SecurityID = ifelse(SecurityID %in% vRiskFreeID, "Cash", SecurityID)) %>%
        select(SignalDate, Date = RebalanceDate, everything())

    return(dfWeights)
}


# Update the strategies returns and weights in the database
strategy_write_results <- function(lSim, strategyID, univID, weightMethod = "EQW") {

    dfWeights <- lSim$dfWeights %>%
        mutate(StrategyID = strategyID,
               UniverseID = univID,
               WeightMethod = weightMethod) %>%
        select(StrategyID, UniverseID, WeightMethod, everything()) %>%
        distinct()

    dfPortfolio <- lSim$dfPortfolio %>%
        mutate(StrategyID = strategyID,
               UniverseID = univID,
               WeightMethod = weightMethod) %>%
        select(StrategyID, UniverseID, WeightMethod, everything()) %>%
        drop_na()

    db_write_strategy_weights(dfWeights)
    db_write_strategy_returns(dfPortfolio)
}

# convert strategy returns to VAMI
strategy_write_index_vami <- function(lSim, univID) {

  dfIndex <- lSim$dfPortfolio %>%
    set_names(c("IndexDate", "Return")) %>%
    mutate(SecurityID = univID) %>%
    mutate(Return = ifelse(is.na(Return), 0, Return)) %>%
    mutate(IndexValue = 100 * exp(cumsum(log(1.0 + Return)))) %>%
    select(SecurityID, IndexDate, IndexValue)

  db_write_index_raw(dfIndex)
}

########################################################################################################################################

# dfResults <- l1$dfPortfolio %>% rename(MomDual = Vanguard) %>%
#     inner_join(l2$dfPortfolio %>% rename(FIP = Vanguard), by = "Date") %>%
#     inner_join(l3$dfPortfolio, by = "Date")
#
# dateRange <- analysis_date_range(dfResults)
#
# dfResults <- db_read_risk_free_rates("TBILLS") %>%
#     full_join(db_read_index_returns("SP500TR"), by = "Date") %>%
#     full_join(dfResults, by = "Date") %>%
#     filter(Date >= dateRange[1] & Date <= dateRange[2]) %>%
#     mutate_if(is_bare_double, ~ replace_na(.x, 0)) %>%
#     arrange(Date)
#
# plot_performance_hc(dfResults)
# returns_calendar(dfResults)
# performance_latest(dfResults, list("ALL", 10, 5, 1))
