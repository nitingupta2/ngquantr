# write Strategies returns data to DB
db_write_strategy_returns <- function(df, tableName = "StrategiesReturns") {
    vTblHeader <- c("StrategyID", "UniverseID", "WeightMethod", "PortfolioDate", "PortfolioReturn")
    colnames(df) <- vTblHeader

    df <- df %>%
        dplyr::mutate(
            StrategyID = as.character(StrategyID),
            UniverseID = as.character(UniverseID),
            WeightMethod = as.character(WeightMethod),
            PortfolioDate = as.Date(as.character(PortfolioDate)),
            PortfolioReturn = as.numeric(as.character(PortfolioReturn))
        )

    print(glue::glue("Updating {nrow(df)} rows in {tableName}"))

    colTypes <- .db_named_col_types(
        c("varchar(20)", "varchar(20)", "varchar(5)", "date", "decimal(10,8)"),
        vTblHeader
    )

    invisible(.db_write_temp_merge(
        df,
        colTypes,
        "EXEC usp_UpdateStrategiesReturns;",
        saveArgs = list(nastring = "NULL")
    ))
}


# write Strategies Weights to DB
db_write_strategy_weights <- function(df, tableName = "StrategiesWeights") {
    vTblHeader <- c("StrategyID", "UniverseID", "WeightMethod", "SignalDate", "RebalanceDate", "SecurityID", "Weight")
    colnames(df) <- vTblHeader

    df <- df %>%
        dplyr::mutate(
            StrategyID = as.character(StrategyID),
            UniverseID = as.character(UniverseID),
            WeightMethod = as.character(WeightMethod),
            SignalDate = as.Date(as.character(SignalDate)),
            RebalanceDate = as.Date(as.character(RebalanceDate)),
            SecurityID = as.character(SecurityID),
            Weight = as.numeric(as.character(Weight))
        )

    print(glue::glue("Updating {nrow(df)} rows in {tableName}"))

    colTypes <- .db_named_col_types(
        c("varchar(20)", "varchar(20)", "varchar(5)", "date", "date", "varchar(10)", "decimal(5,4)"),
        vTblHeader
    )

    invisible(.db_write_temp_merge(
        df,
        colTypes,
        "EXEC usp_UpdateStrategiesWeights;",
        saveArgs = list(nastring = "NULL")
    ))
}


# write Benchmarks data
db_write_benchmark_returns <- function(df, tableName = "BenchmarksData") {
    vTblHeader <- c("SecurityID", "MonthlyDate", "MonthlyReturn")
    colnames(df) <- vTblHeader

    df <- df %>%
        dplyr::mutate(
            SecurityID = as.character(SecurityID),
            MonthlyDate = as.Date(as.character(MonthlyDate)),
            MonthlyReturn = as.numeric(as.character(MonthlyReturn))
        )

    print(paste("Merging", nrow(df), "rows to", tableName))

    colTypes <- .db_named_col_types(
        c("varchar(10)", "date", "decimal(11,8)"),
        vTblHeader
    )

    invisible(.db_write_temp_merge(
        df,
        colTypes,
        "EXEC usp_MergeBenchmarksData;",
        saveArgs = list(test = FALSE, verbose = FALSE)
    ))
}


# write Equities data
db_write_equity_prices <- function(df, tableName = "EquitiesData") {
    vTblHeader <- c(
        "SecurityID", "DailyDate", "DailyReturn", "PriceOpen", "PriceHigh",
        "PriceLow", "PriceClose", "Volume", "PriceAdjClose"
    )
    colnames(df) <- vTblHeader

    df <- df %>%
        dplyr::mutate(
            SecurityID = as.character(SecurityID),
            DailyDate = as.Date(as.character(DailyDate)),
            DailyReturn = as.numeric(as.character(DailyReturn)),
            PriceOpen = as.numeric(as.character(PriceOpen)),
            PriceHigh = as.numeric(as.character(PriceHigh)),
            PriceLow = as.numeric(as.character(PriceLow)),
            PriceClose = as.numeric(as.character(PriceClose)),
            Volume = as.numeric(as.character(Volume)),
            PriceAdjClose = as.numeric(as.character(PriceAdjClose))
        )

    print(paste("Merging", nrow(df), "records to", tableName))

    colTypes <- .db_named_col_types(
        c(
            "varchar(10)", "date", "decimal(10,8)", "decimal(15,8)", "decimal(15,8)",
            "decimal(15,8)", "decimal(15,8)", "bigint", "decimal(15,8)"
        ),
        vTblHeader
    )

    invisible(.db_write_temp_merge(
        df,
        colTypes,
        "EXEC usp_MergeEquitiesData;",
        saveArgs = list(verbose = FALSE)
    ))
}


# write Risk Free Rates Data
db_write_risk_free_rates <- function(df, tableName = "RiskFreeRatesData") {
    vTblHeader <- c("SecurityID", "DailyDate", "DailyReturn", "AnnualReturn")
    colnames(df) <- vTblHeader

    df <- df %>%
        dplyr::mutate(
            SecurityID = as.character(SecurityID),
            DailyDate = as.Date(as.character(DailyDate)),
            DailyReturn = as.numeric(as.character(DailyReturn)),
            AnnualReturn = as.numeric(as.character(AnnualReturn))
        )

    print(paste("Merging", nrow(df), "rows to", tableName))

    colTypes <- .db_named_col_types(
        c("varchar(10)", "date", "decimal(13,12)", "decimal(6,4)"),
        vTblHeader
    )

    invisible(.db_write_temp_merge(
        df,
        colTypes,
        "EXEC usp_MergeRiskFreeRatesData;",
        saveArgs = list(test = FALSE, verbose = FALSE)
    ))
}


# write FX Rates Data
db_write_fx_rates <- function(df, tableName = "FXRatesData") {
    vTblHeader <- c("SecurityID", "DailyDate", "DailyFXRate")
    colnames(df) <- vTblHeader

    df <- df %>%
        dplyr::mutate(
            SecurityID = as.character(SecurityID),
            DailyDate = as.Date(as.character(DailyDate)),
            DailyFXRate = as.numeric(as.character(DailyFXRate))
        )

    print(paste("Merging", nrow(df), "rows to", tableName))

    colTypes <- .db_named_col_types(
        c("varchar(10)", "date", "decimal(10,4)"),
        vTblHeader
    )

    invisible(.db_write_temp_merge(
        df,
        colTypes,
        "EXEC usp_MergeFXRatesData;",
        saveArgs = list(test = FALSE, verbose = FALSE)
    ))
}


# write Index Raw Data
db_write_index_raw <- function(df, tableName = "IndexRawData") {
    vTblHeader <- c("SecurityID", "IndexDate", "IndexValue")
    colnames(df) <- vTblHeader

    df <- df %>%
        dplyr::mutate(
            SecurityID = as.character(SecurityID),
            IndexDate = as.Date(as.character(IndexDate)),
            IndexValue = as.numeric(as.character(IndexValue))
        )

    print(paste("Merging", nrow(df), "rows to", tableName))

    colTypes <- .db_named_col_types(
        c("varchar(10)", "date", "decimal(11,4)"),
        vTblHeader
    )

    invisible(.db_write_temp_merge(
        df,
        colTypes,
        "EXEC usp_MergeIndexRawData;",
        saveArgs = list(test = FALSE, verbose = FALSE)
    ))
}


# write Capital Gains Data
db_write_capital_gains <- function(df, tableName = "CapitalGainsData") {
    vTblHeader <- c("SecurityID", "DailyDate", "CapitalGain")
    colnames(df) <- vTblHeader

    df <- df %>%
        dplyr::mutate(
            SecurityID = as.character(SecurityID),
            DailyDate = as.Date(as.character(DailyDate)),
            CapitalGain = as.numeric(as.character(CapitalGain))
        )

    print(paste("Merging", nrow(df), "rows to", tableName))

    colTypes <- .db_named_col_types(
        c("varchar(10)", "date", "decimal(11,8)"),
        vTblHeader
    )

    invisible(.db_write_temp_merge(
        df,
        colTypes,
        "EXEC usp_MergeCapitalGainsData;",
        saveArgs = list(test = FALSE, verbose = FALSE)
    ))
}


# write Futures data
db_write_futures <- function(dfFut, secID, sectorID, tableName = "FuturesData") {
    d <- dfFut$Date
    dt <- as.Date(d)
    h <- as.numeric(dfFut$High)
    l <- as.numeric(dfFut$Low)
    s <- as.numeric(dfFut$Close)
    s1 <- c(NaN, s[-length(s)])
    vol <- as.numeric(dfFut$Volume)
    oi <- as.numeric(dfFut$Open.Interest)

    if (sectorID == "RATE") {
        rs <- (s - s1) / 100
        rs <- replace(rs, 1, 0)
        ih <- h
        il <- l
        ic <- s
    } else {
        rs <- (s / s1 - 1)
        rs <- replace(rs, 1, 0)
        prs <- rs * 100
        ic <- cumsum(prs)
        ic1 <- c(0, ic[-length(ic)])
        rh <- (h / s1 - 1)
        rh <- replace(rh, 1, 0)
        prh <- rh * 100
        ih <- prh + ic1
        rl <- (l / s1 - 1)
        rl <- replace(rl, 1, 0)
        prl <- rl * 100
        il <- prl + ic1
    }

    df <- dfFut %>%
        tidyr::unite("Contract", Symbol, Numeric.Delivery.Month, sep = "_") %>%
        dplyr::mutate(
            SecurityID = secID,
            Contract = replace_by_month_char(Contract),
            DailyDate = dt,
            DailyReturn = significant_digits(rs),
            IndexHigh = significant_digits(ih),
            IndexLow = significant_digits(il),
            IndexClose = significant_digits(ic),
            Volume = vol,
            OpenInterest = oi
        ) %>%
        dplyr::select(SecurityID, Contract, DailyDate, DailyReturn, IndexHigh, IndexLow, IndexClose, Volume, OpenInterest)

    print(paste("Merging", nrow(df), "records of", secID, "to", tableName))

    colTypes <- .db_named_col_types(
        c(
            "varchar(10)", "varchar(10)", "date", "decimal(10,8)",
            "decimal(15,8)", "decimal(15,8)", "decimal(15,8)", "int", "int"
        ),
        c("SecurityID", "Contract", "DailyDate", "DailyReturn", "IndexHigh", "IndexLow", "IndexClose", "Volume", "OpenInterest")
    )

    invisible(.db_write_temp_merge(
        df,
        colTypes,
        "EXEC usp_MergeFuturesData;",
        saveArgs = list(verbose = FALSE)
    ))
}
