# Read data for testing
db_read_test_data <- function() {
    db_read_benchmark_returns(c("SP500TR", "R2000TR", "ACWX", "BTOP50"))
}

# Read Benchmarks Data
db_read_benchmark_returns <- function(vBenchmarks, tableName = "BenchmarksData", removeNAs = TRUE) {
    queryString <- .db_select_security_query(tableName, vBenchmarks)
    df <- .db_read_query(queryString)

    if (.db_has_rows(df)) {
        df <- df %>%
            tidyr::pivot_wider(names_from = SecurityID, values_from = MonthlyReturn) %>%
            dplyr::mutate(Date = as.Date(as.character(MonthlyDate))) %>%
            dplyr::arrange(Date) %>%
            dplyr::select(dplyr::any_of(c("Date", vBenchmarks)))

        if (removeNAs) {
            df <- tidyr::drop_na(df)
        }
    }

    df
}


# Read Equities Data
db_read_equity_returns <- function(vEquities, tableName = "EquitiesData", removeNAs = TRUE) {
    queryString <- .db_select_security_query(
        tableName,
        vEquities,
        columns = "SecurityID, DailyDate, DailyReturn"
    )
    df <- .db_read_query(queryString)

    if (.db_has_rows(df)) {
        df <- df %>%
            tidyr::pivot_wider(names_from = SecurityID, values_from = DailyReturn) %>%
            dplyr::mutate(Date = as.Date(as.character(DailyDate))) %>%
            dplyr::arrange(Date) %>%
            dplyr::select(dplyr::any_of(c("Date", vEquities)))

        if (removeNAs) {
            df <- tidyr::drop_na(df)
        }
    }

    df
}


# Read Query Data
db_read_query <- function(queryString) {
    .db_read_query(queryString)
}


# get leveraged equities symbols
db_read_leveraged_etfs <- function() {
    db_read_query("SELECT * FROM EquitiesLeveraged;")
}


# Read CapitalGainsData
db_read_capital_gains <- function(vSecurities, tableName = "CapitalGainsData") {
    queryString <- .db_select_security_query(tableName, vSecurities)
    df <- .db_read_query(queryString)

    if (.db_has_rows(df)) {
        df <- df %>%
            dplyr::mutate(Date = as.Date(as.character(DailyDate))) %>%
            dplyr::group_by(SecurityID) %>%
            dplyr::arrange(Date) %>%
            dplyr::ungroup() %>%
            dplyr::select(SecurityID, Date, CapitalGain) %>%
            tibble::as_tibble()
    }

    df
}


# Read Equities Universe
db_read_equity_universe <- function(strategyID, univID) {
    strategyID <- .db_escape_sql_literal(strategyID)
    univID <- .db_escape_sql_literal(univID)
    queryString <- paste0("EXEC usp_GetEquitiesUniverse '", strategyID, "','", univID, "'")

    tryCatch(
        db_read_query(queryString),
        error = function(e) {
            msg <- conditionMessage(e)
            if (grepl("Invalid object name 'Strategies'", msg, fixed = TRUE)) {
                stop(
                    paste(
                        "usp_GetEquitiesUniverse failed because SQL Server cannot find object 'Strategies'.",
                        "The R call is valid; the stored procedure or database schema needs to be repaired.",
                        "Inspect the procedure with: EXEC sp_helptext 'usp_GetEquitiesUniverse';",
                        "Then recreate the missing dbo.Strategies table/view or update the procedure to the current schema.",
                        sep = "\n"
                    ),
                    call. = FALSE
                )
            }
            stop(e)
        }
    )
}

# Read multiple strategy equity universes from a strategy key table.
db_read_strategy_equity_universes <- function(dfStrategies,
                                               secType = "Equity",
                                               strategy_col = "StrategyID",
                                               universe_col = "UniverseID",
                                               identifier_col = "Identifier") {
    required_cols <- c(strategy_col, universe_col)
    missing_cols <- setdiff(required_cols, names(dfStrategies))
    if (length(missing_cols) > 0L) {
        stop("dfStrategies is missing required column(s): ", paste(missing_cols, collapse = ", "), call. = FALSE)
    }

    identifiers <- if (!is.null(identifier_col) && identifier_col %in% names(dfStrategies)) {
        dfStrategies[[identifier_col]]
    } else {
        dfStrategies[[universe_col]]
    }

    strategy_keys <- tibble::tibble(
        StrategyID = as.character(dfStrategies[[strategy_col]]),
        UniverseID = as.character(dfStrategies[[universe_col]]),
        Identifier = as.character(identifiers)
    )

    df <- purrr::pmap_dfr(strategy_keys, function(StrategyID, UniverseID, Identifier) {
        db_read_equity_universe(StrategyID, UniverseID) %>%
            dplyr::mutate(Model = Identifier)
    })

    if (!.db_has_rows(df)) {
        return(df)
    }

    if (!is.null(secType) && "SecType" %in% names(df)) {
        df <- df %>% dplyr::filter(.data$SecType == secType)
    }

    if ("NumRecords" %in% names(df) && !"Records" %in% names(df)) {
        df <- df %>% dplyr::rename(Records = .data$NumRecords)
    }

    range_cols <- character(0)
    if (all(c("SecurityID", "LastDate") %in% names(df))) {
        range_cols <- names(df)[match("SecurityID", names(df)):match("LastDate", names(df))]
    }

    df %>%
        dplyr::distinct() %>%
        dplyr::select(
            dplyr::any_of(c("Model", range_cols, "Records")),
            dplyr::everything(),
            -dplyr::any_of(c("YahooReqID", "ProductCurrency"))
        )
}


# Read IndexRawData
db_read_index_raw <- function(vSecurities, tableName = "IndexRawData") {
    queryString <- .db_select_security_query(tableName, vSecurities)
    df <- .db_read_query(queryString)

    if (.db_has_rows(df)) {
        df <- df %>%
            tidyr::pivot_wider(names_from = SecurityID, values_from = IndexValue) %>%
            dplyr::mutate(Date = as.Date(as.character(IndexDate))) %>%
            dplyr::select(dplyr::any_of(c("Date", vSecurities))) %>%
            dplyr::arrange(Date) %>%
            .db_drop_all_na_series_rows(vSecurities) %>%
            tibble::as_tibble()
    }

    df
}


# Convert IndexRawData to returns
db_read_index_returns <- function(vSecurities,
                               tableName = "IndexRawData",
                               startDate = "1920-01-01",
                               endDate = "2100-01-01") {
    df <- db_read_index_raw(vSecurities, tableName = tableName)

    if (.db_has_rows(df)) {
        df <- df %>%
            dplyr::filter(Date >= as.Date(startDate) & Date <= as.Date(endDate)) %>%
            tidyr::pivot_longer(cols = -Date, names_to = "SecurityID", values_to = "IndexValue") %>%
            tidyr::drop_na(IndexValue) %>%
            dplyr::group_by(SecurityID) %>%
            dplyr::arrange(Date) %>%
            dplyr::mutate(Return = IndexValue / dplyr::lag(IndexValue) - 1) %>%
            dplyr::select(-IndexValue) %>%
            tidyr::pivot_wider(names_from = SecurityID, values_from = Return) %>%
            dplyr::select(dplyr::any_of(c("Date", vSecurities))) %>%
            .db_drop_all_na_series_rows(vSecurities) %>%
            tibble::as_tibble()
    }

    df
}


# Read Futures Data
db_read_futures <- function(secID, tableName = "FuturesData", removeNAs = TRUE) {
    tableName <- .db_validate_identifier(tableName, "tableName")
    secID <- .db_escape_sql_literal(secID)
    queryString <- glue::glue("SELECT * FROM {tableName} WHERE SecurityID = '{secID}'")

    df <- .db_read_query(queryString)

    if (.db_has_rows(df)) {
        df <- df %>%
            dplyr::mutate(DailyDate = as.Date(as.character(DailyDate))) %>%
            dplyr::rename(Date = DailyDate) %>%
            dplyr::arrange(Date) %>%
            tibble::as_tibble()

        if (removeNAs) {
            df <- tidyr::drop_na(df)
        }
    }

    df
}


# Read Futures Universe
db_read_futures_universe <- function(univID) {
    univID <- .db_escape_sql_literal(univID)
    db_read_query(paste0("EXEC usp_GetFuturesUniverse '", univID, "'"))
}


# Read FXRates Data
db_read_fx_rates <- function(vSecurities, tableName = "FXRatesData") {
    queryString <- .db_select_security_query(
        tableName,
        vSecurities,
        columns = "SecurityID, DailyDate, DailyFXRate"
    )
    df <- .db_read_query(queryString)

    if (.db_has_rows(df)) {
        df <- df %>%
            tidyr::pivot_wider(names_from = SecurityID, values_from = DailyFXRate) %>%
            tidyr::drop_na() %>%
            dplyr::mutate(Date = as.Date(as.character(DailyDate))) %>%
            dplyr::select(dplyr::any_of(c("Date", vSecurities))) %>%
            dplyr::arrange(Date) %>%
            tibble::as_tibble()
    }

    df
}


# Read RiskFreeRates Data
db_read_risk_free_rates <- function(vSecurities, tableName = "RiskFreeRatesData") {
    queryString <- .db_select_security_query(
        tableName,
        vSecurities,
        columns = "SecurityID, DailyDate, DailyReturn"
    )
    df <- .db_read_query(queryString)

    if (.db_has_rows(df)) {
        df <- df %>%
            tidyr::pivot_wider(names_from = SecurityID, values_from = DailyReturn) %>%
            tidyr::drop_na() %>%
            dplyr::mutate(Date = as.Date(as.character(DailyDate))) %>%
            dplyr::select(dplyr::any_of(c("Date", vSecurities))) %>%
            dplyr::arrange(Date) %>%
            tibble::as_tibble()
    }

    df
}


# Read Strategies Returns
db_read_strategy_returns <- function(dfStrategies, removeNAs = TRUE, monthlyReturns = TRUE) {
    .db_with_connection(function(dbhandle) {
        dfReturns <- NULL

        for (i in seq_len(nrow(dfStrategies))) {
            strategyID <- toupper(.db_escape_sql_literal(dfStrategies$StrategyID[i]))
            univID <- toupper(.db_escape_sql_literal(dfStrategies$UniverseID[i]))
            wgtMethod <- toupper(.db_escape_sql_literal(dfStrategies$WeightMethod[i]))
            identifier <- dfStrategies$Identifier[i]

            queryString <- paste0(
                "SELECT PortfolioDate, PortfolioReturn FROM StrategiesReturns ",
                "WHERE UPPER(StrategyID) = '", strategyID,
                "' AND UPPER(UniverseID) = '", univID,
                "' AND UPPER(WeightMethod) = '", wgtMethod, "'"
            )

            df <- RODBC::sqlQuery(dbhandle, queryString, stringsAsFactors = FALSE)

            if (.db_has_rows(df)) {
                df <- df %>% magrittr::set_names(c("Date", identifier))

                if (is.null(dfReturns)) {
                    dfReturns <- df
                } else {
                    dfReturns <- dfReturns %>%
                        dplyr::full_join(df, by = "Date") %>%
                        dplyr::arrange(Date)
                }
            }
        }

        if (!.db_has_rows(dfReturns)) {
            return(dfReturns)
        }

        dfReturns <- dfReturns %>%
            dplyr::arrange(Date) %>%
            dplyr::mutate(Date = as.Date(Date))

        if (monthlyReturns) {
            dfReturns <- returns_monthly(dfReturns)
            if (removeNAs) {
                dfReturns <- tidyr::drop_na(dfReturns)
            }
        } else {
            dfReturns <- dfReturns %>%
                dplyr::filter(!(dplyr::if_all(dplyr::where(rlang::is_bare_double), ~ is.na(.x))))
        }

        dfReturns
    })
}


# Read Strategies Weights
db_read_strategy_weights <- function(dfStrategies) {
    vPrimaryKeyHeaders <- c("StrategyID", "UniverseID", "WeightMethod")
    colnames(dfStrategies) <- vPrimaryKeyHeaders

    .db_with_connection(function(dbhandle) {
        dfWeights <- NULL

        for (i in seq_len(nrow(dfStrategies))) {
            strategyID <- toupper(.db_escape_sql_literal(dfStrategies$StrategyID[i]))
            univID <- toupper(.db_escape_sql_literal(dfStrategies$UniverseID[i]))
            wgtMethod <- toupper(.db_escape_sql_literal(dfStrategies$WeightMethod[i]))

            queryString <- paste0(
                "SELECT StrategyID, UniverseID, WeightMethod, SignalDate, RebalanceDate, SecurityID, Weight ",
                "FROM StrategiesWeights WHERE UPPER(StrategyID) = '", strategyID,
                "' AND UPPER(UniverseID) = '", univID,
                "' AND UPPER(WeightMethod) = '", wgtMethod, "'"
            )

            df <- RODBC::sqlQuery(dbhandle, queryString, stringsAsFactors = FALSE)
            if (.db_has_rows(df)) {
                df <- df %>%
                    dplyr::select(StrategyID, UniverseID, WeightMethod, SignalDate, RebalanceDate, SecurityID, Weight) %>%
                    dplyr::arrange(SignalDate)
            }

            dfWeights <- dplyr::bind_rows(dfWeights, df)
        }

        dfWeights
    })
}
