
snapshot_field <- function(fieldName, df, numSymbols) {
    if(fieldName %in% colnames(df)) {
        return(c(df[[fieldName]], rep(NA, numSymbols - nrow(df))))
    } else {
        return(NA)
    }
}

snapshot_trade_time <- function(tradeTime, timeZone) {
    if(!is.na(tradeTime)) {
        return(as.POSIXct(tradeTime, tz = "America/New_York", origin = "1970-01-01") %>% as.character())
    } else {
        return(NA)
    }
}

# market_snapshot <- function(vSymbols) {
#     numSymbols <- length(vSymbols)
#     dfSnapshot <- tibble(Symbol = str_replace_all(vSymbols, "\\-", "\\."),
#                          Name = NA, TradeTime = NA, Last = NA, Change = NA, PriceLow = NA, PriceHigh = NA,
#                          YearlyPriceLow = NA, YearlyPriceHigh = NA, MarketCap = NA, PE = NA, Yield = NA)
#     tickerString <- paste(vSymbols, collapse = ",")
#     queryURL <- sprintf("https://query1.finance.yahoo.com/v7/finance/quote?formatted=false&symbols=%s",tickerString)
#     dfSnapshotTemp <- fromJSON(queryURL)$quoteResponse$result
#     if(is.data.frame(dfSnapshotTemp) & nrow(dfSnapshotTemp) > 0) {
#         dfSnapshot$Name <- snapshot_field("longName", dfSnapshotTemp, numSymbols)
#         dfSnapshot$TradeTime <- snapshot_field("regularMarketTime", dfSnapshotTemp, numSymbols)
#         dfSnapshot$Timezone <- snapshot_field("exchangeTimezoneShortName", dfSnapshotTemp, numSymbols)
#         dfSnapshot$Last <- snapshot_field("regularMarketPrice", dfSnapshotTemp, numSymbols)
#         dfSnapshot$Change <- snapshot_field("regularMarketChangePercent", dfSnapshotTemp, numSymbols)
#         dfSnapshot$PriceLow <- snapshot_field("regularMarketDayLow", dfSnapshotTemp, numSymbols)
#         dfSnapshot$PriceHigh <- snapshot_field("regularMarketDayHigh", dfSnapshotTemp, numSymbols)
#         dfSnapshot$YearlyPriceLow <- snapshot_field("fiftyTwoWeekLow", dfSnapshotTemp, numSymbols)
#         dfSnapshot$YearlyPriceHigh <- snapshot_field("fiftyTwoWeekHigh", dfSnapshotTemp, numSymbols)
#         dfSnapshot$MarketCap <- snapshot_field("marketCap", dfSnapshotTemp, numSymbols)
#         dfSnapshot$PE <- snapshot_field("trailingPE", dfSnapshotTemp, numSymbols)
#         dfSnapshot$Yield <- snapshot_field("trailingAnnualDividendYield", dfSnapshotTemp, numSymbols)
#
#         dfSnapshot <- dfSnapshot %>%
#             mutate(TradeTime = map2_chr(TradeTime, Timezone, .f = ~snapshot_trade_time(.x, .y))) %>%
#             mutate(MarketCap = round(MarketCap/1000000000, 2)) %>%
#             mutate(Symbol = str_replace_all(Symbol, "\\.", "\\-")) %>%
#             mutate(Change = ifelse(!is.na(Change), paste0(round(Change, 2),"%"), NA),
#                    PE = round(PE, 2),
#                    PriceLow = sprintf("%.2f", round(PriceLow, 2)),
#                    PriceHigh = sprintf("%.2f", round(PriceHigh, 2)),
#                    YearlyPriceLow = sprintf("%.2f", round(YearlyPriceLow, 2)),
#                    YearlyPriceHigh = sprintf("%.2f", round(YearlyPriceHigh, 2)),
#                    Yield = ifelse(!is.na(Yield), paste0(round(Yield, 4)*100, "%"), NA)) %>%
#             unite(Range.Today, PriceLow, PriceHigh, sep = " - ") %>%
#             unite(Range.52.weeks, YearlyPriceLow, YearlyPriceHigh, sep = " - ") %>%
#             select(-Timezone)
#     }
#     return(dfSnapshot)
# }


market_snapshot <- function(vSymbols) {
    numSymbols <- length(vSymbols)
    dfCols <- tribble(~internalQF, ~yahooQF,
                      "Name", "Name (Long)",
                      "Last", "Last Trade (Price Only)",
                      "Change", "Change in Percent",
                      "Volume", "Volume",
                      "PriceLow", "Days Low",
                      "PriceHigh", "Days High",
                      "YearlyPriceLow", "52-week Low",
                      "YearlyPriceHigh", "52-week High",
                      "MarketCap", "Market Capitalization",
                      "PE", "P/E Ratio",
                      "Yield", "Dividend Yield")

    vColNames <- c("Symbol", "TradeTime", dfCols$internalQF)

    dfSnapshot <- getQuote(toupper(vSymbols), what = yahooQF(dfCols$yahooQF))

    dfSnapshot <- dfSnapshot %>%
        tk_tbl(preserve_index = T) %>%
        magrittr::set_colnames(vColNames) %>%
        mutate(TradeTime = strftime(TradeTime, "%m/%d %H:%M:%S")) %>%
        mutate(MarketCap = round(MarketCap/1e9, 2)) %>%
        mutate(Volume = round(Volume/1e6, 2)) %>%
        mutate(Change = ifelse(!is.na(Change), paste0(round(Change, 2),"%"), NA),
               PE = round(PE, 2),
               PriceLow = sprintf("%.2f", round(PriceLow, 2)),
               PriceHigh = sprintf("%.2f", round(PriceHigh, 2)),
               YearlyPriceLow = sprintf("%.2f", round(YearlyPriceLow, 2)),
               YearlyPriceHigh = sprintf("%.2f", round(YearlyPriceHigh, 2)),
               Yield = ifelse(!is.na(Yield), paste0(round(Yield, 4)*100, "%"), NA)) %>%
        unite(Range.Today, PriceLow, PriceHigh, sep = " - ") %>%
        unite(Range.52.weeks, YearlyPriceLow, YearlyPriceHigh, sep = " - ") %>%
        select(Symbol, everything())

    return(dfSnapshot)
}
