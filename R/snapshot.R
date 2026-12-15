market_snapshot <- function(vSymbols) {
    # Yahoo quote fields. ETFs and mutual funds report netAssets and leave marketCap
    # empty, so netAssets is used for MarketCap with marketCap as the fallback.
    # dividendYield is filled for funds and stocks, and is already in percent.
    dfCols <- tribble(~internalQF, ~yahooField,
                      "Name", "longName",
                      "Last", "regularMarketPrice",
                      "Change", "regularMarketChangePercent",
                      "Volume", "regularMarketVolume",
                      "PriceLow", "regularMarketDayLow",
                      "PriceHigh", "regularMarketDayHigh",
                      "YearlyPriceLow", "fiftyTwoWeekLow",
                      "YearlyPriceHigh", "fiftyTwoWeekHigh",
                      "NetAssets", "netAssets",
                      "MarketCap", "marketCap",
                      "PE", "trailingPE",
                      "Yield", "dividendYield")

    vColNames <- c("Symbol", "TradeTime", dfCols$internalQF)

    dfSnapshot <- getQuote(toupper(vSymbols), what = dfCols$yahooField)

    dfSnapshot <- dfSnapshot %>%
        tk_tbl(preserve_index = T) %>%
        magrittr::set_colnames(vColNames) %>%
        mutate(TradeTime = strftime(TradeTime, "%m/%d %H:%M:%S")) %>%
        mutate(MarketCap = round(dplyr::coalesce(NetAssets, MarketCap)/1e9, 2)) %>%
        select(-NetAssets) %>%
        mutate(Volume = round(Volume/1e6, 2)) %>%
        mutate(Change = ifelse(!is.na(Change), paste0(round(Change, 2),"%"), NA),
               PE = round(PE, 2),
               PriceLow = sprintf("%.2f", round(PriceLow, 2)),
               PriceHigh = sprintf("%.2f", round(PriceHigh, 2)),
               YearlyPriceLow = sprintf("%.2f", round(YearlyPriceLow, 2)),
               YearlyPriceHigh = sprintf("%.2f", round(YearlyPriceHigh, 2)),
               Yield = ifelse(!is.na(Yield), paste0(round(Yield, 2), "%"), NA)) %>%
        unite(Range.Today, PriceLow, PriceHigh, sep = " - ") %>%
        unite(Range.52.weeks, YearlyPriceLow, YearlyPriceHigh, sep = " - ") %>%
        select(Symbol, everything())

    return(dfSnapshot)
}
