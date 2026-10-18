market_snapshot <- function(vSymbols) {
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
