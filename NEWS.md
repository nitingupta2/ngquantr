# ngquantr 1.6.0

* Requires 'nglib' >= 1.6.0 (was 1.5.0), so its new `eda_plot_composition()`,
  and the `feature_cat` argument of `eda_plot_trend()` that draws one line per
  category, are available after `library(ngquantr)`.

# ngquantr 1.5.0

* Requires 'nglib' >= 1.5.0 (was 1.4.0), so its new EDA plots
  `eda_plot_rate()`, `eda_plot_density_by_class()` and `eda_plot_trend()` are
  available after `library(ngquantr)`, along with its corrected
  `eda_plot_stacked_bar()` proportions. All other dependencies were already at
  their current releases.

# ngquantr 1.4.0

* `market_snapshot()` fills `MarketCap` and `Yield` for ETFs and mutual funds.
  `MarketCap` is Yahoo's `netAssets`, falling back to `marketCap` (stocks and
  crypto), and `Yield` is Yahoo's `dividendYield` instead of
  `trailingAnnualDividendYield`, which Yahoo mostly leaves empty for funds.
* Works with 'highcharter' 12.6.0, which is now the minimum version. Under it
  ngquantr failed to load, because `hc_theme_smpl()` was removed; the
  highcharter theme now uses `hc_theme("smpl")`, and `plot_performance_hc()`
  uses `hc_yAxis()` in place of the removed `hc_yAxis_multiples()`.
* `plot_performance_hc()` no longer links each drawdown series to its
  cumulative-return series, because Highcharts 12 rebased the linked drawdowns
  as percentages, showing values such as -5000%. Clicking a strategy in the
  legend still shows or hides both of its lines.
* Every non-base dependency in DESCRIPTION now has a minimum version, set to
  the version this release was tested with.
* Requires 'nglib' >= 1.4.0, and with it R >= 4.2.0 (was 4.1.0) and
  'purrr' >= 1.3.0, matching nglib's own requirements.
* Labels in the highcharter plots (`*_hc()`) are larger and no longer depend
  on the page. Highcharts 12 sizes text relative to the page's root font, so
  in R Markdown and Shiny pages (root font 10px) axis labels had shrunk to
  8px and correlation and ranking box labels to 7px. Labels, axis titles,
  legends, tooltips and range-selector buttons are now 13px (11px in
  `plot_correlations_hc()` and `plot_correlation_confidence_intervals_hc()`)
  and titles 20px everywhere. `hc_theme_quant` uses the same sizes.

# ngquantr 1.3.0

* ngquantr now depends on its sibling package 'nglib' (>= 1.3.0), which is
  attached with it. The following were removed from ngquantr because 'nglib'
  provides them under the same names, usually with more features:
  * Themes: `theme_quant()`, `set_theme_quant()`, `theme_poster()`,
    `set_theme_poster()`, `update_font_defaults()`.
  * Palettes and scales: `get_palettes()`, `quant_pal()`, `test_pal()`,
    `plot_colors()`, `convert_mm_to_pts()`, `scale_color_quant()`,
    `scale_fill_quant()`, `scale_color_quant_manual()`,
    `scale_fill_quant_manual()`.
  * EDA plots: all `eda_plot_*()` functions and `plot_correlations_gg()`.
  * Data helpers: `find_mode()`, `find_most_common_value()`, `%notin%`,
    `change_na_to()`, `change_na_to_most_common_value()`,
    `median_by_grouping()`, `most_common_value_by_grouping()`,
    `significant_digits()`, `pct_diff_lagging()`, `pct_diff_leading()`,
    `nearest_multiple()`, `correlation_reorder_matrix()`.
* `plot_correlations_gg()` (now from 'nglib') ignores non-numeric columns,
  including `Date`, and uses pairwise-complete observations.
* `eda_plot_heatmap()` (now from 'nglib') greys out cells with fewer than 10
  rows; use `minCount = 1` for the previous coloring.
* Removed the unused `snapshot_field()` and `snapshot_trade_time()`, which
  only served a commented-out version of `market_snapshot()`.
* 'gplots', 'ggridges', 'visdat', 'grDevices' and 'graphics' are no longer
  direct dependencies ('ggridges' is still attached through 'nglib').
* The maintainer email is now the GitHub noreply address.
