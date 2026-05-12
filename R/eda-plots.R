
## UNIVARIATE: Numerical
## POST: plot histograms of numerical features as facets
eda_plot_histograms <- function(dfInput, vFeaturesNum, nBins = 30, nCols = NULL,
                           xLog = FALSE, xLabelsScale = waiver(),
                           eda_plot_density = FALSE,
                           plotTitle = "Distributions of numerical features") {

    df <- dfInput %>%
        select(one_of(vFeaturesNum)) %>%
        gather(key = "feature", value = "value") %>%
        group_by(feature) %>%
        drop_na()

    plotTitle <- ifelse(length(vFeaturesNum) == 1,
                        ifelse(xLog, glue::glue("Distribution of {vFeaturesNum} (log scale)"), glue::glue("Distribution of {vFeaturesNum}")),
                        plotTitle)

    if(eda_plot_density) {
        p <- ggplot(data = df, aes(x = value)) +
            geom_density(color = "#F37735") +
            labs(title = plotTitle, x = "")
    } else {
        p <- ggplot(data = df, aes(x = value)) +
            geom_histogram(bins = nBins, color = "white", fill = "#F37735") +
            labs(title = plotTitle, x = "")
    }

    if(length(vFeaturesNum) > 1) {
        p <- p + facet_wrap(~feature, scales = "free", ncol = nCols)
    } else {
        p <- p + labs(x = vFeaturesNum)
    }

    if(xLog) {
        p <- p + scale_x_log10(labels = xLabelsScale)
    }

    return(p)
}

## UNIVARIATE: Categorical
## POST: create column plot of a categorical feature ordered by its categories
eda_plot_column <- function(dfInput, feature_cat) {

    df <- data.frame(x = dfInput[[feature_cat]]) %>%
        count(x) %>%
        mutate(x = if(is.ordered(x)) {x} else {fct_reorder(x, n)})

    p <- ggplot(df, aes(x = x, y = n, fill = x)) +
        geom_col(color = "white") +
        scale_fill_quant(palette = "metro", guide = "none") +
        coord_flip() +
        labs(title = feature_cat, x = "", y = "") +
        theme(plot.title = element_text(size = 14))

    return(p)
}


## UNIVARIATE: Missing values
## POST: column plot of missing values by variable type with counts
eda_plot_missing_counts <- function(dfInput) {
    vColClass <- map_chr(dfInput, function(Z) class(Z)[1])

    dfMissing <- dfInput %>%
        gather(feature, value) %>%
        group_by(feature) %>%
        summarise(n = n(),
                  na_count = sum(is.na(value)),
                  perc_na = na_count*100/n) %>%
        mutate(feature_class = vColClass[feature]) %>%
        dplyr::filter(na_count > 0) %>%
        ungroup() %>%
        arrange(desc(na_count)) %>%
        mutate(feature = fct_reorder(feature, na_count))

    if(nrow(dfMissing) > 0) {
        p <- ggplot(dfMissing, aes(x = feature, y = na_count)) +
            geom_col(aes(fill = feature_class)) +
            # geom_text(aes(label = na_count), hjust = -0.1, size = rel(3)) +
            geom_label(aes(label = na_count), hjust = -0.1, size = 2.8) +
            expand_limits(y = c(0, 1.2*max(dfMissing$na_count))) +
            scale_fill_quant(palette = "metro", name = "Type") +
            coord_flip() +
            labs(title = "Missing values",
                 x = "",
                 y = "count of NAs")

        return(p)
    } else {
        print("No missing values in dataset")
    }
}


## UNIVARIATE: Missing values
## POST: visdat plot of missing values by variable type
eda_plot_missing_values <- function(dfInput, plotTitle = NULL) {
    if(is.null(plotTitle)) plotTitle <- "Missing values"

    p <- visdat::vis_dat(dfInput) +
        theme_quant() +
        theme(panel.border = element_rect(color = "white")) +
        theme(axis.text.x = element_text(angle = 45, hjust = 0)) +
        labs(title = plotTitle)
    return(p)
}


## UNIVARIATE: Numeric
## POST: create Normal-QQ plot of a residual sample
eda_plot_normal_qq <- function(dfInput, feature_sample) {

    df <- data.frame(x = dfInput[[feature_sample]])

    p <- ggplot(df, aes(sample = x)) +
        stat_qq() +
        stat_qq_line() +
        labs(title = "Normal Q-Q", x = "Theoretical Quantiles", y = "Standardized Residuals") +
        theme(plot.title = element_text(size = 14))

    return(p)
}


## BIVARIATE: Numerical-Numerical
## POST: scatter plots of numerical features w.r.t. a single numerical feature plotted as factors
eda_plot_scatter <- function(dfInput, vFeaturesNum, feature_y, alpha = 0.3, add_lm = T,
                        xLog = F, xLimits = NULL, xLabelsScale = waiver(),
                        yLog = F, yLimits = NULL, yLabelsScale = waiver()) {

    vFeaturesUnique <- unique(c(vFeaturesNum, feature_y))

    df <- dfInput %>%
        select(one_of(vFeaturesUnique)) %>%
        gather(-!!sym(feature_y), key = "feature", value = "x") %>%
        set_names(c("y", "feature", "x"))

    p <- ggplot(df, aes(x = x, y = y)) +
        geom_point(color = "#00AEDB", alpha = alpha) +
        scale_color_quant(palette = "metro") +
        labs(x = "")

    if(add_lm) {
        p <- p + geom_smooth(method = "lm", se = F, color = "#D11141")
    }

    if(xLog & length(vFeaturesNum) == 1) {
        p <- p +
            scale_x_log10(name = glue::glue("{vFeaturesNum} (log scale)"), limits = xLimits, labels = xLabelsScale)
    }

    if(yLog) {
        p <- p +
            scale_y_log10(name = glue::glue("{feature_y} (log scale)"), limits = yLimits, labels = yLabelsScale) +
            labs(title = glue::glue("Scatterplots of {feature_y} w.r.t numerical features"))
    } else {
        p <- p +
            scale_y_continuous(name = feature_y, limits = yLimits, labels = yLabelsScale) +
            labs(title = glue::glue("Scatterplots of {feature_y} w.r.t numerical features"))
    }

    if(length(vFeaturesNum) > 1) {
        p <- p + facet_wrap(~feature, scales = "free_x")
    } else {
        p <- p + labs(x = vFeaturesNum, title = glue::glue("Scatterplot of {feature_y} v/s {vFeaturesNum}"))
    }
    return(p)
}


## BIVARIATE: Categorical-Numerical
## POST: box plot of categorical features sorted by the median of numerical feature
eda_plot_box <- function(dfInput, feature_cat, feature_num, yLog = F, yLimits = NULL, yLabelsScale = waiver()) {

    df <- data.frame(x = dfInput[[feature_cat]], y = dfInput[[feature_num]]) %>%
        group_by(x) %>%
        mutate(median_x = median(y, na.rm = T)) %>%
        ungroup() %>%
        mutate(x = if(is.ordered(x)) {x} else {fct_reorder(x, median_x)})

    p <- ggplot(df, aes(x = x, y = y, fill = x)) +
        geom_boxplot() +
        scale_fill_quant(palette = "metro", name = feature_cat, guide = "none") +
        coord_flip(ylim = yLimits) +
        labs(title = feature_cat, x = "")

    if(yLog) {
        p <- p + scale_y_log10(name = glue::glue("{feature_num} (log scale)"), labels = yLabelsScale)
    } else {
        p <- p + scale_y_continuous(name = feature_num, labels = yLabelsScale)
    }
    return(p)
}


## BIVARIATE: Categorical-Numerical
## POST: bar plot of categorical features w.r.t. the median of numerical feature
eda_plot_bar <- function(dfInput, feature_cat, feature_num, yLabelsScale = waiver()) {

    df <- data.frame(x = dfInput[[feature_cat]], y = dfInput[[feature_num]]) %>%
        group_by(x) %>%
        summarise(median_x = median(y, na.rm = T)) %>%
        ungroup() %>%
        mutate(x = if(is.ordered(x)) {x} else {fct_reorder(x, median_x)})

    p <- ggplot(df, aes(x = x, y = median_x, fill = x)) +
        geom_bar(stat = "identity") +
        scale_fill_quant(palette = "metro", name = feature_cat, guide = "none") +
        scale_y_continuous(labels = yLabelsScale) +
        coord_flip() +
        labs(title = feature_cat, x = "", y = glue::glue("Median {feature_num}"))
    return(p)
}


## BIVARIATE: Categorical-Numerical
## POST: density plot of categorical features w.r.t. the median of numerical feature
eda_plot_density <- function(dfInput, feature_cat, feature_num, alpha = 0.9, xLog = F, xLimits = NULL, xLabelsScale = waiver()) {

    df <- data.frame(x = dfInput[[feature_num]], y = dfInput[[feature_cat]]) %>%
        group_by(y) %>%
        mutate(median_y = median(x, na.rm = T)) %>%
        ungroup() %>%
        mutate(y = if(is.ordered(y)) {y} else {fct_reorder(y, median_y)})

    p <- ggplot(df) +
        geom_density_ridges(aes(x = x, y = y, fill = y), color = "lightgrey", alpha = alpha, scale = 4) +
        scale_fill_quant(palette = "metro", name = feature_cat, guide = "none") +
        labs(title = feature_cat, x = feature_num, y = "")

    if(xLog) {
        p <- p + scale_x_log10(name = glue::glue("{feature_num} (log scale)"), labels = xLabelsScale)
    } else {
        p <- p + scale_x_continuous(name = feature_num, labels = xLabelsScale)
    }
    return(p)
}


## BIVARIATE: Categorical-Categorical
## POST: stacked bar plot of one categorical feature with another
eda_plot_stacked_bar <- function(dfInput, feature_cat1, feature_cat2) {
    df <- data.frame(x = dfInput[[feature_cat1]], y = dfInput[[feature_cat2]]) %>%
        mutate(y = as.factor(y))

    p <- ggplot(df) +
        geom_bar(aes(x = x, y = ..prop.., fill = y, group = y), position = "fill") +
        coord_flip() +
        scale_fill_quant(palette = "metro", name = feature_cat2, discrete = T) +
        labs(title = feature_cat1, x = "")

    return(p)
}


## MULTIVARIATE: Numerical-Numerical-Categorical
## POST: scatter plot of 2 numerical features w.r.t. a categorical feature
eda_plot_scatter_cat <- function(dfInput, feature_x, feature_y, feature_cat, alpha = 0.3,
                           xLog = F, xLimits = NULL, xLabelsScale = waiver(),
                           yLog = F, yLimits = NULL, yLabelsScale = waiver()) {

    df <- data.frame(x = dfInput[[feature_x]], y = dfInput[[feature_y]], z = dfInput[[feature_cat]]) %>%
        group_by(z) %>%
        mutate(median_y = median(y, na.rm = T)) %>%
        ungroup() %>%
        mutate(z = if(is.ordered(z)) {z} else {fct_reorder(z, median_y)})

    plotPalette <- "metro"
    if(length(levels(df$z)) == 2) {
        plotPalette <- "heatmap"
    }

    p <- ggplot(df, aes(x = x, y = y, color = z)) +
        geom_point(alpha = alpha, size = 2) +
        scale_color_quant(name = feature_cat, palette = plotPalette, reverse = TRUE) +
        labs(title = paste("Scatterplot of", feature_y, "v/s", feature_x, "w.r.t.", feature_cat),
             x = feature_x,
             y = feature_y) +
        guides(color = guide_legend(reverse = T))

    if(xLog) {
        p <- p + scale_x_log10(name = glue::glue("{feature_x} (log scale)"), limits = xLimits, labels = xLabelsScale)
    } else {
        p <- p + scale_x_continuous(name = feature_x, limits = xLimits, labels = xLabelsScale)
    }

    if(yLog) {
        p <- p + scale_y_log10(name = glue::glue("{feature_y} (log scale)"), limits = yLimits, labels = yLabelsScale)
    } else {
        p <- p + scale_y_continuous(name = feature_y, limits = yLimits, labels = yLabelsScale)
    }

    return(p)
}


## MULTIVARIATE: Numerical-Numerical-Categorical
## POST: scatter plot of 2 numerical features w.r.t. a categorical feature in facets
eda_plot_scatter_cat_facets <- function(dfInput, feature_x, feature_y, feature_cat, alpha = 0.3,
                                  xLog = F, xLimits = NULL, xLabelsScale = waiver(),
                                  yLog = F, yLimits = NULL, yLabelsScale = waiver(),
                                  overlayAllPoints = TRUE) {

    df <- data.frame(x = dfInput[[feature_x]], y = dfInput[[feature_y]], z = dfInput[[feature_cat]]) %>%
        group_by(z) %>%
        mutate(median_z = median(y, na.rm = T)) %>%
        ungroup() %>%
        mutate(z = if(is.ordered(z)) {z} else {fct_reorder(z, median_z)})

    p <- ggplot(df, aes(x = x, y = y, color = z))

    if(overlayAllPoints) {
        df_bg <- data.frame(x = dfInput[[feature_x]], y = dfInput[[feature_y]])
        p <- p + geom_point(data = df_bg, aes(x = x, y = y), color = "lightgrey", show.legend = F)
    }

    p <- p + geom_point(alpha = alpha, size = 2) +
        facet_wrap(~z) +
        scale_color_quant(palette = "metro", name = feature_cat) +
        labs(title = paste("Scatterplot of", feature_y, "v/s", feature_x, "facetted by", feature_cat),
             x = feature_x,
             y = feature_y)

    if(xLog) {
        p <- p + scale_x_log10(name = glue::glue("{feature_x} (log scale)"), limits = xLimits, labels = xLabelsScale)
    } else {
        p <- p + scale_x_continuous(name = feature_x, limits = xLimits, labels = xLabelsScale)
    }

    if(yLog) {
        p <- p + scale_y_log10(name = glue::glue("{feature_y} (log scale)"), limits = yLimits, labels = yLabelsScale)
    } else {
        p <- p + scale_y_continuous(name = feature_y, limits = yLimits, labels = yLabelsScale)
    }

    return(p)
}


## MULTIVARIATE: Categorical-Categorical-Numerical
## POST: Heatmap of 2 categorical features w.r.t. median of numerical feature in tiles
eda_plot_heatmap <- function(dfInput, feature_cat1, feature_cat2, feature_num) {
    df <- data.frame(x = dfInput[[feature_cat1]], y = dfInput[[feature_cat2]], z = dfInput[[feature_num]]) %>%
        drop_na(z) %>%
        group_by(x) %>%
        mutate(median_x = median(z, na.rm = T)) %>%
        ungroup() %>%
        mutate(x = if(is.ordered(x)) {x} else {fct_reorder(x, median_x)}) %>%
        group_by(y) %>%
        mutate(median_y = median(z, na.rm = T)) %>%
        ungroup() %>%
        mutate(y = if(is.ordered(y)) {y} else {fct_reorder(y, median_y)}) %>%
        group_by(x, y) %>%
        summarise(z = median(z, na.rm = T))

    p <- ggplot(df) +
        geom_tile(aes(x = x, y = y, fill = z), color = "white") +
        scale_fill_quant(palette = "heatmap", discrete = F, name = paste("Median",feature_num)) +
        theme(panel.border = element_blank(),
              panel.grid.major = element_blank(),
              panel.grid.minor = element_blank()) +
        labs(title = glue::glue("Heatmap of median {feature_num} w.r.t. {feature_cat1} and {feature_cat2}"),
             x = feature_cat1,
             y = feature_cat2)
    return(p)
}


## MULTIVARIATE: Numerical features
## POST: Correlation matrix plot of numerical features
eda_plot_correlation_matrix <- function(dfInput, outlineVar = NA, plotTitle = "Correlation of numerical features") {
    p <- plot_correlations_gg(dfInput, outlineVar = outlineVar, plotTitle = plotTitle) +
        theme_quant() +
        theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1))

    return(p)
}

