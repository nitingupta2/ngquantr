#' #' Poster-optimized ggplot2 theme
#' #'
#' #' Designed for letter-sized plots mounted on large-format posters
#' #' (e.g., 48" x 36" trifold). Emphasizes readability from distance.
#' #'
#' #' @param font_family Base font family (default: Inter)
#' #' @param base_size Base text size (scaled for poster viewing)
#' #' @param strip_text_size Facet strip text size
#' #' @param strip_text_margin Margin below facet strip text
#' #' @param subtitle_size Plot subtitle size
#' #' @param subtitle_margin Margin below subtitle
#' #' @param plot_title_size Plot title size
#' #' @param plot_title_margin Margin below title
#' #' @param ...
#' #'
#' #' @return ggplot2 theme
#' #' @export
#' #'
#' #' @examples
#' #' ggplot(df, aes(x, y)) +
#' #'   geom_line(linewidth = 1) +
#' #'   theme_poster()
#' theme_poster <- function(
#'         font_family = "Inter",
#'         base_size = 14,
#'         strip_text_size = 12,
#'         strip_text_margin = 5,
#'         subtitle_size = 14,
#'         subtitle_margin = 10,
#'         plot_title_size = 21,
#'         plot_title_margin = 10,
#'         ...
#' ) {
#'
#'     theme_light(
#'         base_family = font_family,
#'         base_size = base_size,
#'         ...
#'     ) %+replace%
#'         theme(
#'
#'             # Panel & grid
#'             panel.background = element_rect(
#'                 colour = "grey70",
#'                 linewidth = 0.8
#'             ),
#'             panel.grid.major = element_line(
#'                 colour = "grey80",
#'                 linewidth = 0.5
#'             ),
#'             panel.grid.minor = element_blank(),
#'
#'             # Axes
#'             axis.title = element_text(size = rel(0.9)),
#'             axis.text  = element_text(size = rel(0.8)),
#'             axis.line  = element_line(linewidth = 0.8),
#'
#'             # Legend
#'             legend.background = element_rect(
#'                 colour = "grey70",
#'                 linewidth = 0.6
#'             ),
#'             legend.key.size = unit(1.0, "lines"),
#'             legend.text = element_text(size = rel(0.8)),
#'             legend.title = element_text(size = rel(0.9)),
#'
#'             # Facets
#'             strip.background = element_rect(
#'                 fill = "grey85",
#'                 colour = "grey60"
#'             ),
#'             strip.text = element_text(
#'                 hjust = 0.5,
#'                 size = strip_text_size,
#'                 margin = margin(b = strip_text_margin),
#'                 face = "bold"
#'             ),
#'
#'             # Titles
#'             plot.title = element_text(
#'                 hjust = 0.5,
#'                 size = plot_title_size,
#'                 margin = margin(b = plot_title_margin),
#'                 face = "bold"
#'             ),
#'             plot.subtitle = element_text(
#'                 hjust = 0.5,
#'                 size = subtitle_size,
#'                 margin = margin(b = subtitle_margin)
#'             ),
#'             plot.caption = element_text(
#'                 size = rel(0.9),
#'                 hjust = 1
#'             )
#'         )
#' }
#'
#'
#' #' Sets poster theme globally
#' #'
#' #' @param font_family
#' #' @param base_size
#' #'
#' #' @export
#' set_theme_poster <- function(font_family = "Inter", base_size = 18) {
#'     theme_set(theme_poster(font_family = font_family, base_size = base_size))
#'     update_font_defaults(font_family)
#' }

#############################################################################
#' Defines a ggplot2 custom theme
#'
#' @param base_size
#' @param strip_text_size
#' @param strip_text_margin
#' @param subtitle_size
#' @param subtitle_margin
#' @param plot_title_size
#' @param plot_title_margin
#' @param ...
#'
#' @return
#' @export
#'
#' @examples
theme_poster <- function(font_family = "Inter",
                        base_size = 11,
                        strip_text_size = 12,
                        strip_text_margin = 5,
                        subtitle_size = 12,
                        subtitle_margin = 10,
                        plot_title_size = 18,
                        plot_title_margin = 10,
                        ...) {
    base_theme <- theme_light(base_family = font_family, base_size = base_size, ...) %+replace%
        theme(panel.background = element_rect(colour = "grey70", size = rel(0.5)),
              panel.grid.major = element_line(colour = "grey80", size = rel(0.2)),
              panel.grid.minor = element_line(colour = "grey80", size = rel(0.1)),
              legend.background = element_rect(colour = "grey70", size = rel(0.5)),
              strip.background = element_rect(fill = "grey85"),
              strip.text = element_text(hjust = 0.5, size = strip_text_size, margin = margin(b=strip_text_margin)),
              plot.subtitle = element_text(hjust = 0.5, size = subtitle_size, margin = margin(b=subtitle_margin)),
              plot.title = element_text(hjust = 0.5, size = plot_title_size, margin = margin(b=plot_title_margin)),
              # Axes
              axis.title = element_text(color = "black"),
              axis.text  = element_text(color = "black", size = rel(0.9))
        )
    base_theme
}

#' Sets theme_poster
#'
#' @param base_size
#'
#' @return
#' @export
#'
#' @examples
set_theme_poster <- function(font_family = "Inter", base_size = 11) {
    theme_set(theme_poster(font_family, base_size))
    update_font_defaults(font_family)
}
