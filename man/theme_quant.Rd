\name{theme_quant}
\alias{theme_quant}
\title{ngquantr ggplot2 Theme}
\usage{
theme_quant(font_family = "Roboto Condensed", base_size = 11,
  strip_text_size = 12, strip_text_margin = 5, subtitle_size = 12,
  subtitle_margin = 10, plot_title_size = 18, plot_title_margin = 10, ...)
}
\arguments{
\item{font_family}{Base font family.}
\item{base_size}{Base text size in points.}
\item{strip_text_size}{Facet strip text size.}
\item{strip_text_margin}{Bottom margin for facet strip text.}
\item{subtitle_size}{Plot subtitle size.}
\item{subtitle_margin}{Bottom margin for subtitles.}
\item{plot_title_size}{Plot title size.}
\item{plot_title_margin}{Bottom margin for plot titles.}
\item{...}{Additional arguments passed to \code{ggplot2::theme_light()}.}
}
\value{
A ggplot2 theme object.
}
\description{
Defines the default ngquantr ggplot2 theme for financial charts and dashboards.
}
\examples{
\dontrun{
ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point() +
    theme_quant()
}
}
