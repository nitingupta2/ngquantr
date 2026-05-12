\name{scale_fill_quant}
\alias{scale_fill_quant}
\title{Apply an ngquantr Fill Scale}
\usage{
scale_fill_quant(palette = c("main", "withgrey", "pnl", "weights", "metro",
  "greyscale", "heatmap"), discrete = TRUE, reverse = FALSE, ...)
}
\arguments{
\item{palette}{Palette name. The first value is used.}
\item{discrete}{Logical; use a discrete scale when \code{TRUE}, otherwise a gradient.}
\item{reverse}{Logical; reverse colors before creating the scale.}
\item{...}{Additional arguments passed to the ggplot2 scale constructor.}
}
\value{
A ggplot2 fill scale.
}
\description{
Adds an ngquantr fill scale to a ggplot2 plot.
}
