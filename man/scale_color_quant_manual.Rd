\name{scale_color_quant_manual}
\alias{scale_color_quant_manual}
\title{Apply Manual ngquantr Color Values}
\usage{
scale_color_quant_manual(palette = c("main", "withgrey", "pnl", "weights",
  "metro", "greyscale", "heatmap"), values = NULL, ...)
}
\arguments{
\item{palette}{Palette name used when \code{values} is \code{NULL}.}
\item{values}{Optional named or unnamed vector of color values.}
\item{...}{Additional arguments passed to \code{ggplot2::scale_color_manual()}.}
}
\value{
A ggplot2 manual color scale.
}
\description{
Adds manual color values from an ngquantr palette, or from an explicit vector.
}
