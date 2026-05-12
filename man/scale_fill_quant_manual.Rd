\name{scale_fill_quant_manual}
\alias{scale_fill_quant_manual}
\title{Apply Manual ngquantr Fill Values}
\usage{
scale_fill_quant_manual(palette = c("main", "withgrey", "pnl", "weights",
  "metro", "greyscale", "heatmap"), values = NULL, ...)
}
\arguments{
\item{palette}{Palette name used when \code{values} is \code{NULL}.}
\item{values}{Optional named or unnamed vector of fill values.}
\item{...}{Additional arguments passed to \code{ggplot2::scale_fill_manual()}.}
}
\value{
A ggplot2 manual fill scale.
}
\description{
Adds manual fill values from an ngquantr palette, or from an explicit vector.
}
