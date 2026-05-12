\name{quant_pal}
\alias{quant_pal}
\title{Create a Color Ramp from an ngquantr Palette}
\usage{
quant_pal(palette = c("main", "withgrey", "pnl", "weights", "metro",
  "greyscale", "heatmap"), reverse = FALSE, ...)
}
\arguments{
\item{palette}{Palette name. The first value is used.}
\item{reverse}{Logical; reverse the palette before interpolation.}
\item{...}{Additional arguments passed to \code{grDevices::colorRampPalette()}.}
}
\value{
A palette function that returns \code{n} colors.
}
\description{
Creates a color ramp function from one of the named ngquantr palettes.
}
\examples{
quant_pal("metro")(5)
}
