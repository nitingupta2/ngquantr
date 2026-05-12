\name{test_pal}
\alias{test_pal}
\title{Preview an ngquantr Palette}
\usage{
test_pal(palette = c("main", "withgrey", "pnl", "weights", "metro",
  "greyscale", "heatmap"), reverse = FALSE, n = 5)
}
\arguments{
\item{palette}{Palette name. The first value is used.}
\item{reverse}{Logical; reverse the palette before plotting.}
\item{n}{Number of colors to preview.}
}
\value{
Draws a base R pie chart preview and returns no meaningful value.
}
\description{
Quickly preview a palette using a simple pie chart.
}
\examples{
test_pal("metro", n = 5)
}
