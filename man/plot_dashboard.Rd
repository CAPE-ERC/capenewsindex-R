\name{plot_dashboard}
\alias{plot_dashboard}
\title{Compose trend, ranking, and distribution charts}
\usage{
plot_dashboard(result)
}
\arguments{
\item{result}{A result table.}
}
\value{
A one-row \code{patchwork} composition of three \code{ggplot} objects.
}
\description{
Combines the trend, latest-month ranking, and index distribution plots.
Requires the optional \code{patchwork} package.
}
