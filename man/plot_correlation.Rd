\name{plot_correlation}
\alias{plot_correlation}
\title{Compare one country's index with an external monthly series}
\usage{
plot_correlation(result, external_series)
}
\arguments{
\item{result}{A result table containing exactly one country.}
\item{external_series}{A two-column data frame or month-named numeric vector.}
}
\value{
A \code{ggplot} object.
}
\description{
Linearly maps an external monthly series to the index scale and displays it
with a secondary axis.
}
