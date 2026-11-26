\name{dashboard_build}
\alias{dashboard_build}
\title{Build a self-contained HTML dashboard for an index result}
\usage{
dashboard_build(result, months = 12L, version = "both", title = NULL)
}
\arguments{
\item{result}{An \code{ni_index_result} returned by \code{build_index()}.}
\item{months}{Number of recent months shown in summary tables.}
\item{version}{\code{"both"}, \code{"history"} or \code{"no history"}.}
\item{title}{Optional dashboard heading.}
}
\value{
A character string containing the complete HTML document.
}
\description{
Builds a standalone dashboard with embedded data and local JavaScript and CSS
assets, usable offline.
}
