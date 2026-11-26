\name{dashboard_write}
\alias{dashboard_write}
\title{Write a self-contained HTML dashboard}
\usage{
dashboard_write(result, path, months = 12L, version = "both", title = NULL)
}
\arguments{
\item{result}{An \code{ni_index_result} returned by \code{build_index()}.}
\item{path}{Output HTML file.}
\item{months}{Number of recent months shown in summary tables.}
\item{version}{\code{"both"}, \code{"history"} or \code{"no history"}.}
\item{title}{Optional dashboard heading.}
}
\value{
\code{path}, invisibly.
}
\description{
Writes a standalone dashboard that can be opened offline.
}
