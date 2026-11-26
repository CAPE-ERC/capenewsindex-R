\name{save_gsheet}
\alias{save_gsheet}
\title{Replace a worksheet with a result table in Google Sheets}
\usage{
save_gsheet(result, sheet_id_or_url, worksheet_index = 1L)
}
\arguments{
\item{result}{A data frame.}
\item{sheet_id_or_url}{Spreadsheet ID or URL.}
\item{worksheet_index}{1-based worksheet index (default 1).}
}
\value{
\code{sheet_id_or_url}, invisibly.
}
\description{
Writes a data frame to Google Sheets using the caller's googlesheets4
authentication. Requires the optional \code{googlesheets4} package.
}
