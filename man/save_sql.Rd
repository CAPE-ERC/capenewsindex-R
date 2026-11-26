\name{save_sql}
\alias{save_sql}
\title{Write a result table to a caller-provided database connection}
\usage{
save_sql(result, connection, table_name, ...)
}
\arguments{
\item{result}{A data frame.}
\item{connection}{A DBI connection.}
\item{table_name}{Database table name.}
\item{...}{Passed through to \code{DBI::dbWriteTable()}.}
}
\value{
\code{table_name}, invisibly.
}
\description{
Writes a result table using a database connection managed by the caller.
Requires the optional \code{DBI} package.
}
