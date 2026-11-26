#' Global country reference table
#'
#' A pure reference table, not consumed by any other function in this
#' package. It exists so you can build your own country groupings (for
#' `groups` in [build_index()], or anything else) from a standard, verified
#' list of countries, codes and regions, without compiling one by hand.
#'
#' The 249 rows are every ISO 3166-1 entry (UN member states and
#' dependencies/territories alike), each carrying its UN M49 geographic
#' classification: `continent` (5 values), `sub_region` (17 values) and
#' `intermediate_region` (7 values, set only for Africa and the Americas).
#' `continent`/`sub_region`/`intermediate_region` are blank for the two ISO
#' entries the UN M49 scheme does not classify (Antarctica; Taiwan).
#'
#' Names are ISO 3166-1's official short names, which may not match your
#' archive's country folder names; use your folders' own names in `groups`,
#' and `gdp_names` to bridge a GDP file that spells them differently.
#'
#' @param path Optional path to a replacement CSV with the same columns;
#'   defaults to the table bundled with this package.
#' @return A data frame with columns `name`, `iso2`, `iso3`, `continent`,
#'   `sub_region`, `intermediate_region`, one row per ISO 3166-1 entry.
#' @examples
#' head(countries())
#' @export
countries <- function(path = NULL) {
  cols <- c("name", "iso2", "iso3", "continent", "sub_region", "intermediate_region")
  if (is.null(path)) {
    path <- system.file("extdata", "countries.csv", package = "capenewsindex")
  }
  table <- utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character",
                            na.strings = NULL, encoding = "UTF-8")
  table[cols]
}
