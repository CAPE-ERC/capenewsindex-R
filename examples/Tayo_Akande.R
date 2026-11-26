# Relevant library
install.packages("devtools")
install.packages("openxlsx")

devtools::load_all("C:/Users/eakan/Desktop/CAPE_ERC_Github/capenewsindex-R")

result <- build_index(archive, keywords, c("Nigeria", "Morocco"))
result_show(result)

setwd("C:/Users/eakan/Desktop/CAPE_ERC_Github/capenewsindex-R")


library(capenewsindex)

# Paths to your articles, output, and GDP data
articles <- "G:/My Drive/News_Articles_Africa_Workbook/Main_Monthly_Scrapper/EPU_Index_Latest"
output <- "C:/Users/eakan/Desktop/CAPE_ERC_Github"
my_gdp <- file.path(articles, "data", "gdp_ppp_monthly_wide.csv")
archive <- file.path(articles, "Scrapped_Top_Articles")
keywords <- file.path(articles, "keywords", "epu_latest_country_keywords.json")

# Your regions: country names must match the archive folders
regions <- list(
  Central = c(
    "Cameroon", "Central African Republic", "Chad", "Congo", "Congo DRC",
    "Equatorial Guinea", "Gabon"
  ),
  East = c(
    "Burundi", "Comoros", "Djibouti", "Eritrea", "Ethiopia", "Kenya",
    "Rwanda", "Seychelles", "Somalia", "South Sudan", "Sudan", "Tanzania",
    "Uganda"
  ),
  North = c("Algeria", "Egypt", "Libya", "Mauritania", "Morocco", "Tunisia"),
  Southern = c(
    "Angola", "Botswana", "Eswatini", "Lesotho", "Madagascar", "Malawi",
    "Mauritius", "Mozambique", "Namibia", "Sao Tome and Principe",
    "South Africa", "Zambia", "Zimbabwe"
  ),
  West = c(
    "Benin", "Burkina-Faso", "Cape Verde", "Gambia", "Ghana", "Guinea",
    "Guinea-Bissau", "Ivory Coast", "Liberia", "Mali", "Niger", "Nigeria",
    "Senegal", "Sierra Leone", "Togo"
  )
)

regions$Africa <- sort(unique(unlist(regions, use.names = FALSE)))

history_file <- file.path(output, "my_results", "history.json")

# Example: Nigeria and Morocco only, without GDP group indices

 result <- build_index(
   title = "Africa Economic Policy Uncertainty Index",
   archive = archive,
   keywords = keywords,
   countries = c("Nigeria", "Morocco"),
   start = "2015-01",
   end = "2026-10",
   index = c("economic", "policy", "uncertainty"),
   name = "EPU",
   history = c("2015-01", "2025-12"),
   # history = history_file,
   gdp = NULL,
   groups = NULL,
   output = file.path(output, "my_results_R"),
   files = c("dashboard", "excel")
)
result_show(result)




# Example: Trade Policy Uncertainty for selected countries
 result <- build_index(
   archive,
   keywords,
   countries = c("Nigeria", "Ghana", "Kenya", "Egypt"),
   start = "2024-01",
   end = "2026-09",
   history = c("2015-01", "2023-12"),
   gdp = my_gdp,
   index = c("trade", "policy", "uncertainty"),
   name = "TPU",
   groups = list(
     West = c("Nigeria", "Ghana"),
     East = "Kenya",
     All = c("Nigeria", "Ghana", "Kenya", "Egypt")
   ),
   output = file.path(output, "my_results_R"),
   files = c("dashboard", "excel")
 )
 result$groups
 result$groups_no_history
 
 
 

# Main example: Africa EPU

result <- build_index(
  title = "Africa Economic Policy Uncertainty Index",
  archive = archive,
  keywords = keywords,
  countries = "all",
  start = "2015-01",
  end = "2026-10",
  rules = "cape",
  index = c("economic", "policy", "uncertainty"),
  name = "EPU",
  history = c("2015-01", "2025-12"),
  # history = history_file,
  gdp = my_gdp,
  # This is inferred from the GDP period labels; set "monthly" if necessary.
  gdp_frequency = "auto",
  # GDP-file country name = archive folder name
  gdp_names = c(
    "Burkina Faso" = "Burkina-Faso",
    "Cabo Verde" = "Cape Verde"
  ),
  groups = regions,
  output = file.path(output, "EPU_Africa_2026_R"),
  files = c("dashboard", "excel", "history")
)

cat(
  result$settings$gdp_frequency,
  result$settings$gdp_periods,
  "\n"
)
result_show(result, version = "history")
result$groups
result$groups_no_history
