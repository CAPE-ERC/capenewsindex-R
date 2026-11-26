CAPENEWSINDEX - R USAGE GUIDE
============================

This is the complete workflow guide for the R package. Section 3 provides
60 worked examples with the same A1-A60 numbering as Appendix A of the
Python CAPEnewsindex 1.0.4 user manual. README.md is the quick start and
12-workflow overview.

For a configurable multi-country release, see A43. Set the project paths,
countries, and groups for your own analysis.

The package builds news-based uncertainty indices (EPU, TPU, or a custom
index) from newspaper archives. It can also build GDP-weighted country
groups, save outputs, create reports and charts, and open an interactive
Shiny Research Studio.


1. INSTALL THE PACKAGE
----------------------

Install the package from GitHub:

    install.packages("remotes")
    remotes::install_github("CAPE-ERC/capenewsindex-R")

To use the Python-backed build_index() engine, install CAPEnewsindex
from your terminal:

    python -m pip install "CAPEnewsindex[excel]"

R finds Python on PATH. Set options(capenewsindex.python = "path/to/python")
to select a different interpreter. For the standalone R implementation,
set options(capenewsindex.engine = "r").

Load it in each R session:

    library(capenewsindex)

Optional packages are needed only for the features that use them:

    install.packages(c("ggplot2", "patchwork", "openxlsx"))
    install.packages(c("DBI", "googlesheets4", "officer", "rmarkdown"))
    install.packages(c("xml2"))

ggplot2 is used for charts, patchwork for the combined dashboard plot,
openxlsx for Excel, DBI for database exports, googlesheets4 for Google
Sheets, officer for Word reports, rmarkdown for PDF reports, and xml2 for
the standalone test-results workbook builder. PDF reports also need
Pandoc and a working LaTeX installation.


2. PREPARE THE INPUTS
---------------------

ARTICLE ARCHIVE

The archive is organized as:

    archive/
      Country/
        Newspaper/
          YYYY-MM/
            articles.csv
            articles.csv.gz

CSV files should contain article columns such as:

    site, date, title, url, text

The country, newspaper, and month folder names are used to identify the
data. Month folders use YYYY-MM format.

KEYWORDS

Keywords are required. Supported inputs include:

  - Excel or CSV tables with country, group, and term columns
  - Text files with a country heading followed by keyword-group headings
  - JSON files
  - An R list or a dictionary object

A group-only R list applies to all selected countries. In a keyword
sheet, "*" rows add shared terms to the countries named in the sheet.
An article counts when its title or text matches a term from every
requested keyword group.

GDP

GDP is optional and is needed only for GDP-weighted group indices.
Accepted inputs include CSV/Excel files or a data frame. They can provide
annual, quarterly, or monthly data, in long or wide form. Annual and
quarterly values are converted to monthly values by log-linear
interpolation.


3. COMPLETE USE CASES (A1-A60)
-----------------------------

These examples follow Appendix A of the CAPEnewsindex 1.0.4 Python user
manual. The case numbers are the same so you can look up the equivalent
workflow in either language. Run examples individually. When a case
reuses another case's result, the dependency is noted.

  A1-A12   Setup, country selection, scaling, and custom indices
  A13-A21  Groups, GDP frequencies, monthly scaling, and matching rules
  A22-A42  Results, exports, diagnostics, weights, and charts
  A43-A53  Monthly production and reconciliation
  A54-A60  Multilingual, world, and publication workflows

Set these paths and dates once, then adapt the examples to your data:

    library(capenewsindex)
    options(capenewsindex.engine = "r")  # standalone R, no Python needed
    archive <- "C:/data/Scrapped_Top_Articles"
    keywords <- "C:/data/my_keywords.xlsx"
    output <- "C:/data/results"
    dir.create(output, recursive = TRUE, showWarnings = FALSE)
    gdp_file <- "C:/data/gdp_ppp_monthly_wide.csv"
    selected <- c("Nigeria", "Morocco")
    start_month <- "2015-01"
    end_month <- "2026-10"
    baseline <- c("2015-01", "2025-12")

Use options(capenewsindex.engine = "python") to delegate build_index()
and its immediate exports to installed Python CAPEnewsindex. The R
examples use the standalone engine unless a case says otherwise. The
R result and lower-level helpers work with either engine's result data.
With the R engine, use openxlsx for Excel, ggplot2 for charts, and
patchwork for plot_dashboard(). Replace any sample input paths below.

SETUP AND CORE INDEX RUNS

A1. Install, upgrade, and check the installed version

    install.packages("remotes")
    remotes::install_github("CAPE-ERC/capenewsindex-R", upgrade = "never")
    packageVersion("capenewsindex")

Run installation when you set up or update the package. Use a fresh
session after upgrading. The package version is the R version. See
Section 1 for optional packages and how to select a Python interpreter.

A2. Write and review the bundled keyword template

    keywords_template("my_keywords.xlsx", countries = selected)
    kw <- dictionary_read("my_keywords.xlsx")
    dictionary_validate(kw)
    dictionary_fingerprint(kw)

The template covers 54 African countries. Review the selected terms,
add your own countries if needed, and record the fingerprint for a release.

A3. Supply a bespoke keyword list without a file

    kw <- list(
      Nigeria = list(economic = c("economy", "inflation"),
                     policy = c("budget", "central bank"),
                     uncertainty = c("uncertainty", "uncertain")),
      Morocco = list(economic = c("économie", "inflation"),
                     policy = c("budget", "banque centrale"),
                     uncertainty = c("incertitude", "incertain"))
    )
    build_index(archive, kw, selected, "2025-01", end_month)

Each country uses its own terms. Add the word forms you expect to find.

A4. One country and a specified time window

    result <- build_index(archive, keywords, "Nigeria", "2024-01", end_month)
    result_show(result, months = 12)

Country names refer to the archive folder names.

A5. Several countries, ending with the latest available month

    result <- build_index(archive, keywords, selected, start = "2024-01")

Omitting end uses the latest month folder among the selected countries.

A6. Every country and all available months

    result <- build_index(archive, keywords, "all")

Omitting both bounds uses the first and latest month folders. All archive
countries must have keywords for every required group.

A7. Exploratory index without a fixed history

    exploratory <- build_index(archive, keywords, selected, "2024-01", end_month)

The requested window supplies the scaling. Extending it can change earlier
values because the index is re-scaled on the new window.

A8. Fixed-history index for publication

    released <- build_index(archive, keywords, selected, start_month, end_month,
                            history = baseline)
    result_show(released, version = "history")
    result_show(released, version = "no history")

The history period fixes the scaling for the published series. Both
versions are returned. With the same history, inputs and rules, an
extension leaves previously scored months unchanged.

A9. Build a trade policy uncertainty (TPU) index

    tpu <- build_index(archive, keywords, selected, start_month, end_month,
                       history = baseline, index = c("trade", "policy", "uncertainty"))

The keyword input must contain a trade group for each selected country.

A10. Build an energy policy uncertainty index

    egpu <- build_index(archive, keywords, selected, start_month, end_month,
                        history = baseline, index = c("energy", "policy", "uncertainty"),
                        name = "EgPU")

The name labels the country value column and output files. Supply energy terms.

A11. Build a two-group policy uncertainty index

    pu <- build_index(archive, keywords, selected, start_month, end_month,
                      history = baseline, index = c("policy", "uncertainty"))

An article must match both groups.

A12. Build an index with four or more groups

    epuv <- build_index(archive, keywords, selected, start_month, end_month,
                        history = baseline,
                        index = c("economic", "policy", "uncertainty", "value_chain"),
                        name = "EPUV")

Define value_chain in the keyword input. An article must match every group.


GROUPS, GDP, AND MONTHLY SCALING

A13. Define overlapping groups and GDP-weighted indices

    regions <- list(West = "Nigeria", North = "Morocco", Combined = selected)
    regional <- build_index(archive, keywords, selected, start_month, end_month,
                            history = baseline, gdp = gdp_file, groups = regions)
    regional$groups
    regional$groups_no_history

A country can belong to more than one group. Omitting groups uses one group
of all selected countries with GDP. Countries without GDP keep their
country indices.

A14. Match GDP and archive names that differ

    aliases <- c("Burkina Faso" = "Burkina-Faso", "Cabo Verde" = "Cape Verde")
    result <- build_index(archive, keywords, "all", start_month, end_month,
                          gdp = gdp_file, gdp_names = aliases)

The vector maps names in the GDP file to the archive folder names.

A15. Turn annual GDP into monthly weights

    annual_weights <- aggregate_monthly_gdp("gdp_annual.csv", frequency = "annual",
                                           end = end_month)
    result <- build_index(archive, keywords, selected, start_month, end_month,
                          gdp = "gdp_annual.csv", gdp_frequency = "annual")

Annual labels such as 2024 are anchored in January and interpolated
log-linearly to monthly weights.

A16. Use quarterly GDP

    result <- build_index(archive, keywords, selected, start_month, end_month,
                          gdp = "gdp_quarterly.csv", gdp_frequency = "quarterly")

A quarter label such as 2024Q1 anchors GDP at the first month of the quarter.

A17. Use monthly GDP in wide format

    result <- build_index(archive, keywords, selected, start_month, end_month,
                          gdp = gdp_file, gdp_frequency = "auto")
    result$settings$gdp_frequency

The file has a month column such as 2024-01 or 202401 and one column per
country. With "auto", build_index() detects the frequency from the labels.
Use "monthly" to specify it explicitly.

A18. Fit and save the history for future releases

    base_dir <- file.path(output, "EPU_base")
    base_run <- build_index(archive, keywords, selected, baseline[1], baseline[2],
                            history = baseline, output = base_dir,
                            files = c("dashboard", "excel", "history"))

The history.json file records the fitted scaling. Request "history"
explicitly. "all" does not include it.

A19. Update one new month with a saved history

    saved_history <- file.path(output, "EPU_base", "history.json")
    monthly <- build_index(archive, keywords, selected, "2026-11", "2026-11",
                           history = saved_history,
                           output = file.path(output, "EPU_2026_11"),
                           files = c("dashboard", "excel"))

Use A18's history and the same keywords, countries, and rules. A single
month can be scored against a fixed history, even when there is too little
data to fit a no-history index for that month.

A20. Recompute the full publication run with fixed history and groups

    regional <- build_index(archive, keywords, selected, start_month, end_month,
                            history = file.path(output, "EPU_base", "history.json"),
                            gdp = gdp_file, groups = list(Combined = selected),
                            output = file.path(output, "EPU_full"),
                            files = c("dashboard", "excel", "history"))

Run A18 first. With CAPE rules, the history-based group index uses the GDP
weights from the last history month for subsequent months. The no-history
version uses the monthly weights for the requested window.

A21. Compare the CAPE and legacy conventions

    cape <- build_index(archive, keywords, selected, start_month, end_month,
                        history = baseline, rules = "cape")
    legacy <- build_index(archive, keywords, selected, start_month, end_month,
                          history = baseline, rules = "legacy")
    cape$settings$rules_detail
    legacy$settings$rules_detail

Hold the other inputs fixed to isolate the effect of the rules. See ?rules.


RESULTS, EXPORTS, AND BUILDING BLOCKS

A22. Review, display, and pivot results

    result_show(released, months = 12, version = "history")
    result_table(released, version = "both")
    result_wide(released, which = "history")
    result_wide(released, which = "no_history")
    released$country
    released$no_history
    released$counts
    released$keywords
    released$skipped_files

Use A8's released result. Group runs also have groups and groups_no_history.
The Python-backed build records unreadable articles in skipped_files.
Check archive files with A27 before using the standalone R scanner.

A23. Write a CAPE dashboard

    dir.create(output, recursive = TRUE, showWarnings = FALSE)
    dashboard_write(released, file.path(output, "epu_dashboard.html"),
                    title = "Africa EPU Index - October 2026", version = "both")

The HTML opens offline. This uses A8's result and the R dashboard writer.
To write the engine's dashboard during build_index(), set output and
files = "dashboard", with title set on the build.

A24. Export every core output table

    result_save(released, file.path(output, "EPU_exports"), files = "all")
    result_save(released, file.path(output, "EPU_history"),
                files = c("dashboard", "excel", "history"), version = "history")

"all" requests dashboard, Excel, CSV, and chart. The separate history
export makes A8's scaling reusable. result_save() defaults to Excel.

A25. Use SQL and Google Sheets

    save_sql(released$country, connection, "epu")
    save_gsheet(released$country, "spreadsheet-id-or-url")

Supply an authenticated DBI connection or Google Sheets session with
write access. These calls write to the destination. Use a test table or
sheet first. See ?save_sql and ?save_gsheet.

A26. Save several tables, keep versions, and make reports

    save_all(list(country = regional$country, groups = regional$groups),
             file.path(output, "tables"), formats = c("csv", "xlsx"))
    save_versioned(regional$country, file.path(output, "runs"), base_name = "epu")
    save_report(regional$country, file.path(output, "report.html"))

Use a regional result from A13 or A20. Other report formats include
Markdown, DOCX and PDF. See Section 6 for their optional dependencies.

A27. Run archive and keyword checks before the main run

    kw <- dictionary_read(keywords)
    coverage(archive, countries = selected)
    validate_archive(archive, countries = selected)
    dictionary_coverage(kw, archive, countries = selected)
    health_check(archive, keywords, countries = selected)

Coverage summarizes the archive. Validation lists file issues, and the
health check samples files and reports whether the checks passed.

A28. Look at individual articles and deduplicate manually

    batches <- articles_for_each_batch(archive, identity, countries = "Nigeria",
                                       start = "2026-01", end = "2026-03", rules = "cape")
    articles <- do.call(rbind, batches)
    cleaned <- dedup_dedupe(articles, rules = "cape")
    kw <- dictionary_for_countries(dictionary_read(keywords), "Nigeria")
    counts <- index_count(cleaned, kw)

Inspect raw articles, retained rows, and newspaper-month counts. This
loads the selected months into memory. Use a short window for inspection.

A29. Reproduce the country calculation from the building blocks

    kw <- dictionary_for_countries(dictionary_read(keywords), selected)
    counts <- index_count_archive(archive, kw, countries = selected,
                                  start = start_month, end = end_month)
    hist <- index_fit_history(counts, baseline[1], baseline[2],
                              dictionary_fingerprint = dictionary_fingerprint(kw))
    scored <- index_score(counts, hist)
    history_save(hist, file.path(output, "history.json"))

The code exposes the counts, fitted scaling and scored rows separately.
Make sure the read window includes every month in the history period.

A30. Compare counting routes

Python can compare its fast and pandas engines at the low level.
The native R scanner has no engine argument. Compare sequential and
parallel R counts on the same archive window:

    kw <- dictionary_read(keywords)
    serial <- index_count_archive(archive, kw, countries = "Nigeria",
                                  start = "2026-01", end = "2026-03", workers = 1L)
    parallel <- index_count_archive(archive, kw, countries = "Nigeria",
                                    start = "2026-01", end = "2026-03", workers = 2L)
    all.equal(serial, parallel)

A31. Build a group with equal weights

    group_spec <- list(Combined = selected)
    equal_group <- aggregate_index(released$country, weights_equal,
                                    groups = group_spec, history = released$history)

Use A8's result covering the history period. Each country contributes
equally when all members have values.

A32. Build a population-weighted group

    pop <- weights_population("population.csv", end = end_month)
    pop_group <- aggregate_index(released$country, pop, weight_col = "population",
                                  groups = list(Combined = selected),
                                  history = released$history)

Use the same country and period layout as for GDP, with a population
column or one column per country in a wide file.

A33. Use your own weight column

    allocated <- transform(released$country,
                           allocation = ifelse(country == "Nigeria", 0.6, 0.4))
    custom_group <- aggregate_index(allocated, weights_custom("allocation"),
                                     groups = list(Combined = selected),
                                     history = released$history)

Keep allocations non-negative and supply them on the country-month rows.

A34. Build first-principal-component weights

    gdp <- weights_gdp(gdp_file, end = end_month)
    pop <- weights_population("population.csv", end = end_month)
    indicators <- merge(gdp, pop, by = c("country", "year_month"))
    pca <- weights_pca(indicators, columns = c("gdp", "population"))
    pca_group <- aggregate_index(released$country, pca, weight_col = "pca_weight",
                                  groups = list(Combined = selected),
                                  history = released$history)

Use overlapping, numeric GDP and population series with variation.
Document the indicators and weight construction when publishing.

A35. Compare two treatments of missing countries in a group

    gdp <- weights_gdp(gdp_file, end = end_month)
    group_spec <- list(Combined = selected)
    neutral <- aggregate_index(released$country, gdp, groups = group_spec,
                                history = released$history, missing = "neutral")
    dropped <- aggregate_index(released$country, gdp, groups = group_spec,
                                history = released$history, missing = "drop")

Neutral retains the missing member's weight at a neutral standardized
value. Drop redistributes weight across members with a score. The two
treatments can also change the group's scaling if data are missing during
the history period.

A36. Summarise, rank, rebase, resample, and smooth

    t <- released$country
    summarize_index(t)
    describe_index(t)
    top_index(t, 5)
    print_period(t, "2026-01", end_month)
    quarterly <- resample_index(t, "Q")
    rebased <- rebase_index(t, c("2020-01", "2020-12"))
    smoothed <- smooth_index(t, 3)

Adapt the rebase period to the months in the result. These transformations
work on the result table and leave the saved history intact.

A37. Make the standard charts

    t <- released$country
    trend <- plot_index(t)
    plot_compare(t, countries = selected)
    plot_heatmap(t)
    plot_rank(t, end_month)
    plot_rolling(t, window = 3)
    plot_distribution(t, kind = "box")
    plot_components(released$counts)
    plot_dashboard(t)
    dir.create(output, recursive = TRUE, showWarnings = FALSE)
    save_plot(trend, file.path(output, "countries.png"))

These helpers require ggplot2. The combined plot also requires patchwork.

A38. Plot groups, the history, and an outside series

    plot_regions(regional$groups)
    plot_history(released$history)
    external <- data.frame(year_month = c("2026-08", "2026-09", "2026-10"),
                           value = c(102, 105, 99))
    plot_correlation(subset(released$country, country == "Nigeria"), external)

Use the group result from A13 or A20 and the history from A8. Replace
the illustrative external values with your monthly series.

A39. Choose the number of workers and switch off the cache

    checked <- build_index(archive, keywords, selected, "2025-01", end_month,
                           workers = 4L, cache = FALSE, verbose = TRUE)

The standalone engine defaults to one worker with no cache. The Python
engine chooses its worker count automatically and enables its SQLite cache.
The native R cache stores whole count results when enabled.

A40. Use the lower-level table routines

    t <- run_index(archive, keywords, "2024-01", end_month, countries = selected)
    scored_run <- run_index_with_history(
      archive, keywords, windows = list(c("2026-01", end_month)),
      history_start = baseline[1], history_end = baseline[2], countries = selected
    )
    scored_run$result
    scored_run$history

run_index() returns an EPU table. The with-history call returns a list
with the scored table and fitted history.

A41. Convert and check keyword formats

    kw <- dictionary_read(keywords)
    for (ext in c("json", "txt", "csv")) {
      dictionary_save_keywords(kw, paste0("converted_keywords.", ext))
    }
    head(dictionary_to_table(kw))
    dictionary_validate(kw)

Compare the keyword tables after conversion if these files are used for a
release. The workbook, CSV, and text formats are also useful for review.

A42. List countries and plan groups

    ref <- countries()
    head(ref[c("name", "iso3", "continent", "sub_region")])
    subset(ref, continent == "Africa")

This is a reference table. Use the archive's spelling when building
groups, and use gdp_names if the GDP file spells those countries differently.


MONTHLY PRODUCTION AND RECONCILIATION

A43. Set the project folder once and run a full multi-country release

    project <- "C:/data/epu_project"
    config <- list(
      archive = file.path(project, "Scrapped_Top_Articles"),
      keywords = file.path(project, "keywords", "epu_keywords.json"),
      gdp = file.path(project, "data", "gdp_ppp_monthly_wide.csv"),
      countries = selected,
      start = start_month,
      end = end_month,
      history = baseline,
      groups = list(West = "Nigeria", North = "Morocco", Combined = selected),
      gdp_frequency = "auto",
      rules = "cape",
      output = file.path(project, "results", "EPU_2026_10"),
      files = c("dashboard", "excel", "history")
    )
    stopifnot(dir.exists(config$archive), file.exists(config$keywords),
              file.exists(config$gdp))
    publication <- do.call(build_index, config)

Set project to your actual project root. Keep absolute input and output
paths so the release runs consistently from RStudio and Rscript.

A44. Score a new month against the saved publication history

    next_config <- config
    next_config$start <- next_config$end <- "2026-11"
    next_config$history <- file.path(config$output, "history.json")
    next_config$output <- file.path(project, "results", "EPU_2026_11")
    next_config$files <- c("dashboard", "excel")
    monthly_release <- do.call(build_index, next_config)

Run A43 first and ensure the new month is in the archive. The saved
history and existing release inputs carry forward to this release.

A45. Inspect a saved history before reusing it

    hist <- history_load(file.path(config$output, "history.json"))
    print(hist)
    hist$start
    hist$end
    hist$dictionary_fingerprint
    history_retained_sites(hist, "Nigeria")

This displays the history window, dictionary fingerprint, and the
newspapers retained in scaling.

A46. Run quick checks on one country and one month

    one_month <- "2026-10"
    nigeria <- coverage(archive, countries = "Nigeria")
    subset(nigeria, year_month == one_month)
    quick <- build_index(archive, keywords, "Nigeria", one_month, one_month,
                         history = file.path(config$output, "history.json"),
                         cache = FALSE)
    quick$counts

Use A43's history. Without it, one month cannot fit newspaper scaling.
Inspect the counts even if the country cannot be scored.

A47. Compare two keyword files on the same archive

    old <- build_index(archive, "keywords_old.xlsx", selected, start_month, end_month,
                       history = baseline)
    new <- build_index(archive, "keywords_new.xlsx", selected, start_month, end_month,
                       history = baseline)
    comparison <- merge(old$country, new$country, by = c("country", "year_month"),
                        suffixes = c("_old", "_new"), all = TRUE)
    comparison$change <- comparison$EPU_new - comparison$EPU_old

Each run fits the same history dates using its own keywords. Compare
coverage as well as values, since a dictionary can change retained sites.

A48. Compare a country index with an outside index

    external <- read.csv("external_index.csv")  # year_month, value
    ours <- subset(released$country, country == "Nigeria")
    matched <- merge(ours[c("year_month", "EPU")], external, by = "year_month")
    if (nrow(matched) >= 2L) cor(matched$EPU, matched$value, use = "complete.obs")
    plot_correlation(ours, external[c("year_month", "value")])

Match on month before calculating the correlation. Periods without both
series are excluded.

A49. Reconcile two runs or two workbooks

    first <- openxlsx::read.xlsx("first/epu_results.xlsx", sheet = "epu_history_long")
    second <- openxlsx::read.xlsx("second/epu_results.xlsx", sheet = "epu_history_long")
    comparison <- merge(first[c("country", "year_month", "EPU")],
                        second[c("country", "year_month", "EPU")],
                        by = c("country", "year_month"), all = TRUE,
                        suffixes = c("_first", "_second"))
    subset(comparison, is.na(EPU_first) | is.na(EPU_second) |
                         abs(EPU_first - EPU_second) > 1e-8)

Check both settings sheets and verify that the period, rules, keywords,
GDP, and history agree before comparing values.

A50. Check the archive before each release

    qc <- health_check(config$archive, config$keywords, countries = config$countries,
                        sample_files_per_country = 50L)
    stopifnot(isTRUE(qc$ok))
    release <- do.call(build_index, config)

The health check samples files. Use validate_archive() to inspect every
file and review the results before publishing.

A51. Refit the history after historical months change

    revised <- config
    revised$history <- baseline
    revised$cache <- FALSE
    revised$output <- file.path(project, "results", "EPU_2026_10_revised")
    revised_release <- do.call(build_index, revised)

Rebuild from the corrected archive and save a new history. A revised
baseline can change published values, so retain the prior release.

A52. Build another theme with your own groups

    climate <- build_index(archive, "climate_keywords.xlsx", selected,
                           start_month, end_month, history = baseline,
                           index = c("climate", "policy", "uncertainty"), name = "CPU",
                           output = file.path(output, "CPU"),
                           files = c("dashboard", "excel"))

Use the same archive with a dictionary containing your new theme. The
value column is named CPU.

A53. Read a saved workbook back into R

    book <- file.path(config$output, "epu_results.xlsx")
    openxlsx::getSheetNames(book)
    country_long <- openxlsx::read.xlsx(book, sheet = "epu_history_long")
    groups_long <- openxlsx::read.xlsx(book, sheet = "groups_history")
    settings <- openxlsx::read.xlsx(book, sheet = "settings")
    country_wide <- reshape(country_long[c("country", "year_month", "EPU")],
                            idvar = "year_month", timevar = "country", direction = "wide")

Use A43's workbook. The long sheet includes an explicit month column and
can be pivoted in R. The group sheet is present when the run included GDP.

MULTILINGUAL, WORLD, AND PUBLICATION WORKFLOWS

A54. Europe: French, Spanish, Portuguese, and English with quarterly GDP

    english_epu <- list(economic = c("economy", "growth"),
                        policy = c("government", "central bank", "budget"),
                        uncertainty = c("uncertainty", "uncertain"))
    europe_kw <- list(
      France = list(economic = c("économie", "croissance"),
                    policy = c("gouvernement", "banque centrale", "budget"),
                    uncertainty = c("incertitude", "incertain")),
      Spain = list(economic = c("economía", "crecimiento"),
                   policy = c("gobierno", "banco central", "presupuesto"),
                   uncertainty = c("incertidumbre", "incierto")),
      Portugal = list(economic = c("economia", "crescimento"),
                      policy = c("governo", "banco central", "orçamento"),
                      uncertainty = c("incerteza", "incerto")),
      Ireland = english_epu,
      "United Kingdom" = english_epu
    )
    europe <- list("Euro area" = c("France", "Spain", "Portugal", "Ireland"),
                   Europe = names(europe_kw))
    eu <- build_index(archive, europe_kw, names(europe_kw), start_month, end_month,
                      history = baseline, gdp = "gdp_quarterly.csv",
                      gdp_frequency = "quarterly", groups = europe,
                      title = "European Economic Policy Uncertainty Index",
                      output = file.path(output, "EPU_Europe"),
                      files = c("dashboard", "excel", "history"))

Use UTF-8 inputs. These are sample keyword lists. Expand them with the
word forms and phrases used by the newspapers in each country.

A55. Latin America: Spanish and Portuguese trade terms with GDP aliases

    spanish_trade <- list(trade = c("comercio exterior", "exportaciones", "arancel"),
                          policy = c("gobierno", "banco central", "política comercial"),
                          uncertainty = c("incertidumbre", "incierto"))
    latam_kw <- list(
      Brazil = list(trade = c("comércio exterior", "exportações", "tarifa"),
                    policy = c("governo", "Banco Central", "política comercial"),
                    uncertainty = c("incerteza", "incerto")),
      Mexico = spanish_trade,
      Argentina = spanish_trade,
      Chile = spanish_trade
    )
    latam <- list("South America" = c("Brazil", "Argentina", "Chile"),
                  "Latin America" = names(latam_kw))
    gdp_aliases <- setNames(c("Brazil", "Mexico"), c("Brasil", "México"))
    tpu_latam <- build_index(
      archive, latam_kw, names(latam_kw), start_month, end_month, history = baseline,
      index = c("trade", "policy", "uncertainty"), name = "TPU",
      gdp = "gdp_annual.csv", gdp_frequency = "annual",
      gdp_names = gdp_aliases, groups = latam,
      output = file.path(output, "TPU_LatAm"), files = c("dashboard", "excel")
    )

The GDP names map to folder names. Use the spelling present in your
actual files. Tailor terms to each country's vocabulary before publication.

A56. Middle East and South Asia: Arabic and English

    me_keywords <- "middle_east_south_asia_keywords.xlsx"
    kw <- dictionary_read(me_keywords)
    terms <- dictionary_to_table(kw)
    with(terms, table(country, group))
    regions_me <- list(Gulf = c("Saudi Arabia", "United Arab Emirates"),
                       "South Asia" = c("India", "Pakistan"))
    me <- build_index(archive, me_keywords, unlist(regions_me, use.names = FALSE),
                      start_month, end_month, history = baseline, gdp = gdp_file,
                      groups = regions_me,
                      output = file.path(output, "EPU_Middle_East_South_Asia"),
                      files = c("dashboard", "excel"))

Use Arabic-script terms for the Arabic newspapers and English terms for
the English-language ones. Keep the article files in UTF-8.

A57. One shared keyword list for several English-speaking countries

    shared <- list(economic = c("economy", "economic"),
                   policy = c("government", "central bank", "regulation"),
                   uncertainty = c("uncertainty", "uncertain"))
    anglo <- build_index(archive, shared,
                         c("United States", "United Kingdom", "Canada", "Australia"),
                         start_month, end_month, history = baseline)
    result_table(anglo)

A list that names keyword groups directly applies to every selected
country. Use a country-specific list as in A3 when terms differ.

A58. Build a world index from the reference table

    ref <- countries()
    ref$name[ref$iso3 == "USA"] <- "United States"
    ref$name[ref$iso3 == "GBR"] <- "United Kingdom"
    folders <- list.dirs(archive, full.names = FALSE, recursive = FALSE)
    setdiff(folders, ref$name)
    members <- subset(ref, name %in% folders & !is.na(continent) & nzchar(continent))
    continents <- lapply(split(members$name, members$continent), sort)
    continents$World <- sort(unique(members$name))
    world <- build_index(archive, keywords, continents$World, start_month, end_month,
                         history = baseline, gdp = gdp_file, groups = continents,
                         output = file.path(output, "EPU_World"),
                         files = c("dashboard", "excel", "history"))

Review unmatched folder names before publishing. This run includes the
archive countries matched to reference rows with a continent. Supply
keywords and GDP for the countries you intend to group.

A59. Build several themes from one archive

    themes <- list(EPU = c("economic", "policy", "uncertainty"),
                   TPU = c("trade", "policy", "uncertainty"),
                   PU = c("policy", "uncertainty"))
    for (theme in names(themes)) {
      result <- build_index(archive, keywords, selected, start_month, end_month,
                            history = baseline, index = themes[[theme]], name = theme,
                            output = file.path(output, "themes"), files = "excel",
                            verbose = FALSE)
      print(result_table(result))
    }

The matching keyword groups must exist for every selected country.
Each index writes its own workbook, such as epu_results.xlsx.

A60. Make a chart for publication

    series <- subset(eu$groups, group == "Euro area")
    series <- series[order(series$year_month), ]
    stopifnot(nrow(series) > 0L)
    dates <- as.Date(paste0(series$year_month, "-01"))
    events <- c("2020-03" = "COVID-19", "2022-03" = "Russia-Ukraine war")
    hits <- match(names(events), series$year_month)
    present <- !is.na(hits)

    png(file.path(output, "euro_area_epu.png"), width = 2000, height = 800, res = 200)
    plot(dates, series$index, type = "l", col = "#1F6FEB", lwd = 2,
         xlab = "", ylab = "Index", main = "Euro-area economic policy uncertainty")
    abline(h = 100, col = "grey60")
    abline(v = as.Date(paste0(baseline[2], "-01")), lty = 2, col = "grey60")
    text(dates[hits[present]], series$index[hits[present]],
         labels = unname(events[present]), pos = 3, cex = 0.8)
    dev.off()

Use A54's group result. For a country chart, select a single country
from a result's country table and plot its value column, such as EPU.


4. GDP DATA DETAILS
-------------------

Supported frequency values are "auto", "annual", "quarterly", and
"monthly". With "auto", the frequency is inferred from period labels.

Typical long layouts:

    Country, Year, GDP
    Country, Quarter, GDP
    Country, Month, GDP
    Country, Date, GDP

A wide layout has one period column and one numeric column per country:

    Date, Algeria, Angola, ...

Common accepted period labels include:

  - Annual: 2015
  - Quarterly: 2015Q1, 2015-Q1, Q1 2015
  - Monthly: 201501, 2015-01, 2015M01, Jan 2015
  - Full dates: 2015-01-01 or Excel dates

Annual values are placed in January and interpolated to the next year.
Quarterly values are placed in the quarter's first month and interpolated
to the next quarter. Monthly values are used directly, with missing
months filled by interpolation. The last value is held flat through the
requested end month.

Use aggregate_monthly_gdp() to inspect converted values:

    monthly_gdp <- aggregate_monthly_gdp(
      "gdp_quarterly.csv",
      end = "2026-10"
    )

    head(monthly_gdp)
    attr(monthly_gdp, "frequency")
    attr(monthly_gdp, "periods")

For unusual column names, specify country_col, period_col, and value_col
in aggregate_monthly_gdp(). Avoid mixing annual, quarterly, and monthly
periods in one GDP file. Seasonal GDP should be seasonally adjusted or
annualized before it is used for monthly group weights.


5. ANALYSIS AND PLOTTING TOOLS
------------------------------

These functions work on result tables or relevant parts of the result:

    table <- result$country

    summarize_index(table)
    describe_index(table)
    top_index(table, 5)
    print_period(table, "2026-01", "2026-10")

    resample_index(table, "Q")
    rebase_index(table, c("2020-01", "2020-12"))
    smooth_index(table, 3)

Charts require ggplot2:

    plot_index(table)
    plot_compare(table, countries = c("Nigeria", "Ghana"))
    plot_regions(result$groups)
    plot_heatmap(table)
    plot_rank(table, "2026-10")
    plot_rolling(table, 3)
    plot_distribution(table, kind = "box")
    plot_components(result$counts)
    plot_history(result$history)
    plot_dashboard(table)

plot_dashboard() also requires patchwork. plot_correlation() compares one
country with a monthly external series:

    external <- data.frame(
      year_month = c("2025-01", "2025-02"),
      value = c(1.2, 1.5)
    )

    nigeria <- subset(table, country == "Nigeria")
    plot_correlation(nigeria, external)

Save charts with:

    save_plot(plot_index(table), "chart.png")
    theme_index("dark")


6. REPORTS, DATABASES, AND EXTERNAL WORKFLOWS
--------------------------------------------

Reports:

    report_index(table, "report.html")
    save_report(table, "report.md")
    save_report(table, "report.docx")
    save_report(table, "report.pdf")

DOCX requires officer. PDF requires rmarkdown, Pandoc, and LaTeX.

Database export uses a connection created by the user:

    save_sql(table, connection, "epu")

This requires DBI and a database driver. Google Sheets export:

    save_gsheet(table, "spreadsheet-id-or-url")

This requires googlesheets4. Authenticate with googlesheets4 before
exporting when automatic interactive authentication is not appropriate.

For a one-call data-frame workflow:

    no_history <- run_index(
      archive, keywords,
      start = "2024-01", end = "2026-10",
      countries = "Nigeria"
    )

    scored <- run_index_with_history(
      archive, keywords,
      windows = list(c("2026-01", "2026-10")),
      history_start = "2015-01",
      history_end = "2025-12"
    )

run_index_with_history() returns a list containing result and history.
For lower-level processing, use the building blocks:

    dictionary <- dictionary_read("my_keywords.xlsx")
    counts <- index_count_archive(
      archive, dictionary,
      groups = c("trade", "policy", "uncertainty")
    )
    history <- index_fit_history(counts, "2015-01", "2025-12")
    scored <- index_score(counts, history)

    batches <- articles_for_each_batch(archive, identity, countries = "Ghana",
                                       start = "2026-01", end = "2026-03")
    articles <- do.call(rbind, batches)
    unique_articles <- dedup_dedupe(articles)
    counts_from_articles <- index_count(unique_articles, dictionary)

Alternative weights include:

    weights_gdp("my_gdp.csv", value_col = "GDP")
    weights_population("population.csv")

Use equal weights by passing the weight function itself:

    aggregate_index(scored, weights = weights_equal, groups = regions)

For composite weights, build a table with country, year_month, and at
least two numeric indicators:

    pca_weights <- weights_pca(
      indicator_table,
      columns = c("gdp", "population")
    )

An existing column can be used as a custom weight:

    custom_weights <- weights_custom("my_weight")
    aggregate_index(scored, weights = custom_weights, groups = regions)


7. INTERACTIVE RESEARCH STUDIO
------------------------------

Install shiny if needed:

    install.packages("shiny")

From the package directory, start the app:

    shiny::runApp()

The Research Studio can:

  - build EPU, TPU, energy, or custom keyword-group indices;
  - select countries, date ranges, history, GDP, and matching rules;
  - view index analytics, country rankings, and heatmaps;
  - inspect group aggregation;
  - validate a keyword dictionary;
  - scan archive coverage and run archive diagnostics;
  - export results and download an HTML report;
  - show environment information and run package tests.


8. EXCEL QA WORKBOOK FROM JUNIT XML
-----------------------------------

The standalone script converts pytest-compatible JUnit XML into an Excel
workbook. Install xml2 and openxlsx if they are not already installed.

From the package directory, run:

    Rscript build_excel_report.R test_results.xml test_results.xlsx

The workbook contains an executive summary, module statistics, and
individual test details.


9. CHECK ARCHIVES AND KEYWORDS BEFORE A LONG RUN
------------------------------------------------

    coverage(archive)
    validate_archive(archive)
    health_check(archive, "my_keywords.xlsx")

    dictionary <- dictionary_read("my_keywords.xlsx")
    dictionary_coverage(dictionary, archive)

These checks help identify missing months, unreadable files, absent
columns, and countries or keyword groups with little or no coverage.


10. COMMON PROBLEMS
-------------------

Archive folder not found:
  Check the path and confirm it contains country folders.

Country name not found:
  Use the spelling in the archive's country folder name.

Country has no keywords or a keyword group is empty:
  Add terms for every required group, or use a shared "*" dictionary entry.

Index requires at least two groups:
  Supply two or more names in the index argument.

Country groups require GDP:
  Supply gdp = "file.csv" and a named groups list.

GDP country not matched:
  Add the country to the GDP file or map the GDP name with gdp_names.

GDP frequency cannot be read:
  Use a supported period label or explicitly set gdp_frequency.

Different GDP values for the same country and period:
  Keep one consistent value per country and period.

Excel, chart, report, or Shiny feature says a package is missing:
  Install the named optional R package.

Python or CAPEnewsindex is unavailable:
  Use options(capenewsindex.engine = "r") before calling build_index(),
  or install Python CAPEnewsindex in the selected interpreter.

Values in a short run are centered near 100:
  This is the no-history scaling. Supply a fixed history period to compare
  against a stable baseline.

Numbers differ from another run:
  Compare package version, rules, keywords, archive data, GDP, country
  groups, and history period.


11. OUTPUTS AND DEFAULTS TO REMEMBER
------------------------------------

build_index() returns an ni_index_result object. By default, its output
is not written to disk unless output is supplied. The Python engine
defaults to an offline HTML dashboard and an Excel workbook. The R engine
defaults to Excel. To use the same set of exports on either engine, set
files explicitly. Request "history" explicitly to add history.json.

The standalone R scanner, index_count_archive(), defaults to workers = 1
and cache = FALSE. Its persistent count cache is invalidated when an
archive file changes.

Use help in R for full arguments and details:

    ?build_index
    ?result_save
    ?index_count_archive
    ?aggregate_monthly_gdp
    ?rules

