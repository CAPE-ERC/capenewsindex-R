# capenewsindex

[![R-CMD-check](https://github.com/CAPE-ERC/capenewsindex-R/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/CAPE-ERC/capenewsindex-R/actions/workflows/R-CMD-check.yaml)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE.md)

Build news-based uncertainty indices (EPU, TPU, or any index you define from
two or more keyword groups) from newspaper archives, for any country and
language, using the Baker, Bloom and Davis (2016) method.

You supply the articles, the keywords and, for group indices, the GDP. One
call gives you country indices (with and without a history period) and
GDP-weighted indices for groups of countries you define.

This is the **R counterpart** of the Python
[`CAPEnewsindex`](https://github.com/CAPE-ERC/cape-newsindex) library,
developed by **CAPE Economic Research and Consulting**. It ports the core
pipeline -- keyword dictionaries, article reading, matching, deduplication,
index construction, GDP-weighted group aggregation, reporting, plotting,
offline dashboards and the interactive research app.

**Contents:** [Install](#install) · [Quick start](#quick-start) · [What you need](#what-you-need) · [Use cases](#use-cases) · [More tools](#more-tools) · [Reference](#reference) · [Rules](#rules-same-results-as-the-cape-epu-index) · [Scope of this port](#scope-of-this-port) · [Development](#development) · [Citation](#citation)

For worked R examples, see the [complete use-case guide](README.txt).
Its 60 examples follow the Python user manual's A1–A60 numbering.

---

## Install

```r
# install.packages("remotes")
remotes::install_github("CAPE-ERC/capenewsindex-R")
```

For the Python-backed engine, install CAPEnewsindex in the interpreter R
will use:

```sh
python -m pip install "CAPEnewsindex[excel]"
```

For a standalone R session, set `options(capenewsindex.engine = "r")`.
Python is required only when `build_index()` uses the Python engine.

| Suggested package | Adds |
| --- | --- |
| `ggplot2` | charts (`plot_index()`, `result_plot()`, and the other `plot_*()` functions) |
| `patchwork` | combined dashboard plot (`plot_dashboard()`) |
| `openxlsx` | the Excel workbook (`save_excel()`, `result_save(..., files = "excel")`) |
| `arrow` | `.parquet` files |
| `shiny` | interactive Research Studio (`app.R`) |
| `DBI`, `googlesheets4`, `officer`, `rmarkdown` | SQL/Google Sheets exports and DOCX/PDF reports |
| `xml2` | standalone test-results workbook builder (`build_excel_report.R`) |

## Quick start

```r
library(capenewsindex)
options(capenewsindex.engine = "r")

result <- build_index(
  archive   = "C:/data/Scrapped_Top_Articles",
  keywords  = "my_keywords.xlsx",
  countries = c("Nigeria", "Ghana"),
  history   = c("2015-01", "2025-12"),
  output    = "my_results",
  files     = c("dashboard", "excel")
)
result_show(result)
```

## What you need

| Input | Form |
| --- | --- |
| **Archive** | `<archive>/<country>/<newspaper>/<YYYY-MM>/*.csv(.gz)`, columns `site, date, title, url, text`. Folder names are the country, newspaper and month names used everywhere. |
| **Keywords** (required) | `.xlsx`/`.csv` (columns `country, group, term`), `.txt` (`[Country]`, then `group:` lines, one term per line), `.json`, or an R list. A group-only R list shares its terms across the selected countries. |
| **GDP** (only for group indices) | CSV/Excel or data frame, **annual** (`2015`), **quarterly** (`2015Q1`) or **monthly** (`201501`, `2015-01`): a country, a period and a GDP column, or a period column plus one column per country. Turned into months (log-linear). |

---

## Use cases

The sections below follow the Python README's 12 core workflows.
See the [complete use-case guide](README.txt) for the 60 worked examples.

**1. One country, or several, or all.**
```r
build_index(archive, keywords, "Nigeria", "2024-01", "2026-10")
build_index(archive, keywords, c("Nigeria", "Ghana"), "2024-01")   # end = latest month
build_index(archive, keywords, "all")                              # every country, every month
```

**2. No history** (scaled on `start`..`end`, so 100 = that window's average). Use this for exploring.
```r
build_index(archive, keywords, c("Nigeria", "Ghana"), "2024-01", "2026-10")
```

**3. With history** (100 = the history-period average). Use this for publishing. Reusing the same history, keywords, and rules keeps earlier scores stable when the underlying articles stay the same.
```r
result <- build_index(archive, keywords, c("Nigeria", "Ghana"), "2015-01", "2026-10",
                       history = c("2015-01", "2025-12"))
```
You get both versions: `result$country` (with history) and `result$no_history`.
Choose `version = "history"`, `"no history"` or `"both"` in the result helpers.

**4. Any index.** Pass two or more keyword groups, plus an optional acronym:
```r
build_index(archive, keywords, index = c("economic", "policy", "uncertainty"))
build_index(archive, keywords, index = c("trade", "policy", "uncertainty"))
build_index(archive, keywords, index = c("energy", "policy", "uncertainty"), name = "EgPU")
build_index(archive, keywords, index = c("policy", "uncertainty"))
build_index(archive, keywords, index = c("economic", "policy", "uncertainty", "value_chain"))
```

Every selected country needs terms for every group used by the run.

**5. Group indices** (GDP-weighted), for groups you define on any continent:
```r
regions <- list(
  West = c("Nigeria", "Ghana", "Senegal"),
  East = c("Kenya", "Ethiopia"),
  North = c("Egypt", "Morocco")
)
regions$Combined <- sort(unique(unlist(regions, use.names = FALSE)))
result <- build_index(archive, keywords, "all", "2015-01", "2026-10", history = c("2015-01", "2025-12"),
                       gdp = "my_gdp.csv", groups = regions)
result$groups
result$groups_no_history
```

- **No built-in regions.** Without `groups`, all countries form one group.
- **Only countries with GDP** are in a group.
- **GDP frequency** defaults to `"auto"` and is inferred from the period labels. Set `"annual"`, `"quarterly"`, or `"monthly"` if you want to specify it.
- **`countries()`** (an ISO table with UN regions) helps build groups.

**6. GDP names that differ from your folders.**
```r
gdp_names <- c("Burkina Faso" = "Burkina-Faso", "Cabo Verde" = "Cape Verde")
build_index(archive, keywords, gdp = "my_gdp.csv", gdp_names = gdp_names)
```

**7. Keywords from the template.** The bundled CAPE dictionary covers 54 African countries; it is only used if you write it out.
```r
keywords_template("my_keywords.xlsx", countries = c("Nigeria", "Ghana"))   # or .csv / .txt / .json
kw <- dictionary_read("my_keywords.xlsx")
dictionary_validate(kw)
dictionary_save_keywords(kw, "keywords.json")
```

**8. Update monthly with a fixed history.** Keep the same history dates and extend `end`, or save the scaling once and reuse it. Use the same keywords and rules.

```r
selected <- c("Nigeria", "Morocco")
build_index(archive, keywords, selected, "2015-01", "2026-10",
            history = c("2015-01", "2025-12"), output = "EPU_base",
            files = c("dashboard", "excel", "history"))
build_index(archive, keywords, selected, "2026-11", "2026-11",
            history = "EPU_base/history.json", output = "EPU_2026_11",
            files = c("dashboard", "excel"))
```

Use absolute paths if the two commands run from different working directories.

**9. Look at the results.**
```r
result_show(result, months = 12, version = "history")
result_plot(result)
result_table(result)
result_wide(result)
result$country
result$no_history
result$groups
result$counts
result$keywords
result$skipped_files
```

**10. Save.**
```r
result_save(result, "out")                                 # Excel workbook
result_save(result, "out", files = "all")                   # + CSV + PNG chart + offline dashboard
result_save(result, "out", files = c("excel", "history"), version = "history")
dashboard_write(result, "out/epu_dashboard.html", title = "Africa EPU Index")
```

**11. Control speed and progress.** Set `workers = 4L` to read in parallel, `cache = FALSE` to reread files, or `verbose = FALSE` for a quiet run. The standalone R engine defaults to one worker and no cache. The Python engine picks its workers and enables caching by default.

**12. Choose CAPE or legacy rules.** The default `rules = "cape"` uses the CAPE EPU conventions. Use `rules = "legacy"` for the earlier conventions. See [Rules](#rules-same-results-as-the-cape-epu-index) below.

---

## More tools

These all work on any result table. Your index column (`EPU`, `TPU`, ...) is found automatically.

```r
# Check data before a long run
coverage(archive); validate_archive(archive); health_check(archive, "my_keywords.xlsx")
dictionary_coverage(dictionary_read("my_keywords.xlsx"), archive)

# Summaries and transformations
t <- result$country
summarize_index(t); describe_index(t); top_index(t, 5); print_period(t, "2026-01", "2026-10")
resample_index(t, "Q"); rebase_index(t, c("2020-01", "2020-12")); smooth_index(t, 3)

# Charts (ggplot2)
plot_index(t); plot_compare(t, countries = c("Nigeria", "Ghana")); plot_regions(result$groups)
plot_heatmap(t); plot_rank(t, "2026-10"); plot_rolling(t, 3); plot_distribution(t, kind = "box")
plot_components(result$counts); plot_history(result$history); plot_dashboard(t)
plot_correlation(subset(t, country == "Nigeria"), external_series); save_plot(plot_index(t), "chart.png")

# Reports and files
report_index(t, "report.html"); save_result(t, "epu.csv"); save_excel(t, "epu.xlsx", sheet_by = "country")
save_report(t, "epu.docx"); save_report(t, "epu.pdf")
save_sql(t, db_connection, "epu"); save_gsheet(t, "spreadsheet-id")
save_all(list(country = t, groups = result$groups), "out", formats = c("csv", "xlsx"))
```

The standalone QA workbook tool reads pytest-compatible JUnit XML:

```powershell
Rscript build_excel_report.R test_results.xml test_results.xlsx

# DataFrame versions of build_index (EPU groups)
t <- run_index(archive, keywords, "2024-01", "2026-10", countries = "Nigeria")
out <- run_index_with_history(archive, keywords, windows = list(c("2026-01", "2026-10")),
                               history_start = "2015-01", history_end = "2025-12")

# Building blocks
kw      <- dictionary_read("my_keywords.xlsx")
counts  <- index_count_archive(archive, kw, groups = c("trade", "policy", "uncertainty"))
history <- index_fit_history(counts, "2015-01", "2025-12"); scored <- index_score(counts, history)
gdp_w   <- weights_gdp("my_gdp.csv", value_col = "GDP", aliases = c("Burkina Faso" = "Burkina-Faso"))
aggregate_index(scored, gdp_w, groups = regions)    # also weights_equal / weights_population / weights_pca
batches <- articles_for_each_batch(archive, identity, countries = "Ghana",
                                   start = "2026-01", end = "2026-03")
articles <- dedup_dedupe(do.call(rbind, batches))
index_count(articles, kw)
```

---

## Reference

### `build_index()` settings

`build_index()` returns an R `ni_index_result`. By default it uses Python's
CAPEnewsindex through the `python` on your PATH, or the interpreter set by
`options(capenewsindex.python = "path/to/python")`.
Use `options(capenewsindex.engine = "r")` for the standalone R implementation.

| Setting | Meaning | Default |
| --- | --- | --- |
| `archive`, `keywords` | archive folder; keyword file or list | required |
| `countries` | a name, a vector, or `"all"` | `"all"` |
| `start`, `end` | `"YYYY-MM"` | first / latest month in the archive |
| `history` | `c("YYYY-MM", "YYYY-MM")` or a `history.json` path, or a `ni_history` object | none (no history only) |
| `index`, `name` | 2+ keyword groups; your acronym | EPU groups; initials |
| `gdp`, `gdp_names` | GDP file or data frame; name renames | none |
| `gdp_frequency` | `"auto"`, `"annual"`, `"quarterly"` or `"monthly"` | `"auto"` |
| `groups` | `list("Group" = c(countries))` (needs `gdp`) | one group of all countries |
| `rules` | `"cape"` (as the CAPE EPU index) or `"legacy"` | `"cape"` |
| `title` | dashboard heading | automatic |
| `output`, `files` | folder; any of `dashboard`, `excel`, `csv`, `chart`, `history`, `all` | no folder; dashboard and Excel with Python, Excel with R |
| `verbose` | print progress | `TRUE` |
| `workers` | parallel archive-file readers | automatic with Python, one with R |
| `cache` | reuse saved counts, with an optional cache path | on with Python, off with R |

### Method

1. **Classify.** An article counts when its title or text has a term from every keyword group. Terms match as whole words or phrases, ignoring case. Duplicates are removed per country and month.
2. **Share.** `S_it` = matching articles / all articles, for newspaper *i* in month *t*.
3. **Standardise.** `N_it = S_it / sigma_i`, where `sigma_i` is the newspaper's standard deviation over the scaling period.
4. **Index.** `index_t = 100 * M_t / mu`, where `M_t` is the mean of `N_it` across newspapers and `mu` is the mean of `M_t` over the scaling period.
5. **Group index.** Each country's index becomes a z-score over the scaling period. The group is the GDP-weighted average of those z-scores, shown as 100 + 10 x the standardised value.

Reference: Baker, Bloom and Davis (2016), *Quarterly Journal of Economics* 131(4), 1593-1636.

---

## Rules: same results as the CAPE EPU index

With the default `rules = "cape"`, this library follows the same conventions as
CAPE's own EPU index, so the same archive, keywords, GDP, groups and history
give the same numbers. `rules = "legacy"` uses the library's earlier
conventions (HTML-decoded text, `site`/`date` columns, countries without an
index dropped from their group, GDP re-read every month). See `?rules` for
the full comparison table.

---

## Scope of this port

This R package covers the core pipeline: `match`, `dictionary`, `dedup`,
`articles`, `index`, `aggregate`, `weights`, `pipeline`, `diagnostics`,
`report`, `save`, `plot`, offline HTML dashboards and the
`build_index()`/`ni_index_result` API.

The interactive research interface is available as a Shiny app in `app.R`
(install the optional `shiny` package, then run `shiny::runApp()` from this
package directory).

The standalone R scanner (`index_count_archive()`) defaults to one worker and
no cache. When enabled, its count cache is invalidated by archive file changes.

## Development

```r
# install.packages(c("devtools", "roxygen2", "testthat"))
devtools::load_all()
devtools::document()
devtools::test()
devtools::check()
```

## Citation

```
CAPE Economic Research and Consulting. capenewsindex: news-based uncertainty indices from
newspaper archives (R port). https://github.com/CAPE-ERC/capenewsindex-R

Baker, S. R., Bloom, N. and Davis, S. J. (2016). Measuring Economic Policy Uncertainty.
Quarterly Journal of Economics, 131(4), 1593-1636.
```

MIT License (c) 2026 Shakir Adeyemi Tewogbade and CAPE Economic Research and Consulting
