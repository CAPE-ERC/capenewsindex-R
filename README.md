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
index construction, GDP-weighted group aggregation, reporting and plotting.
(The Python library's self-contained HTML dashboard and standalone Excel
report builder are not yet ported -- see [Scope](#scope-of-this-port)).

**Contents:** [Install](#install) · [Quick start](#quick-start) · [What you need](#what-you-need) · [Use cases](#use-cases) · [More tools](#more-tools) · [Reference](#reference) · [Rules](#rules-same-results-as-the-cape-epu-index) · [Scope of this port](#scope-of-this-port) · [Development](#development) · [Citation](#citation)

---

## Install

```r
# install.packages("remotes")
remotes::install_github("CAPE-ERC/capenewsindex-R")
```

| Suggested package | Adds |
| --- | --- |
| `ggplot2` | charts (`plot_index()`, `result_plot()`, and the other `plot_*()` functions) |
| `openxlsx` | the Excel workbook (`save_excel()`, `result_save(..., files = "excel")`) |
| `arrow` | `.parquet` files |

## Quick start

```r
library(capenewsindex)

result <- build_index(
  archive   = "C:/data/Scrapped_Top_Articles",
  keywords  = "my_keywords.xlsx",
  countries = c("Nigeria", "Ghana"),
  history   = c("2015-01", "2025-12"),
  output    = "my_results"             # EPU_results.xlsx
)
result_show(result)
```

## What you need

| Input | Form |
| --- | --- |
| **Archive** | `<archive>/<country>/<newspaper>/<YYYY-MM>/*.csv(.gz)`, columns `site, date, title, url, text`. Folder names are the country, newspaper and month names used everywhere. |
| **Keywords** (required) | `.xlsx`/`.csv` (columns `country, group, term`), `.txt` (`[Country]`, then `group:` lines, one term per line), `.json`, or an R list. A country `*` applies to every country. |
| **GDP** (only for group indices) | CSV/Excel or data frame, **annual** (`2015`), **quarterly** (`2015Q1`) or **monthly** (`201501`, `2015-01`): a country, a period and a GDP column, or a period column plus one column per country. Turned into months (log-linear). |

---

## Use cases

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

**3. With history** (100 = the history-period average; past values never change). Use this for publishing.
```r
result <- build_index(archive, keywords, c("Nigeria", "Ghana"), "2015-01", "2026-10",
                       history = c("2015-01", "2025-12"))
```
You get both versions: `result$country` (with history) and `result$no_history`.

**4. Any index.** Pass two or more keyword groups, plus an optional acronym:
```r
index = c("economic", "policy", "uncertainty")                # EPU (default)
index = c("trade", "policy", "uncertainty")                    # TPU
index = c("energy", "policy", "uncertainty"); name = "EgPU"
index = c("policy", "uncertainty")                             # PU
```

**5. Group indices** (GDP-weighted), for groups you define on any continent:
```r
regions <- list(
  West = c("Nigeria", "Ghana", "Senegal"),
  East = c("Kenya", "Ethiopia")
)
result <- build_index(archive, keywords, "all", "2015-01", "2026-10", history = c("2015-01", "2025-12"),
                       gdp = "my_gdp.csv", groups = regions)
result$groups
```
- **No built-in regions.** Without `groups`, all countries form one group.
- **Only countries with GDP** are in a group.
- **`countries()`** (an ISO table with UN regions) helps build groups.

**6. GDP names that differ from your folders.**
```r
gdp_names <- c("Burkina Faso" = "Burkina-Faso", "Cabo Verde" = "Cape Verde")
```

**7. Keywords from the template.** The bundled CAPE dictionary covers 54 African countries; it is only used if you write it out.
```r
keywords_template("my_keywords.xlsx", countries = c("Nigeria", "Ghana"))   # or .csv / .txt / .json
dictionary_validate(dictionary_read("my_keywords.xlsx"))                  # empty groups, overlaps
```

**8. Look at the results.**
```r
result_show(result, months = 12, version = "history")
result_plot(result)
result_table(result)
result$country; result$no_history; result_wide(result); result$groups; result$counts; result$keywords
```

**9. Save.**
```r
result_save(result, "out")                                 # Excel workbook
result_save(result, "out", files = "all")                   # + CSV + PNG chart
result_save(result, "out", files = c("excel", "history"), version = "history")
```

**10. Same numbers as the CAPE EPU index, or as an older library run.** The default `rules = "cape"` follows the CAPE index exactly; `rules = "legacy"` gives the earlier, pre-CAPE-parity rules. See [Rules](#rules-same-results-as-the-cape-epu-index) below.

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
plot_components(result$counts); save_plot(plot_index(t), "chart.png")

# Reports and files
report_index(t, "report.html"); save_result(t, "epu.csv"); save_excel(t, "epu.xlsx", sheet_by = "country")
save_all(list(country = t, groups = result$groups), "out", formats = c("csv", "xlsx"))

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
articles <- read_articles(archive, countries = "Ghana"); dedup_dedupe(articles); index_count(articles, kw)
```

---

## Reference

### `build_index()` settings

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
| `title` | chart heading | automatic |
| `output`, `files` | folder; any of `excel`, `csv`, `chart`, `history`, `all` | none; `"excel"` |
| `verbose` | print progress | `TRUE` |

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
`report`, `save`, `plot` and the `build_index()`/`ni_index_result` API.

**Not yet ported** from the Python library:

- the self-contained HTML dashboard (`dashboard.py`/`app.py`);
- the standalone Excel report builder script (`build_excel_report.py`);
- `save_sql()`/`save_gsheet()`/`.docx`/`.pdf` report export;
- the parallel, cached "fast" archive scanner (`fastscan.py`) -- this port
  reads files sequentially; a future release may add a parallel/cached
  reader for very large archives.

These are tracked as follow-up work; contributions are welcome.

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
