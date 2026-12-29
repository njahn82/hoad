# Hybrid Open Access Dashboard

Source of the [dashboard](https://njahn82.github.io/hoad/) on publisher-provided open access in journals of publishers with a hybrid portfolio. It shows publication models, licences, agreements and open metadata for research articles and reviews since 2019, by country, publisher, agreement and journal.

The numbers come from the data package [jn_analytics](https://github.com/njahn82/jn_analytics), published on [Hugging Face](https://huggingface.co/datasets/najkoja/jn_analytics). This repository counts and draws; it corrects no data. Errors in the data go to `data-raw/data_issues.md` in `jn_analytics`.

## Build

You need R, [Quarto](https://quarto.org) 1.11, the [DuckDB command line tool](https://duckdb.org) 2.0 and [Node.js](https://nodejs.org). Run everything from this folder.

```bash
Rscript -e 'pak::local_install_deps()'
Rscript site/R/data.R      # download the data release, about 900 MB
Rscript site/R/figures.R   # chart tables, site/figures/
Rscript site/R/check-totals.R # the same number is the same in all chart tables
Rscript site/R/viewer.R    # one row per article for the data viewer, site/figures/viewer/
Rscript site/R/pages.R     # one index.qmd per country, publisher and agreement
quarto render site         # the site, site/_site/
node site/R/check-viewer.mjs  # the data viewer counts the same as the charts
Rscript site/R/check.R     # pages, links and size
```

After a change to one page, render only that page, for example `quarto render site/countries/DE/index.qmd`. To look at the site:

```bash
python3 -m http.server 8765
```

Then open <http://localhost:8765/site/_site/>.

On GitHub, `.github/workflows/site.yaml` runs the same steps on every push to `main` and publishes the result on GitHub Pages. R and its packages have fixed versions, set in the same file. It keeps the chart tables in the release `chart-tables` and computes them again only when a script, list, query or data release behind them changes. A pull request is built, but not published. Its tables are used again after the merge.

## Add a page

Which countries, publishers and agreements have a page is set in three lists in `site/R/`:

| List | One row per | Columns |
|---|---|---|
| `country-pages.csv` | country | `country_code`; `openapc`: TRUE to offer OpenAPC in the data viewer |
| `publisher-pages.csv` | publisher | `page`: folder name; `publisher`: name as in the data; `because`: why it has a page |
| `agreement-pages.csv` | consortium and publisher | `page`: folder name; `country_code`; `consortium`: name on the page; `publisher`; `agreements`: IDs of consecutive agreements, separated by `\|`; `region`: for the title, if the agreements cover only a part of the country, else empty |

Add a row, then run `figures.R`, `viewer.R`, `pages.R` and `quarto render site`. An agreement needs a page of its country, and one of its agreements must run in the last complete year. `figures.R` stops with a message if not.

For a country, compare the agreements with the [OA Forward Registry](https://oaforward.org/community-resources/agreement-registry/) first. If the release lacks entries or dates, list them in `site/R/registry-<CC>.csv`, as in `registry-DE.csv`. Only with this list does the page say "no later record".

## The code

| To change | Go to |
|---|---|
| the years, the data release, limits such as the 5% hybrid articles | `site/R/settings.R` |
| what an indicator counts, or its name | `site/R/indicators.R` |
| a chart table | `site/R/figures/`, one file per step; `site/R/figures.R` runs them in order |
| the article table of the data viewer | `site/R/sql/`, run by `site/R/viewer.R` |
| a chart, a table or a sentence that several pages share | `site/R/components/`, one file per topic |
| colours, text in charts, the look of tables | `site/R/theme.R` for charts, `site/assets/styles.css` for pages |
| the text or order of a page | its `index.qmd`, or the shared `_country.qmd`, `_publisher.qmd`, `_agreement.qmd` |
| what happens in the browser | `site/assets/`, one script per task |

To find the code behind something on a page, search `site/` for a few words of its heading. To find what writes a table in `site/figures/`, search `site/R/figures/` for its name.

R code follows the [tidyverse style guide](https://style.tidyverse.org) and is formatted with [Air](https://posit-dev.github.io/air/), which Positron and RStudio can run when a file is saved. The settings are in `air.toml`. In a terminal, run `air format site/R`.

Before changing how something is counted, write the tables to another folder and compare them with the present ones. This takes about ten minutes:

```bash
Rscript site/R/figures.R /tmp/figures-new
diff -rq site/figures /tmp/figures-new
```

The folder `viewer` is missing in the new one, because `viewer.R` writes it. If only the files differ that you expect, run the steps under "Build". `check-totals.R` and `check-viewer.mjs` stop with a message if two tables, or a table and the data viewer, no longer agree.

## New data release

Change `data_release` in `site/R/settings.R`, then run all steps and `node site/R/skill.mjs`. Right after `data.R`, run `Rscript site/R/release.R` once: it keeps the totals of the release in `data/releases/`, and the page "Changes since the last release" compares the two latest ones. Write what is counted differently into `notes.md` there.

The years are set in the same file. `y1` is the last complete year. The numbers at the top of a page, the rankings and the changes use it. `so_far` is a year the release covers in part; the charts per year and the year menus show it as "2026 so far". With the first release of 2027, set `y1 <- 2026` and `so_far <- NULL`.

## Folders

| Folder | Content |
|---|---|
| `site/index.qmd`, `countries/`, `publishers/`, `agreements/`, `journals/`, `data/`, `releases/` | the pages, `index.qmd` is the overview; `_country.qmd`, `_publisher.qmd` and `_agreement.qmd` are shared by all pages of their kind |
| `site/R/` | settings, lists and scripts, see "The code" |
| `skills/hoad-open-access/` | agent skill: lets a language model answer questions with queries on the article table |
| `site/assets/` | styles, fonts, scripts of the tables and the data viewer, DuckDB |
| `data/` | two tables the data release does not have yet, and the totals of each release in `releases/` |

Counting rules and design decisions are in [site/README.md](site/README.md).

For language models, [`llms.txt`](https://njahn82.github.io/hoad/llms.txt) lists all pages with their text versions.

## Licence and contact

The code is under the [MIT License](LICENSE). The data, charts and chart tables are CC0, except those from OpenAPC: `data/openapc.parquet` and tables made from it are under the [Open Database License 1.0](https://opendatacommons.org/licenses/odbl/1-0/). The dates of agreements come from the OA Forward Registry, whose site is under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/): name it as a source. The logo in `site/assets/logos/` belongs to the library. The font and DuckDB in `site/assets/` keep their own licences, see `OFL.txt` and `duckdb/README.md` there.

Contact: Najko Jahn, <najko.jahn@sub.uni-goettingen.de>
