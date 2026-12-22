# The dashboard as a site

Started 21 December 2026 from the drafts in `../draft-v2/` and the style guide in `../review/hoad-v1-v2-review.pdf` (pages 2 to 10). Nothing outside this folder was changed.

## One folder per page

| Address | Source | State |
|---|---|---|
| `overview/` | `overview/index.qmd` | reworked with the style guide |
| `data/` | `data/index.qmd` | moved from `draft-v2/data.qmd`, new paths and labels |
| `countries/` | `countries/index.qmd` | placeholder, moves next |
| `agreements/` | `agreements/index.qmd` | placeholder; one folder per agreement planned, e.g. `agreements/els2023deal/` |
| `journals/` | `journals/index.qmd` | placeholder |

`index.qmd` at the top sends visitors to `overview/`. Shared files: `assets/` (CSS, the Public Sans font, data viewer scripts, DuckDB), `figures/` (chart tables, CC0), `sql/` (the SQL behind each chart), `R/` (build scripts and page parts, not published).

## Look at it

From the project root:

```bash
python3 -I -m http.server 8765 --bind 127.0.0.1
```

Then open http://localhost:8765/site/_site/overview/

## Build

```bash
Rscript site/R/figures.R   # from the project root, after a data release
Rscript site/R/charts.R
cd site && quarto render   # writes _site/, the folder to publish
```

The tables in `figures/` were copied from `draft-v2/figures/`, plus `publishers-left-out.csv`. `figures.R` and `charts.R` now write here but have not been run from this folder yet.

## What the overview takes from the style guide

- Plain titles: what is measured, split by what, for which years. No figures in titles.
- Line below the title: 63 publishers with a portfolio of hybrid journals. Who falls below 5% is named under "How it works".
- The third small chart is a world map with one pie per country (`R/map.R`), without national borders. Its names are placed by hand; look at them after a data update.
- Tables have pages of ten rows and do not scroll. `assets/tables.js` draws the mini columns and tooltips from plain numbers, which keeps the page small.
- One line says who made the page: an independent analysis of open data.
- Small charts: the suggested questions, and two figures with their years.
- Labels inside the first small chart instead of a colour key below the row.
- "Subscription" and "listed in an agreement" everywhere; both blues stand together in the bars.
- One colour rule: blue is hybrid, ochre is fully open access, grey is subscription, the darker shade is listed in an agreement. Licences are terracotta, metadata in Crossref is teal.
- Black lines are labelled: "median" for publishers and countries, "all articles" for metadata.
- One source line below each chart: source, release, first authors, then Data viewer, CSV, How it is counted.
- The limit at the chart: some agreements have no open record, so listed articles are a minimum.
- Small grey text in #6A6A6A.
- The same menu on every page.

## Open

- Name of the maker in the byline, if wanted (now: "Independent analysis of open data. Not prepared by publishers or consortia.").
- Move the country, agreement and journal pages into their folders.
- Publisher table with 2019 and 2025 (style guide p. 15), licence chart by publisher (p. 14).
- Column names in the data viewer in the words of the charts.
