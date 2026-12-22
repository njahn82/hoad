# The dashboard as a site

Started 21 December 2026 from the drafts in `../draft-v2/` and the style guide in `../review/hoad-v1-v2-review.pdf` (pages 2 to 10). Nothing outside this folder was changed.

## One folder per page

| Address | Source | State |
|---|---|---|
| `overview/` | `overview/index.qmd` | reworked with the style guide |
| `data/` | `data/index.qmd` | moved from `draft-v2/data.qmd`, new paths and labels |
| `countries/` | `countries/index.qmd` | all countries: the map and the country table of the overview |
| `countries/DE/` | `countries/DE/index.qmd`, page in `countries/_country.qmd` | Germany, built like the overview |
| `agreements/` | `agreements/index.qmd` | publishers and institutions side by side, DEAL first |
| `agreements/deal-elsevier/` and others | `agreements/<page>/index.qmd` and `agreements/_agreement.qmd` | one page per consortium and publisher |
| `journals/` | `journals/index.qmd` | all journals, with filters |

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

`figures.R` was run from this folder on 22 December 2026: the existing tables came out unchanged, except `metadata-by-country`, which now covers CC-licensed articles like `metadata-by-publisher`. It needs `article_first_authors` for the years shown. `jn_download()` leaves this table out by default: `jnanalytics::jn_download("my_data", release = "2026-11-18", tables = "article_first_authors")`. `my_data/` has only 2019 to 2025. `charts.R` has not been run from here yet.

## Journals page

- One table with filters for year, publisher, agreement, journal type and title or ISSN. The choices stand in the address. `assets/journals.js` draws it from `figures/journals.json.gz`.
- Open access is publisher-provided, listed in an agreement or not. "Repository only" is a grey column of its own: subscription articles with the OpenAlex status green. It is never added to open access. Tables of institutions get the same column.
- With an agreement, the table shows the articles in this agreement instead of the share listed in any agreement.
- A journal leads to its numbers in the data viewer, and from there to its articles.

## Country pages

- Same order and parts as the overview: four small charts, then publication model, licences, publishers, journals, institutions, agreements, open metadata, how it works.
- Readers choose the countries to compare. Black is the country of the page; there are no ranks.
- Change in articles by publisher: the block of the overview with the numbers of the country, in the chapter Publishers. A publisher leads to its numbers for this country.
- Agreements are a table, one row per publisher and consortium, sorted by end date. `R/registry-DE.csv` lists by hand the registry entries that the release lacks or has with inferred dates. "No later record": the latest agreement ends in the year of the release or before.
- Metadata cover CC-licensed articles, as on the overview. The country comes from `article_first_authors`; the totals match `licences-by-country` in every year.
- In the data viewer every number of a country leads to its articles. These lists load `articles` and `article_first_authors` for one year, 65 to 95 MB in total. A click starts them at once, and the result shows what is loading, how far it is and a Stop button. A reloaded or shared address waits for "Run query". Totals, licences and metadata match the number exactly. "Not listed" can be slightly longer: agreement articles count for the country of the consortium, also if the first author is elsewhere.
- Journals and institutions: `assets/lists.js` draws both from `figures/<CC>/journals.json.gz` and `institutions.json.gz` when the reader comes near. Same columns as the Journals page. They are counted article by article, so the article lists in the data viewer match every number exactly.
- Institutions: one grey dot each from 50 articles, without names in the chart; the search marks dots and filters the table. Sorted by number of articles, no ranks. Articles without a record in Crossref are left out, because repository DOIs would lower the share of RWTH, Jülich or Bayreuth by up to 30 points. The totals of the page still include them.
- Institutions follow the ROR IDs in OpenAlex for now. The coding should come close to that of the Kompetenznetzwerk Bibliometrie (KB); this is issue 9 in `jn_analytics` (`data-raw/data_issues.md`).
- Institution names come from the agreement lists of the release. Wrong or mixed names are corrected in `jn_analytics` (`data-raw/data_issues.md`), not here.
- Another country: copy `countries/DE/`, change the code and the title, add the code to `country_pages` in `R/components.R` and `R/figures.R` and the page to `_quarto.yml`, run `figures.R`. Check its agreements against the registry first and write a `registry-<CC>.csv`.

## Agreement pages

- Same order and parts as the country pages: four small charts, then publication model, licences, journals, institutions, articles, agreements, open metadata, how it works. In place of "How do publishers differ?" stands "How do institutions differ?".
- Related agreements, three cases. Consecutive agreements of one consortium and publisher share a page (`wiley2019deal` and `wiley2024deal`); each year belongs to one of them, and `figures.R` stops if not. Agreements of the same consortium with other publishers stand side by side on `agreements/`, also per institution. Agreements for other journals or by single institutions (`sn2021gac`, `els2022btu`) are named in the table of the page, in grey, and never added.
- Publication model, licences and metadata show all articles from Germany with the publisher, with the numbers of the Germany page. Journals, institutions and articles show the articles in the agreement.
- Articles: one table with filters for year, access type, institution and journal. `assets/articles.js` reads one packed file per year (0.1 to 0.2 MB). The choices stand in the address. A name in the tables by journal and institution leads there. There is no analysis of why articles are subscription articles.
- Only articles with a record in Crossref. The release should not have the others (issue 1 in `jn_analytics`, `data-raw/data_issues.md`). Until it is fixed there, the agreement table on the Germany page shows slightly more articles.
- Institution and journal lists have two dates: March 2024 for ended agreements, November 2026 for current ones. They name institutes and hospitals differently, so the number of listed institutions says little about who takes part.
- Another agreement: copy `agreements/deal-wiley/`, change the code and the title, add a row to `agreement_pages` in `R/components.R` and `R/figures.R` and the page to `_quarto.yml`, run `figures.R`. The country is Germany (`home` in `_agreement.qmd`).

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
- Agreement pages for other consortia. The first ones are DEAL.
- Articles page for all agreements. The agreement pages have a table of their articles.
- Institutions of a country: count all articles again once the repository DOIs are gone from the release, and check "Repository only" at Göttingen.
- Publisher table with 2019 and 2025 (style guide p. 15), licence chart by publisher (p. 14).
- Column names in the data viewer in the words of the charts.
