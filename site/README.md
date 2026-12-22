# The dashboard as a site

Started 21 December 2026 from the drafts in `../draft-v2/` and the style guide in `../review/hoad-v1-v2-review.pdf` (pages 2 to 10). Nothing outside this folder was changed.

## One folder per page

| Address | Source | State |
|---|---|---|
| `overview/` | `overview/index.qmd` | reworked with the style guide |
| `data/` | `data/index.qmd` | moved from `draft-v2/data.qmd`, new paths and labels |
| `countries/` | `countries/index.qmd` | all countries: the map and the country table of the overview |
| `countries/DE/` | `countries/DE/index.qmd`, page in `countries/_country.qmd` | Germany, built like the overview |
| `publishers/` | `publishers/index.qmd` | all publishers: a chart and the publisher table |
| `publishers/elsevier/` and others | `publishers/<page>/index.qmd` and `publishers/_publisher.qmd` | one page per publisher, the mirror image of a country page |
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
- Open access is publisher-provided, eligible under an agreement (est.) or not. "Repository only" is a grey column of its own: subscription articles with the OpenAlex status green. It is never added to open access. Tables of institutions get the same column.
- With an agreement, the table shows the articles in this agreement instead of the share eligible under any agreement.
- A journal leads to its numbers in the data viewer, and from there to its articles.

## Country pages

- Same order and parts as the overview: four small charts, then publication model, licences, publishers, journals, institutions, agreements, open metadata, how it works.
- No chart sets the open access share of the country against that of other countries: the pages are not for benchmarking. The same holds for publisher pages.
- Change in articles by publisher: the block of the overview with the numbers of the country, in the same place (chapter Publication model). A publisher leads to its numbers for this country.
- Agreements are a table, one row per publisher and consortium, sorted by end date. It counts all eligible articles and shows their open access share, as on the publisher pages. Article caps can leave eligible articles subscription, so these are not left out. `R/registry-DE.csv` lists by hand the registry entries that the release lacks or has with inferred dates. "No later record": the latest agreement ends in the year of the release or before.
- Metadata cover CC-licensed articles, as on the overview. The country comes from `article_first_authors`; the totals match `licences-by-country` in every year.
- In the data viewer every number of a country leads to its articles. These lists load `articles` and `article_first_authors` for one year, 65 to 95 MB in total. A click starts them at once, and the result shows what is loading, how far it is and a Stop button. A reloaded or shared address waits for "Run query". Totals, licences and metadata match the number exactly. "No agreement found" can be slightly longer: agreement articles count for the country of the consortium, also if the first author is elsewhere.
- Journals and institutions: `assets/lists.js` draws both from `figures/<CC>/journals.json.gz` and `institutions.json.gz` when the reader comes near. Same columns as the Journals page. They are counted article by article, so the article lists in the data viewer match every number exactly.
- Institutions: one grey dot each from 50 articles, without names in the chart; the search marks dots and filters the table. Sorted by number of articles, no ranks. Articles without a record in Crossref are left out, because repository DOIs would lower the share of RWTH, Jülich or Bayreuth by up to 30 points. The totals of the page still include them.
- Institutions and sectors in Germany are coded as in the Kompetenznetzwerk Bibliometrie (KB), from `kb_institutions` of `jn_analytics`. A university counts with its hospital, Max Planck and Fraunhofer with their institutes; a click on a row shows these parts, pages of ten. An article with the hospital is not part of "Without university hospital". "NA" is an article of the society without an institute, or an institution the KB does not have. Helmholtz centres and Leibniz institutes are independent and keep their own rows; the search finds them by sector. The agreement pages count the same way, the publisher pages still by ROR ID.
- `figures.R` reads `my_data/kb_institutions.parquet`. Until the next release has this table, it is a copy from `jn_analytics` (`arrow::write_parquet(kb_institutions, ...)`), added by hand on 22 December 2026.
- The same goes for `my_data/openapc.parquet`, the table `openapc` of `jn_analytics` (`jn_read_openapc()`). It is under the Open Database License, so name OpenAPC as the source wherever its numbers are shown.
- "Our estimate and OpenAPC" is a part of Open metadata, laid out like "Licences in Crossref and OpenAlex" on the overview (`openapc_block()`). Below the line are articles reported to OpenAPC under an agreement that the estimate does not have. Articles reported with an article processing charge outside an agreement are not among them, because the estimate does not claim them. The table starts with the last year most institutions have reported.
- Names are those of the KB, in German. Institutions the KB does not have, and all institutions on the publisher pages, are named as in the agreement lists. Wrong or mixed names are corrected in `jn_analytics` (`data-raw/data_issues.md`), not here.
- Another country: copy `countries/DE/`, change the code and the title, add the code to `country_pages` in `R/components.R` and `R/figures.R` and the page to `_quarto.yml`, run `figures.R`. Check its agreements against the registry first and write a `registry-<CC>.csv`.

## Publisher pages

- The mirror image of a country page: same order and parts, one publisher worldwide, with countries in place of publishers. First pages: Elsevier, Springer Nature and Wiley. A publisher without a page leads to its numbers in the data viewer.
- Countries come with a second table by income group, as on the overview. Both use `by_income()` in `R/components.R` and count all countries, also those too small to be listed. Shares are shares of all articles of the publisher, so they add up to less than 100% where OpenAlex has no country for an article. Below 90%, a sentence under the table says so.
- Change in articles by country: the same block with countries, also in the chapter Publication model.
- "How do countries differ?" is the world map of the overview (`R/map.R`) with the articles of the publisher. Look at its names after a data update, and for each new publisher.
- Countries with 100 or more articles in the last year. They do not add up to the publisher: an article counts for each country of its first author, and 7 to 11% have no country in the release (2019 and 2025 together).
- Institutions: only those that take part in an agreement with the publisher, because the release has no names for the others. The country is the one OpenAlex gives most often. Dots from 200 articles.
- Agreements: one row per country and consortium. For Germany they come from `figures/DE/agreements.csv`, checked against the registry; the others are taken from the release as they are, so the table does not say "no later record". "Not known": the release has only the year from the agreement ID. For these the code at the end of the ID also gives the name and country of the consortium.
- Which publishers have a page: `R/publisher-pages.csv`. DEAL, the publish and read agreements for journals in the list of Forum 13+ (`R/forum13plus.csv`, 16 April 2026, copied by hand with the registry IDs; no framework agreements for fully open access journals, no subscribe to open, no crowdfunding, no books), and Oxford University Press. Brill counts with De Gruyter Brill. The Electrochemical Society is on the list, but falls below 5% hybrid, and SCOAP3 is not a publisher. The totals of the site cover all publishers with a hybrid portfolio, with or without a page.
- Small publishers have few articles per country and institution. The page then lists countries from 50, 20 or 10 articles instead of 100, and draws dots from fewer than 200; the text names the number. With fewer than 20 dots, the table stands alone.
- Another publisher: add a row to `R/publisher-pages.csv`, copy `publishers/wiley/`, change the page and the title, run `figures.R`.

"Eligible under an agreement (est.)" counts open access and subscription articles in every table. Until 22 December 2026 the tables by country and publisher left out the subscription articles.

## Agreement pages

- Same order and parts as the country pages: four small charts, then publication model, licences, journals, institutions, articles, agreements, open metadata, how it works. In place of "How do publishers differ?" stands "How do institutions differ?".
- Related agreements, three cases. Consecutive agreements of one consortium and publisher share a page (`wiley2019deal` and `wiley2024deal`); each year belongs to one of them, and `figures.R` stops if not. Agreements of the same consortium with other publishers stand side by side on `agreements/`, also per institution. Agreements for other journals or by single institutions (`sn2021gac`, `els2022btu`) are named in the table of the page, in grey, and never added.
- Publication model and licences show all articles from Germany with the publisher, with the numbers of the Germany page. Open metadata is the table by publisher of the Germany page. Journals, institutions and articles show the articles in the agreement.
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
- "Subscription" and "eligible under an agreement (est.)" everywhere; both blues stand together in the bars.
- One colour rule: blue is hybrid, ochre is fully open access, grey is subscription, the darker shade is eligible under an agreement (est.). Licences are terracotta, metadata in Crossref is teal.
- A name in bold: this country, publisher or agreement has a page of its own, and its name leads there from every table (in the tables of agreements only the consortium is a link). Other links lead to the data viewer; the tooltip says which. No symbol, and no colour, because colours stand for publication models, licences and metadata. It follows from `country_pages`, `publisher_pages` and `agreement_pages` in `R/components.R`; nothing else has to be set.
- Metadata in the chapters are always the table (`md_table()`). The dot chart is only for the small card at the top and its enlargement.
- Black lines are labelled: "median" for publishers and countries, "all articles" for metadata.
- One source line below each chart: source, release, first authors, then Data viewer, CSV, How it is counted.
- The limit at the chart: article caps can leave eligible articles subscription, and some agreements have no open record, so some eligible articles are missing.
- Small grey text in #6A6A6A.
- The same menu on every page.

## Open

- Name of the maker in the byline, if wanted (now: "Independent analysis of open data. Not prepared by publishers or consortia.").
- Agreement pages for other consortia. The first ones are DEAL.
- Articles page for all agreements. The agreement pages have a table of their articles.
- Institutions of a country: count all articles again once the repository DOIs are gone from the release, and check "Repository only" at Göttingen.
- Publisher table with 2019 and 2025 (style guide p. 15), licence chart by publisher (p. 14).
- Column names in the data viewer in the words of the charts.
