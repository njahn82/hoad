# Counting rules and design

How to build the site and add pages is in the [README](../README.md) of the repository. What the columns of the tables mean is in `figures/README.md`, written by `R/figures.R`.

## What counts

- Articles are research articles and reviews in journals of publishers whose articles are at least 5% hybrid (`hybrid_min` in `R/settings.R`). "Methods" on the overview names those left out.
- An article is open access if its journal is fully open access, or if it is in a hybrid journal and has a Creative Commons licence in Crossref. All other articles in hybrid journals are subscription.
- "Eligible (est.)": the first author's institution and the journal were listed in an agreement that year. This includes subscription articles, because article caps can leave eligible articles closed. Whether an agreement paid for an article is not known.
- "Repository only": subscription articles with the OpenAlex status green. They have a grey column of their own and are never added to open access.
- Countries come from the first author's institutions. An article counts once for each country, so countries do not add up. An eligible article counts for the country of the participating institution, not of the consortium: Australia also negotiates for New Zealand.
- Crossref decides which articles count and in which year. Since the release of 2026-12-22 every article has a record in Crossref, so repository copies are no longer counted. For many Elsevier articles the year is that of the issue.

## Institutions

In Germany, institutions and sectors follow the Kompetenznetzwerk Bibliometrie (KB): a university counts with its hospital, Max Planck and Fraunhofer with their institutes. A click on a row shows these parts. Helmholtz centres and Leibniz institutes have rows of their own.

In other countries and on the publisher pages, there is one row per ROR ID. Names come from OpenAlex (table `institutions` of jn_analytics). The tables list all institutions of first authors, also those without an agreement. Articles for which OpenAlex gives no institution share one row, "NA". The agreement lists of ended agreements date from March 2024, those of current ones from November 2026, and they name institutes and hospitals differently. The number of listed institutions therefore says little about who takes part.

## Agreements

- Consecutive agreements of one consortium and publisher share a page. Each year belongs to one of them; if they change during a year, to the one with more days in it.
- The first lines of the page give, in whole sentences (`agreement_intro()`), the key figures of the current agreement and the terms of those before and after. Other agreements in the country with the same publisher stand on the country page only. What kind of source this is stands apart below, smaller and in grey (`.oa-lede-note`).
- The Agreements page lists all agreements with a page and puts the publishers of DEAL side by side by institution.
- On an agreement page, the first chapter shows the agreement within all articles from the country with this publisher. Everything else counts only the eligible articles, also licences and open metadata, so a consortium can follow them over the years.
- Agreement pages exist for the consortia chosen by hand, with Elsevier, Springer Nature and Wiley, if an agreement with lists runs in the last complete year. The page of the California Digital Library shows all articles from the United States in its first chapter; only the eligible ones are from the University of California.
- Where the release has only the year from the agreement ID, the tables say "not known" instead of an end date.

## OpenAPC

"Our estimate and OpenAPC" compares eligible open access articles with those reported to OpenAPC, by DOI. Below the line are articles reported there under an agreement that the estimate does not have. Articles with an article processing charge outside an agreement are not shown below the line. The table starts with the last year most institutions have reported (`apc_year`).

The overview and a country page list publishers, a publisher page countries, an agreement page institutions. It also stands on pages where hardly anyone reports, such as those of the United Kingdom or the Netherlands, because it shows there what the estimate adds. An article with authors in two countries or institutions counts in each row of the table and once in the chart (`openapc-by-year.csv`).

## Pages

- Country, publisher and agreement pages have the same order: small charts, publication model, licences, countries or publishers, journals, institutions, agreements, open metadata, methods. Change them together. Tables of the same articles are tabs of one chapter (`tab_block()`): publishers, journals and institutions on a country page, countries, income groups, journals and institutions on a publisher page, journals, institutions and articles on an agreement page. Agreement pages have no table of agreements, and a name there opens its articles in the third tab.
- The tables of an agreement without articles in fully open journals leave out the split by journal type. The licence chart keeps both panels and says that there are none.
- No chart compares the open access shares of countries, publishers or institutions; tables list them by number of articles. The exception is open metadata: the small chart at the top has one dot per publisher, because comparing publishers matters there. Agreement pages show their own articles by year instead.
- Titles say what is measured, by what and for which years. Agreement pages leave out the years, because the term of an agreement and the years of a chart can differ. They contain no results.
- Caveats stand once per page, in "Methods" at the end (`how_block()`). It says that the figures show trends and that exact numbers need care. No notes on gaps under charts or tables.
- Titles of agreement pages name publisher and country, not the consortium: these are not pages of a consortium. Its name stands in the text and the tables. An agreement ID links to its entry in the OA Forward Registry.
- Blue is hybrid, ochre is fully open access, grey is subscription; the darker shade is eligible under an agreement (est.). Licences are terracotta, metadata in Crossref is teal.
- A name in bold has a page of its own. Every other link leads to the data viewer.
- Tables have pages of ten rows.
- Small publishers and countries have few articles per row. Their pages use lower limits for listed countries and name the limit in the text.
- Names on the world map are placed by hand in `R/map.R`. Look at them after a data update and for each new publisher.

## Publisher pages

They cover the publishers of DEAL, those with a publish and read agreement in the [list of Forum 13+](https://forum13plus.de/articles/vertraege.html) (`R/forum13plus.csv`, copied on 16 April 2026 with registry IDs), and Oxford University Press. Framework agreements for fully open access journals, subscribe to open, crowdfunding and books do not count. Brill counts with De Gruyter Brill. The Electrochemical Society is on the list, but has less than 5% hybrid articles.

## Data viewer

All numbers in the data viewer are counted from one table, `articles`, with one row per article (`R/viewer.R`, in `figures/viewer/`). Views of it give one row per country, institution or agreement of an article. The form writes the query (`assets/viewer-sql.js`), and the reader can change it. The list of articles behind a number is derived from the query on screen, so it also works for a changed query that counts with `count(*)` and `GROUP BY`.

`R/check-viewer.mjs` compares the queries with the tables behind the charts and stops the build if a number differs. It also checks that a list has as many articles as its number says.

A list of up to 1 million articles is shown and downloaded in full. Of a longer one, the viewer counts all rows and keeps the first 10,000 in the chosen order, because sorting and storing all of them needs more memory than a browser tab has (`LONG_LIST` and `FIRST_ROWS` in `assets/viewer.js`).

DuckDB runs in the browser and loads only the years and columns a query needs: one year takes 2 MB for counts, 4 MB by institution and up to 16 MB for lists of articles, plus 7 MB for DuckDB. A link that needs more than 45 MB waits for "Run query".

Links come from `viewer()` in `R/components.R`, for example `data/#by=publisher&show=agreements&year=2025&country=DE`.

`skills/hoad-open-access/` is an agent skill for Claude and other assistants that read the format. It explains the article table and the counting rules, has the queries of the data viewer, and runs new ones with DuckDB (`scripts/hoad.py`). `node site/R/skill.mjs` writes its views and queries from `assets/viewer-sql.js`; `check-viewer.mjs` stops the build if they are out of date. If the site moves, change `SITE` in `hoad.py`.
