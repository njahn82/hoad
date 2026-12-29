# Counting rules and design

Every indicator is defined and calculated in one place, `R/indicators.R`: its name, what it counts and relative to what. The tables, the charts and the page Methods take it from there. `R/check-totals.R` compares the tables with each other and stops the build if the same number differs.

How to build the site and add pages is in the [README](../README.md) of the repository. What the columns of the tables mean is in `figures/README.md`, kept in `R/figures/columns.md`.

## What counts

- Articles are research articles and reviews in journals of publishers whose articles are at least 5% hybrid (`hybrid_min` in `R/settings.R`). The page Methods names those left out.
- An article is open access if its journal is fully open access, or if it is in a hybrid journal and has a Creative Commons licence in Crossref. All other articles in hybrid journals are subscription.
- "Eligible (est.)": published during the term of an agreement that lists the first author's institution and the journal. The rule is defined in jn_analytics (`agreement_articles`). The lists of an agreement have no dates of joining, so they count for its whole term. This includes subscription articles, because article caps can leave eligible articles closed. Whether an agreement paid for an article is not known.
- Licences are shares of all open access articles. Articles in fully open access journals without a Creative Commons licence in Crossref are open access, but have a part of their own in the chart: "No CC licence in Crossref". Hybrid journals cannot have this part, because there the licence makes the article open access. Open metadata refers to CC-licensed articles.
- "Licence metadata gaps" on the overview follows the table of the same name in [hoaddash](https://subugoe.github.io/hoaddash/#license-metadata-gaps) and its query in hoaddata (`inst/sql/cc_upw_cr.sql`): shares of all articles in hybrid journals, by a Creative Commons licence for the version of record in Crossref and by the status `hybrid` in OpenAlex. Differences: articles are research articles and reviews by the work type in OpenAlex, where hoaddata leaves out titles such as "Editorial Board" and supplements; the journals are those of the publishers on this site; and there is no choice between all countries and Germany. The status `hybrid` includes licences of the publisher's own; the release has no licence from OpenAlex.
- "Repository only": subscription articles with the OpenAlex status green. They have a grey column of their own and are never added to open access.
- Countries come from the first author's institutions. An article counts once for each country, so countries do not add up. An eligible article counts for the country of the participating institution, not of the consortium: Australia also negotiates for New Zealand.
- Crossref decides which articles count and in which year. Since the release of 2026-12-22 every article has a record in Crossref, so repository copies are no longer counted. For many Elsevier articles the year is that of the issue.

## Institutions

In Germany, institutions and sectors follow the Kompetenznetzwerk Bibliometrie (KB): a university counts with its hospital, Max Planck and Fraunhofer with their institutes. A click on a row shows these parts. Helmholtz centres and Leibniz institutes have rows of their own. This holds on all pages and in the data viewer. Only on agreement pages the number can differ, because there an article counts for the participating institution.

In other countries, there is one row per ROR ID, also for an institute abroad that belongs to a German organisation. Names come from OpenAlex (table `institutions` of jn_analytics). The tables list all institutions of first authors, also those without an agreement. Articles for which OpenAlex gives no institution share one row, "NA". The agreement lists of ended agreements date from March 2024, those of current ones from November 2026, and they name institutes and hospitals differently. The number of listed institutions therefore says little about who takes part.

## Journals that changed

A journal counts by its type in each year. If it changed from hybrid to fully open access, the tables say "since 2024" (`fully_open_since` in `open-access-by-journal.parquet`). The indicators do not change: before that year its articles count as in any hybrid journal.

## Agreements

- Consecutive agreements of one consortium and publisher share a page. Each year belongs to one of them; if they change during a year, to the one with more days in it.
- The first lines of the page give, in whole sentences (`agreement_intro()`), the key figures of the current agreement and the terms of those before and after. Other agreements in the country with the same publisher stand on the country page only.
- Some agreements have no country in the release. `R/registry-countries.csv` has it, with one country for each agreement, or it is missing on the pages of its country: agreements of the Australian consortium CAUL, which also covers New Zealand, are listed under Australia.
- The Agreements page is one table of all agreements since the first year, with or without a page of their own, with a search and fields for publisher and country that suggest names while typing (`all_agreements_table()`, `assets/agreements.js`, cells in `assets/tables.js`). They suggest only names with agreements. There is no overview by country and publisher in the form of a grid: its gaps would look as if there were no agreement, for example in Germany, where several smaller consortia have one.
- On an agreement page, the first chapter shows all articles with this publisher by first authors at participating institutions, and at other institutions in the country, side by side. Who takes part comes from jn_analytics alone: the articles matched to the agreement of that year, and all other articles by first authors at an institution on its list, also in another country, such as New Zealand in agreements of the Australian consortium. The dashboard adds no institution of its own, for example because an author has a second address. All eligible articles are therefore among those of the participating institutions; `R/check-totals.R` checks this. Hospitals and institutes that belong to a listed institution without being on the list count through their eligible articles, so only from the start of an agreement on. Before that they are among the other institutions. If the participating institutions have less than 25% of the articles from the country, as the University of California in the United States, they stand alone. The small charts at the top count the same participating institutions in all years, because there are no eligible articles before an agreement starts. The other chapters and tables count only the eligible articles, also licences and open metadata, so a consortium can follow them, and each number leads to its articles in the data viewer.
- Agreement pages exist for the publishers and countries with a page, if an agreement with lists runs in the last complete year. All of them from 100 eligible articles in that year on have a page (chosen on 29 December 2026 for 2025), and a few smaller ones chosen before. Each year of a page belongs to one agreement, so lists that run side by side have pages of their own, such as those of SHEDL beside Jisc (`region` is Scotland). `sage2026ukb` is left out until its overlap with `sage2025ukb` is clear. Of the two agreements of Jisc with AIP Publishing for 2026, the page has the larger one, `aip2026jisc2`. Pages can have the same title, because titles name only publisher and country; the first lines name the consortium.
- Where the release has only the year from the agreement ID, the tables say "not known" instead of an end date.
- Tables of agreements start with those that run at the time of the release, the next to end at the top. Then come those without dates, and those that have ended (`agreement_rows()`).

## OpenAPC

"Our estimate and OpenAPC" compares eligible open access articles with those reported to OpenAPC, by DOI. Below the line are articles reported there under an agreement that the estimate does not have. Articles with an article processing charge outside an agreement are not shown below the line. The table starts with the last year most institutions have reported (`apc_year`).

The overview and a country page list publishers, a publisher page countries, an agreement page institutions. It also stands on pages where hardly anyone reports, such as those of the United Kingdom or the Netherlands, because it shows there what the estimate adds. An article with authors in two countries or institutions counts in each row of the table and once in the chart (`openapc-by-year.csv`).

## Pages

- Country, publisher and agreement pages have the same order: small charts, publication model, licences, countries or publishers, journals, institutions, agreements, open metadata, note. Change them together. Tables of the same articles are tabs of one chapter (`tab_block()`): publishers, journals and institutions on a country page, countries, income groups, journals and institutions on a publisher page, journals, institutions and articles on an agreement page. Agreement pages have no table of agreements, and a name there opens its articles in the third tab.
- The tables of an agreement without articles in fully open journals leave out the split by journal type. The licence chart keeps both panels and says that there are none.
- The line below the small map names Germany only (`germany_line()`), no comparison of countries.
- The name of an agreement in a grey area is chosen when the chart is drawn: the longest form that fits (`geom_term()`).
- `R/version-styles.R` runs after each render and adds a version to the address of the stylesheets, so a browser does not show a new page with an old one.
- No chart compares the open access shares of countries, publishers or institutions; tables list them by number of articles. The exception is open metadata, because comparing publishers matters there: the small chart of the overview and the country pages has one dot per publisher, that of a publisher page a bar with a line for all publishers. The table lists publishers on the overview and the country pages, and journals on a publisher page, where a publisher can act on them. Agreement pages show their own articles by year instead.
- Titles say what is measured, by what and for which years. Agreement pages leave out the years, because the term of an agreement and the years of a chart can differ. They contain no results.
- The footer has the logo of the library, the DFG project in words, and links to `privacy/index.qmd` and to the imprint of the library. The privacy note says that a page loads nothing from other servers and sets no cookies: change it if this changes.
- `tutorial/index.qmd` teaches how to count and filter with DuckDB, with one question from start to finish. Its queries run at each build (`R/tutorial.R`), and the numbers in the text come from the results. The build stops if a result no longer fits the text. Step 10 shows the query for the full release on Hugging Face; the build checks its number with the files in `my_data/`, not over the network.
- `methods/index.qmd` is the only description of the methods, as running text: what we do, why, and an example. "We" is the Göttingen State and University Library, where HOAD is developed. The first lines of Methods say so. Not "provided by": that is too strong. Every other page ends with a short note, "About the figures" (`figures_note()`): the figures show trends, exact numbers need care, where the methods are, and the sources. Which articles a page covers stands in its first lines. The number of publishers is not given, because it changes with each release (`publishers_covered` in `R/components/common.R`). No notes on gaps under charts or tables.
- Sources stand once in that note, with acknowledgements and licences on Methods, and not below each chart, because the same line under every chart is tiring to read. Two exceptions follow from the licences: a chart with data from OpenAPC names it (Open Database License 1.0, notice where the data are used), and a downloaded picture names all sources, because it leaves the page (`data-source` in `use_data()`; the OA Forward Registry and the Journal Checker Tool are under CC BY 4.0). The Markdown versions name them, too.
- "Methods" below a chart leads to the section that explains it (`methods_at()`); `R/check.R` stops if there is no such section. The build of the data viewer stops if a field of `articles` is not explained there.
- Titles of agreement pages name publisher and country, not the consortium: these are not pages of a consortium. Its name stands in the text and the tables. An agreement ID links to its entry in the OA Forward Registry.
- Blue is hybrid, ochre is fully open access, grey is subscription; the darker shade is eligible under an agreement (est.). Licences are terracotta, metadata in Crossref is teal.
- Hints on how to use a chart or table ("Click a row …") go into `how_to()` (`R/components/links.R`), so they are left out in print and in downloaded pictures. Captions are full sentences.
- In a table, a name leads to a page and a number to the data. A name with a page of its own is in bold, any other name is plain text (`name_link()`). The page of an agreement opens from "Agreement page" beside the consortium (`agreement_link()`). The number of articles opens the data viewer (`number_link()`), on agreement pages the tab Articles. The sentence above the table says so (`click_note()`).
- All tables search in the same way (`words()` and `fits()` in `assets/tables.js`): a row is found if it has all words, in any column, also in those that are not shown, such as ISSNs and agreement IDs. Capitals and accents do not matter, "&" reads as "and", and "Dec 2026" finds agreements that start or end in this month.
- One form for each: "Fully open access", not "Fully open" (only the small charts leave out "access" if there is no room); 627k and 1.2M; shares in whole percent, also in the data viewer, where the exact value is in the tooltip and the CSV file.
- "Independent analysis of publisher-provided open access …" stands on the overview only, and Methods says it once more.
- Tables have pages of ten rows. Tables of publishers, countries, income groups, journals and institutions, and of open metadata by journal, are drawn by one script on all pages (`rows_data()`, `country_list()` and `assets/lists.js`).
- Text sizes and greys are set once, at the top of `assets/styles.css`; no other file has sizes of its own. Labels in charts come out at 12 px.
- A tooltip has the same parts as the chart: `type_tip()` for charts by journal type, `split_tip()` for those that also show agreements.
- The overview is the start page (`index.qmd`). `overview/` forwards there, so links to the former address still work.
- Small publishers and countries have few articles per row. Their pages use lower limits for listed countries and name the limit in the text.
- Names on the world map are placed by hand in `R/map.R`. Look at them after a data update and for each new publisher.

## Print and download

"Print or save as PDF" at the end of the chapter menu loads all tables and opens the print dialog (`assets/print.js`). What a printed page shows is set under `@media print` in `assets/components.css`: the charts and the first ten rows of each table, without the list of articles.

"Download" below a chart has the chart ("PNG", "SVG") and the data ("CSV"); below a table with one file it is a plain link. "PNG" and "SVG", also in the enlarged view, save the chart with its heading, key and source (`assets/download.js`). How charts and data can be reused stands only in the footer (`page_foot()`). The browser makes the picture from the page, so the build has no image files and the picture follows the year or publisher the reader has picked. A PNG is about 3,000 pixels wide. The SVG brings its font along for browsers; other programs need Public Sans installed.

## Publisher pages

The 25 publishers in `R/publisher-pages.csv` have a page: those of DEAL, most of those with a publish and read agreement in the [list of Forum 13+](https://forum13plus.de/articles/vertraege.html) (`R/forum13plus.csv`, copied on 16 April 2026 with registry IDs), and Oxford University Press. Chosen on 28 December 2026: publishers with a German agreement and at least 5,000 articles in 2025 at the publisher, or at least 50 articles under a German agreement (Hogrefe, The Company of Biologists, The Royal Society). Framework agreements for fully open access journals, subscribe to open, crowdfunding and books do not count. Brill counts with De Gruyter Brill. The Electrochemical Society is on the list, but has less than 5% hybrid articles.

The table of the page Publishers lists all publishers. The chart above it shows the 15 largest and adds up the others.

## Changes since the last release

`releases/` compares the two latest folders in `data/releases/`: sources, totals by year, publishers in the last complete year, and agreements that are new, no longer listed or have another term. `R/release.R` writes the folder of a release, `notes.md` in it is written by hand. "Methods" links to the page, the menu does not.

`404.html` is shown for addresses that do not exist. Its links start with `/hoad/`; change them if the site moves.

## Markdown for language models and search

Quarto writes [`llms.txt`](https://quarto.org/docs/websites/website-llms.html) with a list of all pages, and beside each `index.html` an `index.llms.md`. Two links in the head of each page, set in `_quarto.yml`, lead there. Charts and the tables drawn in the browser would be missing there. So the Markdown version has a block of its own at the end of each page (`llms_page()` in `R/llms.R`): key figures in sentences, and tables from the same data as the charts. `content-hidden` and `content-visible` keep the two versions apart. `title` at the top of a page is its name in `llms.txt`, `pagetitle` that in the browser tab. The list is complete only after `quarto render site`, not after rendering a single page. `R/check.R` stops the build if a page is missing.

## Data viewer

All numbers in the data viewer are counted from one table, `articles`, with one row per article (`R/viewer.R` with the queries in `R/sql/`, in `figures/viewer/`). Views of it give one row per country, institution or agreement of an article. The form writes the query (`assets/viewer-sql.js`), and the reader can change it. The list beside the query shows the fields of the table it reads, with a meaning and examples (`fields` in `data/index.qmd`); a click on a name or an example adds it to the query (`assets/fields.js`). The build stops if the list and the columns of the files differ. The list of articles behind a number is derived from the query on screen, so it also works for a changed query that counts with `count(*)` and `GROUP BY`.

The lists of the form depend on each other (`assets/choices.js`). They offer only what has articles together with the other choices, for example no agreement of another publisher. `R/viewer.R` writes the combinations to `figures/viewer/choices.json`. If a new choice does not fit the earlier ones, the latest choice counts, the other one is removed, and a line above the result says so. A publisher can have agreements of another publisher, because journals count under their current publisher. These come last in the list. For institutions, only country and agreement are compared, so a combination with a publisher or year can still be empty. An address with choices that do not fit is kept as it is and shows no articles.

`R/check-viewer.mjs` compares the queries with the tables behind the charts and stops the build if a number differs. It also checks that a list has as many articles as its number says, and that the form offers only choices with articles.

A list of up to 1 million articles is shown and downloaded in full. Of a longer one, the viewer counts all rows and keeps the first 10,000 in the chosen order, because sorting and storing all of them needs more memory than a browser tab has (`LONG_LIST` and `FIRST_ROWS` in `assets/viewer.js`).

DuckDB runs in the browser and loads only the years and columns a query needs: one year takes 2 MB for counts, 4 MB by institution and up to 16 MB for lists of articles, plus 7 MB for DuckDB. A link that needs more than 45 MB waits for "Run query".

Links come from `viewer()` in `R/components/links.R`, for example `data/#by=publisher&show=agreements&year=2025&country=DE`. `mark` and `row.…` point out one number, `list` and `row.…` list its articles. Charts with the parts of agreements open the view `agreements`, tables and charts by journal type the view `access`, because it has the same columns. Links also name the way back (`back`, `at`) with the search, order and page of a table or the filters of the page, so the reader finds it as it was. After arrival the way back is kept in the history of the browser, not in the address (`arrive()` in `assets/viewer.js`).

The heading of a result says in words what was counted or listed (`about()` and `aboutNumber()` in `assets/viewer-sql.js`). A query that the reader has changed is called "Your query", because its comment may no longer fit. Below the heading stand both ways back: to the numbers and to the page the reader came from.

"Data viewer" below the articles of an agreement follows the filters there. An institution is pointed out in the count by institution, because the page counts by participation and the institution field of the viewer by address: 579 and 542 articles for Max Planck and Wiley in 2025. The link is hidden if the text fits several names, or for a hospital or institute that counts with a larger institution.

Phones have no query form. Links to the data viewer are plain text there (`max-width: 640px` in `assets/components.css`), so a tap opens the row with every year, and the sentence above the table leaves them out (`.oa-to-viewer`). Who gets to the page nevertheless finds the way back.

`skills/hoad-open-access/` is an agent skill for Claude and other assistants that read the format. It explains the article table and the counting rules, has the queries of the data viewer, and runs new ones with DuckDB (`scripts/hoad.py`). `node site/R/skill.mjs` writes its views and queries from `assets/viewer-sql.js`; `check-viewer.mjs` stops the build if they are out of date. If the site moves, change `SITE` in `hoad.py`.
