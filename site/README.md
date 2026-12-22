# Counting rules and design

How to build the site and add pages is in the [README](../README.md) of the repository. What the columns of the tables mean is in `figures/README.md`, written by `R/figures.R`.

## What counts

- Articles are research articles and reviews in journals of publishers whose articles are at least 5% hybrid (`hybrid_min` in `R/settings.R`). "How it works" on the overview names those left out.
- An article is open access if its journal is fully open access, or if it is in a hybrid journal and has a Creative Commons licence in Crossref. All other articles in hybrid journals are subscription.
- "Eligible (est.)": the first author's institution and the journal were listed in an agreement that year. This includes subscription articles, because article caps can leave eligible articles closed. Whether an agreement paid for an article is not known.
- "Repository only": subscription articles with the OpenAlex status green. They have a grey column of their own and are never added to open access.
- Countries come from the first author's institutions. An article counts once for each country, so countries do not add up. Agreements count for the country of their consortium.
- Tables by institution leave out articles without a record in Crossref. Most of these are repository copies counted as articles; they would lower the share of RWTH Aachen, Jülich or Bayreuth by up to 30 points. The totals of a country still include them.

## Institutions

In Germany, institutions and sectors follow the Kompetenznetzwerk Bibliometrie (KB): a university counts with its hospital, Max Planck and Fraunhofer with their institutes. A click on a row shows these parts. Helmholtz centres and Leibniz institutes have rows of their own.

In other countries and on the publisher pages, there is one row per ROR ID, named as in the agreement lists. Institutions on no list have no name in the data and share one row, "NA". The lists of ended agreements date from March 2024, those of current ones from November 2026, and they name institutes and hospitals differently. The number of listed institutions therefore says little about who takes part.

## Agreements

- Consecutive agreements of one consortium and publisher share a page. Each year belongs to one of them; if they change during a year, to the one with more days in it.
- Other agreements in the country with the same publisher are named on the page in grey, but not added.
- The Agreements page lists all agreements with a page and puts the publishers of DEAL side by side by institution.
- Where the release has only the year from the agreement ID, the tables say "not known" instead of an end date.

## OpenAPC

"Our estimate and OpenAPC" compares eligible open access articles with those reported to OpenAPC, by DOI. Below the line are articles reported there under an agreement that the estimate does not have. Articles with an article processing charge outside an agreement are not shown below the line. The table starts with the last year most institutions have reported.

## Pages

- Country, publisher and agreement pages have the same order: small charts, publication model, licences, countries or publishers, journals, institutions, agreements, open metadata, how it works. Change them together.
- No chart ranks a country or publisher against others. The pages are not for benchmarking.
- Titles say what is measured, by what and for which years. They contain no results.
- Blue is hybrid, ochre is fully open access, grey is subscription; the darker shade is eligible under an agreement (est.). Licences are terracotta, metadata in Crossref is teal.
- A name in bold has a page of its own. Every other link leads to the data viewer.
- Tables have pages of ten rows.
- Small publishers and countries have few articles per row. Their pages use lower limits for listed countries and for dots, and name the limit in the text. With fewer than 20 dots there is only the table.
- Names on the world map are placed by hand in `R/map.R`. Look at them after a data update and for each new publisher.

## Publisher pages

They cover the publishers of DEAL, those with a publish and read agreement in the [list of Forum 13+](https://forum13plus.de/articles/vertraege.html) (`R/forum13plus.csv`, copied on 16 April 2026 with registry IDs), and Oxford University Press. Framework agreements for fully open access journals, subscribe to open, crowdfunding and books do not count. Brill counts with De Gruyter Brill. The Electrochemical Society is on the list, but has less than 5% hybrid articles.

## Data viewer

DuckDB runs in the browser and shows the query behind each number; a number leads to its articles. Lists for a country load `articles` and `article_first_authors` for one year, 65 to 95 MB. A reloaded or shared address waits for "Run query".
