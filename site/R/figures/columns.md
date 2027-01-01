# Tables behind the charts

Data release {data_release}, CC0. Research articles and reviews, {y0} to {y2}, at the {length(in_scope)} publishers whose hybrid journals account for at least {round(hybrid_min * 100)}% of their articles.

| Column | Meaning |
|---|---|
| `hybrid_open_eligible`, `hybrid_open_not_eligible` | Articles in hybrid journals with a CC licence in Crossref, eligible under an agreement (est.) or not |
| `fully_open_eligible`, `fully_open_not_eligible` | Articles in fully open journals, eligible under an agreement (est.) or not |
| `hybrid_closed_eligible`, `hybrid_closed_not_eligible` | Other articles in hybrid journals, eligible under an agreement (est.) or not |
| `share_open` | Open articles divided by all articles |
| `cc_by` to `cc_by_nc_nd`, `cc_licensed`, `no_licence`, `open_access` | Open access articles by CC licence in Crossref, all with one, those in fully open access journals without one there, and all together. `share_cc_by` is the share of `open_access` |
| `with_affiliation`, `with_orcid`, `with_funder`, `with_abstract` | Articles with this information in Crossref, for at least one author or funder. By publisher, country and journal: of the articles in `cc_licensed`. By year: of `articles_in_crossref`, open and closed; in the folder of an agreement, of `cc_licensed` |
| `participation-*.csv` | In the folder of an agreement: all articles by participating institutions with the publisher, also those that are not eligible. The other tables there have only the eligible articles |
| `hybrid_share` | In `publishers-left-out.csv`: share of the publisher's articles in hybrid journals, {y0} to {y1} |
| `repository_only`, `journal_type`, `fully_open_since` | In `open-access-by-journal.parquet`: subscription articles whose only free copy is in a repository according to OpenAlex, also counted in `hybrid_closed_*` and not in `share_open`; type of the journal in that year; first year as a fully open access journal, if it was hybrid before |
| `repository_only`, `institution`, `ror`, `kb_id`, `sector`, `part` | In the tables by journal and by institution of a country: as above; institution of the first author with its ROR ID, KB ID and sector as coded by the Kompetenznetzwerk Bibliometrie (KB). A university counts with its hospital, Max Planck and Fraunhofer with their institutes; `open-access-by-institution-part.csv` has these parts, `kb-institutions.csv` the ROR IDs behind them. An article with first-author affiliations at several institutions counts once for each. Institutions without a KB code have the sector NA. The names of institutions are those of the KB in Germany and of OpenAlex elsewhere; articles without an institution in OpenAlex share one row without ROR ID. Articles without a record in Crossref are left out by institution |
| `institutions`, `articles`, `open_access`, `lists` | In `agreements.csv` of a country: institutions listed in the agreement, eligible articles by their first authors in the years above, those of them that are open access, and whether the release has the agreement's journal and institution lists |
| `row` | In `agreements.csv` and `agreements-by-year.csv`, the table of the Agreements page: agreements of one consortium and publisher in a country, with the name of their page if they have one |
| `eligible_open`, `in_openapc_agreement`, `in_openapc_apc`, `not_in_openapc` | In `openapc-by-*.csv`, for all articles and for a country, publisher or agreement: open access articles eligible under an agreement, those that an institution in the same country has reported to OpenAPC under an agreement or with an article processing charge, and the others |
| `only_in_openapc` | In the same tables: articles reported to OpenAPC under an agreement, on an agreement page under one of its agreements, in the journals and years of the page, that are not in `eligible_open` |
| `open_crossref`, `open_openalex` | In `licences-crossref-openalex.csv`, of the `articles` in hybrid journals of the publisher: those with a CC licence in Crossref, and those with the status `hybrid` in OpenAlex |
| `relation` | In `agreements/*/agreements.csv`: the current agreement of the page, i.e. in the last year, an earlier or a later one, or another one in the country with the same publisher |
| `institutions` | In `agreements/*/participation-by-year.csv`: `participating` has the eligible articles and all others in the publisher's journals by first authors at institutions on the list of that year's agreement, also in other countries, split by eligible under that agreement (est.) or not; `other` has the remaining articles from the country. Years before the first agreement use its list |
| `access`, `institutions` | In `agreements/*/articles.parquet`: open access in a hybrid or a fully open access journal, or subscription; institutions of the first author that take part in the agreement |
| `dates` | In `publishers/*/agreements.csv`: FALSE if the release has only the year from the agreement ID, so start and end date are not known |

Folders such as `agreements/deal-elsevier/` have the tables of an agreement page: articles with a first author at a participating institution, in journals listed in the agreement. Consecutive agreements of one consortium and publisher share a folder. Only articles with a record in Crossref.

Folders such as `publishers/elsevier/` have the tables of a publisher page: articles in the journals of that publisher, by country and institution of the first author, and its agreements. By institution, an article counts as eligible if it is matched to any agreement. Institutions in Germany are coded as in `DE/`, all others by their ROR ID.

Folders such as `DE/` have the tables of a country page: articles with a first author in that country, by publisher, journal and institution. An article counts as eligible if a first-author institution in the country takes part in an agreement with the journal.

`journals.json.gz`, `journals-agreements.json.gz`, `institutions.json.gz` and `articles-<year>.json.gz` hold the numbers of the pages in a packed form. Use `open-access-by-journal`, `open-access-by-institution` and `articles` instead, as CSV or Parquet.

The files in `viewer/` have one row per article, see `R/viewer.R`. `agreement-countries.csv` has the country of each consortium, from the release or the OA Forward Registry.

Sources: [OA Forward Registry](https://oaforward.org/community-resources/agreement-registry/) (CC BY 4.0), [Journal Checker Tool](https://journalcheckertool.org/) (CC BY 4.0), [Crossref](https://www.crossref.org/) and [OpenAlex](https://openalex.org/) (CC0), combined and counted for this dashboard.

Matching agreement: published during the term of an agreement that lists the first author's institution and the journal.

Add up counts first, then compute shares. `openapc-by-*.csv` is made with data from [OpenAPC](https://github.com/OpenAPC/openapc-de), Open Database License 1.0. Do not add up countries: an article counts once for each country of its first author. In the country tables, an article counts as eligible in the country of the participating institution, not of the consortium.
