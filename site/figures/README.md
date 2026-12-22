# Tables behind the charts 

Data release 2026-11-18, CC0. Research articles and reviews, 2019 to 2025, at the 63 publishers whose hybrid journals account for at least 5% of their articles.

| Column | Meaning |
|---|---|
| `hybrid_open_agreement`, `hybrid_open_other` | Articles in hybrid journals with a CC licence in Crossref, with and without a matching agreement |
| `fully_open_agreement`, `fully_open_other` | Articles in fully open journals, with and without a matching agreement |
| `hybrid_closed_agreement`, `hybrid_closed_other` | Other articles in hybrid journals, with and without a matching agreement |
| `share_open` | Open articles divided by all articles |
| `cc_by` to `cc_by_nc_nd`, `cc_licensed` | Articles by CC licence in Crossref. Fully open articles without one are not included |
| `with_affiliation`, `with_orcid`, `with_funder`, `with_abstract` | Articles with this information in Crossref, for at least one author or funder. By publisher and by country: of the articles in `cc_licensed`. By year: of `articles_in_crossref`, open and closed |
| `hybrid_share` | In `publishers-left-out.csv`: share of the publisher's articles in hybrid journals, 2019 to 2025 |
| `hybrid_open_crossref`, `hybrid_open_openalex` | Open articles in hybrid journals by CC licence in Crossref, and according to OpenAlex |
| `repository_only`, `journal_type` | In `open-access-by-journal.parquet`: subscription articles whose only free copy is in a repository according to OpenAlex, also counted in `hybrid_closed_*` and not in `share_open`; type of the journal in that year |
| `repository_only`, `institution`, `ror`, `kb_id`, `sector`, `part` | In the tables by journal and by institution of a country: as above; institution of the first author with its ROR ID, KB ID and sector as coded by the Kompetenznetzwerk Bibliometrie (KB). A university counts with its hospital, Max Planck and Fraunhofer with their institutes; `open-access-by-institution-part.csv` has these parts, `kb-institutions.csv` the ROR IDs behind them. An article with first-author affiliations at several institutions counts once for each. Institutions without a KB code have the sector NA. Articles without a record in Crossref are left out by institution |
| `institutions`, `articles`, `open_access`, `lists` | In `agreements.csv` of a country: participating institutions with first-author articles, these articles in the years above, those of them that are open access, and whether the release has the agreement's journal and institution lists |
| `eligible_open`, `in_openapc_agreement`, `in_openapc_apc`, `not_in_openapc` | In `openapc-by-year.csv` of a country: open access articles eligible under an agreement, those that an institution in the country has reported to OpenAPC under an agreement or with an article processing charge, and the others |
| `openapc_agreement` | In the same table: all articles reported to OpenAPC under an agreement, in the journals and years of this page; `in_openapc_agreement` are those of them in `eligible_open` |
| `cc_crossref`, `open_openalex` | In `licences-crossref-openalex.csv`: articles in all journals of the publisher with a CC licence in Crossref, and open access at the publisher according to OpenAlex |
| `relation` | In `agreements/*/agreements.csv`: earlier or current agreement of the page, or another one in the country with the same publisher |
| `access`, `institutions` | In `agreements/*/articles.parquet`: open access in a hybrid or a fully open access journal, or subscription; institutions of the first author that take part in the agreement |
| `dates` | In `publishers/*/agreements.csv`: FALSE if the release has only the year from the agreement ID, so start and end date are not known |

Folders such as `agreements/deal-elsevier/` have the tables of an agreement page: articles with a first author at a participating institution, in journals listed in the agreement. Consecutive agreements of one consortium and publisher share a folder. Only articles with a record in Crossref.

Folders such as `publishers/elsevier/` have the tables of a publisher page: articles in the journals of that publisher, by country and institution of the first author, and its agreements. By institution, an article counts as eligible if it is matched to any agreement with the publisher.

Folders such as `DE/` have the tables of a country page: articles with a first author in that country, by publisher, journal and institution. By journal and institution, an article counts as eligible if the article itself is matched to an agreement of the country. By publisher, matched articles with a first author elsewhere count too, so these articles are slightly more.

`journals.json.gz`, `journals-agreements.json.gz`, `institutions.json.gz` and `articles-<year>.json.gz` hold the numbers of the pages in a packed form. Use `open-access-by-journal.parquet` and `open-access-by-institution.csv` and `articles.parquet` instead.

`chart-*.csv` are the numbers behind the charts of the overview. The SQL that produces them is in `sql/`, see `R/charts.R`. `agreement-countries.csv` has the country of each consortium, from the release or the OA Forward Registry.

Matching agreement: the first author's institution and the journal were listed in an agreement that year.

Add up counts first, then compute shares. `openapc-by-year.csv` is made with data from [OpenAPC](https://github.com/OpenAPC/openapc-de), Open Database License 1.0. Do not add up countries: an article counts once for each country of its first author. In the country table, agreements count for the country of their consortium.
