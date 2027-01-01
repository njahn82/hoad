---
name: hoad-open-access
description: Answer questions about open access in hybrid and fully open access journals and about transformative (read and publish) agreements with the data of the Hybrid Open Access Dashboard (HOAD), by writing SQL that every figure can be checked with. Use this skill whenever someone asks how many articles or what share are open access for a publisher, journal, country, university or consortium, how an agreement such as DEAL, Jisc or Bibsam is doing, which articles stay behind the paywall, which Creative Commons licences are used, what publishers deposit in Crossref, or how eligible articles compare with OpenAPC, also if they do not name HOAD, and whenever they want a HOAD or Data viewer query written, explained or corrected.
---

# HOAD: open access and agreements

HOAD counts research articles and reviews of publishers with a portfolio of hybrid journals, from 2019 on. All figures come from one table, `articles`, with one row per article. So any figure is a count over this table, and its articles can be listed. Give people both: they negotiate with these numbers and have to be able to check them.

## How to work

1. **Settle what is counted.** Publisher, country, institution or agreement, and the year. If the question leaves the year open, take the last complete one and say so. Ask back only if two readings lead to different answers.
2. **Look up names, do not guess them.** Publisher and country names must match exactly, institutions have ROR IDs, agreements have IDs. See "Find names" below. A wrong name gives an empty result or, worse, a wrong one.
3. **Write the query.** Start from the closest one in [references/queries.md](references/queries.md). These are the queries of the dashboard itself, so the result agrees with its pages.
4. **Run it** with `scripts/hoad.py`. It prints the result, the data release and a link that opens the query in the Data viewer.
5. **Answer** with the figure first, then what it counts, then the query and the link.

```bash
python3 scripts/hoad.py "SELECT publisher, count(*) AS articles FROM articles WHERE year = 2025 GROUP BY publisher ORDER BY articles DESC"
python3 scripts/hoad.py --csv articles.csv "SELECT doi, journal FROM articles WHERE ..."
python3 scripts/hoad.py --link "SELECT ..."     # only the link
```

The script needs DuckDB, as a Python package or a command line tool, and the data: a folder or web address with the Parquet files, given with `--data` or in the variable `HOAD_DATA`. Inside a checkout of the dashboard it finds them by itself. A result over 50 rows is cut; raise `--rows` or write a file.

If you cannot run the script, or it does not find the data, do not make up figures and do not estimate them from memory. Give the query, and say where to run it: the page "Data viewer" of the dashboard, pasted into the field "Query". Offer to interpret the result.

## The table `articles`

| Column | Contents |
|---|---|
| `year`, `doi` | Publication year and DOI |
| `journal`, `issn_l`, `publisher` | Journal, its linking ISSN, its publisher |
| `access` | `'hybrid open access'`: in a hybrid journal, with a Creative Commons licence in Crossref. `'fully open access'`: in a fully open access journal. `'subscription'`: all others |
| `licence` | `'CC BY'`, `'CC BY-NC-ND'` and so on, from Crossref. NULL: none |
| `in_repository` | The only free copy is in a repository, according to OpenAlex |
| `eligible` | Estimate: published during the term of an agreement that lists an institution of the first author and the journal |
| `agreements` | List of the IDs of these agreements |
| `eligible_countries` | List of the countries of these institutions |
| `eligible_through` | List of `'agreement ID:ROR ID'`, the participating institution for each agreement |
| `countries`, `institution_ids` | Of the first author, as lists. ROR IDs without `https://ror.org/`. In Germany a university counts with its hospital, Max Planck and Fraunhofer with their institutes |
| `unit_ids` | In Germany, the ROR IDs of institutions that count with a larger one, e.g. of a university hospital or a Max Planck institute. Empty for all others |
| `has_affiliation`, `has_orcid`, `has_funder`, `has_abstract` | Whether Crossref has this information |
| `in_crossref` | Whether the DOI has a record in Crossref |

To count by a column that holds a list, use a view with one row per entry. All have the columns of `articles` too.

| View | Adds |
|---|---|
| `article_countries` | `country` of the first author |
| `article_institutions` | `institution`, `institution_id`, and `country` of the institution |
| `article_agreements` | `agreement`, `agreement_id`, `period` |
| `article_participants` | One row per agreement and participating institution: `agreement_id`, `institution`, `institution_id`, `country` |

Small tables: `institutions` (`institution_id`, `institution`, `country`, `part_of`), `agreement_names` (`agreement_id`, `agreement`, `period`) and `openapc` (a row per article and country: eligible open access articles and those reported to OpenAPC, with `eligible_open` and `reported`; for all countries together add `one_per_article` as a condition). `openapc_agreements` has the same for the agreements with a page on the dashboard: a row per article, `agreement_id` and `institution_id`; to count an article once, add `one_per_article`.

## Find names

```sql
SELECT DISTINCT publisher FROM articles WHERE publisher ILIKE '%francis%';
SELECT * FROM institutions WHERE institution ILIKE '%göttingen%';
SELECT * FROM agreement_names WHERE agreement ILIKE '%jisc%' OR agreement_id ILIKE '%jisc%' ORDER BY agreement_id;
```

- Countries have English names: `'Germany'`, `'United Kingdom'`, `'United States'`.
- German universities have German names, most others English ones. Search for the city if a name is not found.
- If `part_of` is filled, the institution counts with the larger one named there: a university hospital with its university, a Max Planck institute with the Max Planck Society. Its own articles are found with `list_contains(unit_ids, '...')`; with `institution_ids` the result is empty. For its articles in an agreement add `list_contains(agreements, '...')`, as `article_participants` only has the larger institution.
- An agreement ID is made of publisher, first year and consortium: `wiley2024deal`. Consecutive agreements have an ID each, so a time series over a renewal needs all of them.
- `period` is empty where the dates are not known. Do not read them from the ID.

## Counting rules

These explain most wrong figures.

- **Add up counts, then divide.** The mean of the shares of ten journals is not the share of the ten journals.
- **Do not add up countries, institutions or agreements.** An article counts once for each of them. For a total, count in `articles`, e.g. `list_has_any(countries, ['Austria', 'Switzerland'])` for two countries together.
- **`year` is the publication date in Crossref.** For many Elsevier articles this is the date of the issue, so an article that was online earlier can count one year later. Mention it when a year-on-year change at Elsevier matters for the answer.
- **`in_crossref` is true for every article** since the release of 2026-12-22. The example queries still have the condition; it changes nothing.
- **An article is eligible in the country of the participating institution.** For one country use `list_contains(eligible_countries, 'Germany')`, not `eligible`: a German article can be eligible through a co-affiliation in Austria.
- **An institution in an agreement: use `article_participants`.** "Göttingen at Elsevier" counts first authors at Göttingen. "Göttingen in the DEAL agreement with Elsevier" counts the articles eligible through Göttingen, which include authors at institutes that belong to it. The two differ by a few articles; say which one it is.
- **An agreement counts from its first to its last day.** DEAL with Elsevier began in September 2023, so its figure for 2023 covers four months. Look at `period` and compare full years only.
- **Eligible does not mean paid.** Nobody publishes which article an agreement paid for. Write "eligible (est.)". Subscription articles can be eligible too, for example because of article caps.
- **The year in progress is incomplete.** Its counts say nothing about a decline, and its shares can still move, because licences and affiliations arrive late. The script names the last complete year.
- **Hybrid open access needs a licence.** An article that is free to read without a Creative Commons licence counts as subscription here. Figures from OpenAlex or Unpaywall can therefore be higher.

## Queries that open in the Data viewer

There every number is a link to its articles, if the query is a plain count. Keep to this form where you can:

- one `SELECT` from `articles`, a view, `openapc` or `openapc_agreements`, with `WHERE` and `GROUP BY`, without `WITH`, subqueries, `DISTINCT`, `HAVING` or `LIMIT`
- numbers as `count(*) FILTER (condition) AS name`, shares as `round(avg((condition)::INT), 4) AS name`
- `year = 2025` or `year BETWEEN 2021 AND 2025` as a condition of its own, since only these years are then loaded. All years of a query with DOIs or institutions take a while in a browser

Other queries run there too, but their numbers are not links. The browser has DuckDB 1.1, so avoid newer syntax.

## The answer

- Lead with the figure and its base: "61.7% (1,234 of 2,000 articles)". A share without its count hides small numbers; below about 50 articles say that it is a small number.
- Say what was counted in a few words: years, first author, publisher or agreement.
- Name the data release. Later releases can change earlier years.
- Describe, do not judge. No rankings of countries or publishers unless asked, and no guesses why a share is high or low. The people who negotiate know the reasons and draw the conclusions.
- For `openapc` and `openapc_agreements`, name OpenAPC as the source (Open Database License). Reporting there is voluntary and late, so an article missing in it is no proof of anything.
- If the data cannot answer it, say so: prices, article caps, corresponding authors, co-authors, publishers without a hybrid portfolio and years before 2019 are not in this table. For work types, earlier years and more tables there is the full release, see [its data model](https://njahn82.github.io/jn_analytics/articles/data-model.html).
