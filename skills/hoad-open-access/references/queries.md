# Queries of the dashboard

Written by `site/R/skill.mjs` from the code of the Data viewer. Change the names, years and columns.

- Publishers in one year
- One publisher over the years
- A country: with and without an agreement
- Countries at one publisher
- One institution
- Institutions in a country
- An agreement over the years
- Institutions in an agreement
- One institution in an agreement
- Journals with eligible articles that are not open access
- Licences
- Metadata in Crossref
- Eligible articles and OpenAPC
- Institutions in an agreement and OpenAPC
- The articles behind a number

## Publishers in one year

```sql
-- Open access by publisher, 2025
SELECT
  publisher,
  count(*) AS articles,
  count(*) FILTER (access = 'hybrid open access') AS hybrid_open,
  count(*) FILTER (access = 'fully open access') AS fully_open,
  count(*) FILTER (access = 'subscription') AS subscription,
  round(avg((access <> 'subscription')::INT), 4) AS share_open,
  count(*) FILTER (eligible) AS eligible_est,
  count(*) FILTER (access = 'subscription' AND in_repository) AS repository_only
FROM articles
WHERE year = 2025
GROUP BY publisher
ORDER BY articles DESC, publisher;
```

## One publisher over the years

```sql
-- Open access by year, Wiley, all years
SELECT
  year,
  count(*) AS articles,
  count(*) FILTER (access = 'hybrid open access') AS hybrid_open,
  count(*) FILTER (access = 'fully open access') AS fully_open,
  count(*) FILTER (access = 'subscription') AS subscription,
  round(avg((access <> 'subscription')::INT), 4) AS share_open,
  count(*) FILTER (eligible) AS eligible_est,
  count(*) FILTER (access = 'subscription' AND in_repository) AS repository_only
FROM articles
WHERE publisher = 'Wiley'
GROUP BY year
ORDER BY year;
```

## A country: with and without an agreement

For the country, an article is eligible if the participating institution is there.

```sql
-- Open access and agreements by publisher, Germany, 2025
SELECT
  publisher,
  count(*) AS articles,
  count(*) FILTER (access = 'hybrid open access' AND list_contains(eligible_countries, 'Germany')) AS hybrid_open_eligible,
  count(*) FILTER (access = 'hybrid open access' AND NOT list_contains(eligible_countries, 'Germany')) AS hybrid_open_not_eligible,
  count(*) FILTER (access = 'fully open access' AND list_contains(eligible_countries, 'Germany')) AS fully_open_eligible,
  count(*) FILTER (access = 'fully open access' AND NOT list_contains(eligible_countries, 'Germany')) AS fully_open_not_eligible,
  count(*) FILTER (access = 'subscription' AND list_contains(eligible_countries, 'Germany')) AS hybrid_closed_eligible,
  count(*) FILTER (access = 'subscription' AND NOT list_contains(eligible_countries, 'Germany')) AS hybrid_closed_not_eligible,
  round(avg((access <> 'subscription')::INT), 4) AS share_open
FROM articles
WHERE year = 2025
  AND list_contains(countries, 'Germany')
GROUP BY publisher
ORDER BY articles DESC, publisher;
```

## Countries at one publisher

```sql
-- Open access and agreements by country, Elsevier, 2025
-- An article counts once for each country of its first author
SELECT
  country,
  count(*) AS articles,
  count(*) FILTER (access = 'hybrid open access' AND list_contains(eligible_countries, country)) AS hybrid_open_eligible,
  count(*) FILTER (access = 'hybrid open access' AND NOT list_contains(eligible_countries, country)) AS hybrid_open_not_eligible,
  count(*) FILTER (access = 'fully open access' AND list_contains(eligible_countries, country)) AS fully_open_eligible,
  count(*) FILTER (access = 'fully open access' AND NOT list_contains(eligible_countries, country)) AS fully_open_not_eligible,
  count(*) FILTER (access = 'subscription' AND list_contains(eligible_countries, country)) AS hybrid_closed_eligible,
  count(*) FILTER (access = 'subscription' AND NOT list_contains(eligible_countries, country)) AS hybrid_closed_not_eligible,
  round(avg((access <> 'subscription')::INT), 4) AS share_open
FROM article_countries
WHERE year = 2025
  AND publisher = 'Elsevier'
GROUP BY country
ORDER BY articles DESC, country;
```

## One institution

The ID is that of the University of Göttingen. If the institution has an entry in `part_of`, search `unit_ids` instead of `institution_ids`.

```sql
-- Open access and agreements by publisher, 01y9bpm73, 2025
-- Only articles with a record in Crossref, as in all tables by institution and agreement
SELECT
  publisher,
  count(*) AS articles,
  count(*) FILTER (access = 'hybrid open access' AND eligible) AS hybrid_open_eligible,
  count(*) FILTER (access = 'hybrid open access' AND NOT eligible) AS hybrid_open_not_eligible,
  count(*) FILTER (access = 'fully open access' AND eligible) AS fully_open_eligible,
  count(*) FILTER (access = 'fully open access' AND NOT eligible) AS fully_open_not_eligible,
  count(*) FILTER (access = 'subscription' AND eligible) AS hybrid_closed_eligible,
  count(*) FILTER (access = 'subscription' AND NOT eligible) AS hybrid_closed_not_eligible,
  round(avg((access <> 'subscription')::INT), 4) AS share_open
FROM articles
WHERE year = 2025
  AND list_contains(institution_ids, '01y9bpm73')
  AND in_crossref
GROUP BY publisher
ORDER BY articles DESC, publisher;
```

## Institutions in a country

```sql
-- Open access by institution, Austria, 2025
-- An article counts once for each institution of its first author
-- Only institutions in Austria
-- Only articles with a record in Crossref, as in all tables by institution and agreement
SELECT
  institution,
  institution_id,
  count(*) AS articles,
  count(*) FILTER (access = 'hybrid open access') AS hybrid_open,
  count(*) FILTER (access = 'fully open access') AS fully_open,
  count(*) FILTER (access = 'subscription') AS subscription,
  round(avg((access <> 'subscription')::INT), 4) AS share_open,
  count(*) FILTER (list_contains(eligible_countries, 'Austria')) AS eligible_est,
  count(*) FILTER (access = 'subscription' AND in_repository) AS repository_only
FROM article_institutions
WHERE year = 2025
  AND list_contains(countries, 'Austria')
  AND country = 'Austria'
  AND in_crossref
GROUP BY institution, institution_id
ORDER BY articles DESC, institution;
```

## An agreement over the years

Two consecutive agreements together.

```sql
-- Open access by year, wiley2019deal and wiley2024deal, all years
-- Only articles with a record in Crossref, as in all tables by institution and agreement
SELECT
  year,
  count(*) AS articles,
  count(*) FILTER (access = 'hybrid open access') AS hybrid_open,
  count(*) FILTER (access = 'fully open access') AS fully_open,
  count(*) FILTER (access = 'subscription') AS subscription,
  round(avg((access <> 'subscription')::INT), 4) AS share_open,
  count(*) FILTER (eligible) AS eligible_est,
  count(*) FILTER (access = 'subscription' AND in_repository) AS repository_only
FROM articles
WHERE list_has_any(agreements, ['wiley2019deal', 'wiley2024deal'])
  AND in_crossref
GROUP BY year
ORDER BY year;
```

## Institutions in an agreement

```sql
-- Open access by institution, wiley2024deal, 2025
-- An article counts once for each participating institution of its first author
-- Only articles with a record in Crossref, as in all tables by institution and agreement
SELECT
  institution,
  institution_id,
  count(*) AS articles,
  count(*) FILTER (access = 'hybrid open access') AS hybrid_open,
  count(*) FILTER (access = 'fully open access') AS fully_open,
  count(*) FILTER (access = 'subscription') AS subscription,
  round(avg((access <> 'subscription')::INT), 4) AS share_open,
  count(*) FILTER (eligible) AS eligible_est,
  count(*) FILTER (access = 'subscription' AND in_repository) AS repository_only
FROM article_participants
WHERE year = 2025
  AND agreement_id = 'wiley2024deal'
  AND in_crossref
GROUP BY institution, institution_id
ORDER BY articles DESC, institution;
```

## One institution in an agreement

```sql
-- Articles eligible through this institution, as on the agreement pages
SELECT
  year,
  count(*) AS articles,
  count(*) FILTER (access = 'hybrid open access') AS hybrid_open,
  count(*) FILTER (access = 'fully open access') AS fully_open,
  count(*) FILTER (access = 'subscription') AS subscription,
  round(avg((access <> 'subscription')::INT), 4) AS share_open
FROM article_participants
WHERE agreement_id = 'els2023deal'
  AND institution_id = '01y9bpm73'
  AND in_crossref
GROUP BY year
ORDER BY year;
```

## Journals with eligible articles that are not open access

```sql
-- Open access by journal, wiley2024deal, subscription, 2025
-- Only articles with a record in Crossref, as in all tables by institution and agreement
SELECT
  journal,
  issn_l,
  publisher,
  count(*) AS articles,
  count(*) FILTER (access = 'hybrid open access') AS hybrid_open,
  count(*) FILTER (access = 'fully open access') AS fully_open,
  count(*) FILTER (access = 'subscription') AS subscription,
  round(avg((access <> 'subscription')::INT), 4) AS share_open,
  count(*) FILTER (eligible) AS eligible_est,
  count(*) FILTER (access = 'subscription' AND in_repository) AS repository_only
FROM articles
WHERE year = 2025
  AND list_contains(agreements, 'wiley2024deal')
  AND access = 'subscription'
  AND in_crossref
GROUP BY journal, issn_l, publisher
ORDER BY articles DESC, journal;
```

## Licences

```sql
-- Licences by publisher, hybrid open access, 2025
SELECT
  publisher,
  count(*) AS open_access,
  count(*) FILTER (licence = 'CC BY') AS cc_by,
  count(*) FILTER (licence NOT IN ('CC BY', 'CC BY-NC-ND')) AS other_cc,
  count(*) FILTER (licence = 'CC BY-NC-ND') AS cc_by_nc_nd,
  count(*) FILTER (licence IS NULL) AS no_licence,
  round(avg((coalesce(licence = 'CC BY', false))::INT), 4) AS share_cc_by
FROM articles
WHERE year = 2025
  AND access = 'hybrid open access'
  AND access <> 'subscription'
GROUP BY publisher
ORDER BY open_access DESC, publisher;
```

## Metadata in Crossref

```sql
-- Open metadata by publisher, 2025
SELECT
  publisher,
  count(*) AS cc_licensed,
  count(*) FILTER (has_affiliation) AS with_affiliation,
  count(*) FILTER (has_orcid) AS with_orcid,
  count(*) FILTER (has_funder) AS with_funder,
  count(*) FILTER (has_abstract) AS with_abstract
FROM articles
WHERE year = 2025
  AND licence IS NOT NULL
GROUP BY publisher
ORDER BY cc_licensed DESC, publisher;
```

## Eligible articles and OpenAPC

Institutions report late, so take a year before 2025.

```sql
-- OpenAPC by publisher, Germany, 2024
SELECT
  publisher,
  count(*) FILTER (eligible_open) AS eligible_open,
  count(*) FILTER (eligible_open AND reported IS NOT NULL) AS in_openapc,
  count(*) FILTER (eligible_open AND reported = 'under an agreement') AS in_openapc_agreement,
  count(*) FILTER (eligible_open AND reported = 'with a charge') AS in_openapc_apc,
  count(*) FILTER (eligible_open AND reported IS NULL) AS not_in_openapc,
  count(*) FILTER (NOT eligible_open) AS only_in_openapc
FROM openapc
WHERE year = 2024
  AND country = 'Germany'
GROUP BY publisher
ORDER BY eligible_open DESC, publisher;
```

## Institutions in an agreement and OpenAPC

```sql
-- OpenAPC by institution, els2023deal, 2024
-- An article counts once for each of its institutions
SELECT
  institution,
  institution_id,
  count(*) FILTER (eligible_open) AS eligible_open,
  count(*) FILTER (eligible_open AND reported IS NOT NULL) AS in_openapc,
  count(*) FILTER (eligible_open AND reported = 'under an agreement') AS in_openapc_agreement,
  count(*) FILTER (eligible_open AND reported = 'with a charge') AS in_openapc_apc,
  count(*) FILTER (eligible_open AND reported IS NULL) AS not_in_openapc,
  count(*) FILTER (NOT eligible_open) AS only_in_openapc
FROM openapc_agreements
WHERE year = 2024
  AND agreement_id = 'els2023deal'
GROUP BY institution, institution_id
ORDER BY eligible_open DESC, institution;
```

## The articles behind a number

Keep the conditions of the count, add those of the row and of the column, and select the articles. Here: the number in `hybrid_closed_eligible` for Wiley in "A country: with and without an agreement".

```sql
-- The articles behind the number: hybrid_closed_eligible, Wiley
SELECT
  doi,
  journal,
  publisher,
  year,
  access,
  licence,
  agreements
FROM articles
WHERE year = 2025
  AND list_contains(countries, 'Germany')
  AND publisher = 'Wiley'
  AND access = 'subscription' AND list_contains(eligible_countries, 'Germany')
ORDER BY journal, doi;
```
