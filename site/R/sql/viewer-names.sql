-- Names of institutions and agreements, OpenAPC, and what the form offers. Reads the files
-- written by viewer-year.sql

-- ---- Institutions --------------------------------------------------------------------
-- The name in OpenAlex, or else on an agreement list, and the most frequent country.
-- `part_of`: for the IDs in unit_ids, the institution they are counted with
CREATE TEMP TABLE listed AS
  SELECT short(ror) AS id, coalesce(any_value(i.name), min(a.inst_name)) AS name
  FROM 'my_data/institutions.parquet' i
  FULL JOIN 'my_data/agreement_institutions.parquet' a USING (ror)
  GROUP BY 1;
COPY (
  WITH used AS (
    SELECT DISTINCT unnest(
      list_concat(institution_ids, [split_part(x, ':', 2) FOR x IN eligible_through])
    ) AS institution_id
    FROM '{out}/places-*.parquet'
  ), place AS (
    SELECT institution_id, country
    FROM (
      SELECT institution_id, country, count(*) AS n
      FROM first_authors
      GROUP BY ALL
    )
    QUALIFY row_number() OVER (PARTITION BY institution_id ORDER BY n DESC, country) = 1
  ), unit AS (
    SELECT
      short(ror) AS institution_id,
      any_value(kb_unit) AS name,
      any_value(short(top)) AS part_of
    FROM kb
    WHERE has_units
      AND ror <> top
      AND short(ror) IN (SELECT unnest(unit_ids) FROM '{out}/places-*.parquet')
    GROUP BY 1
  )
  SELECT
    institution_id,
    coalesce(page.institution, unit.name, listed.name, 'ROR ' || institution_id) AS institution,
    CASE WHEN part_of IS NULL THEN country ELSE 'Germany' END AS country,
    part_of
  FROM (FROM used UNION SELECT institution_id FROM unit)
  LEFT JOIN unit USING (institution_id)
  LEFT JOIN page ON short(top) = institution_id
  LEFT JOIN listed ON id = institution_id
  LEFT JOIN place USING (institution_id)
  ORDER BY institution, institution_id
) TO '{out}/institutions.parquet' (FORMAT parquet, COMPRESSION zstd);

-- ---- Agreements ----------------------------------------------------------------------
CREATE TEMP TABLE a AS
  SELECT
    agreement_id,
    coalesce(any_value(agreement_name), agreement_id) AS agreement,
    coalesce(
      any_value(known_period),
      any_value(CASE WHEN NOT is_period_inferred THEN start_date || ' to ' || end_date END)
    ) AS period
  FROM 'my_data/agreements.parquet'
  LEFT JOIN known USING (agreement_id)
  GROUP BY 1;
COPY (
  SELECT DISTINCT agreement_id, coalesce(agreement, agreement_id) AS agreement, period
  FROM (SELECT DISTINCT unnest(agreements) AS agreement_id FROM '{out}/counts-*.parquet')
  LEFT JOIN a USING (agreement_id)
  ORDER BY 1
) TO '{out}/agreements.parquet' (FORMAT parquet, COMPRESSION zstd);

-- ---- OpenAPC -------------------------------------------------------------------------
-- One row per article and country: the eligible open access articles of a country, and those
-- that its institutions reported. `one_per_article`: TRUE in one row of each article, to count
-- all countries together. An article that is eligible in no known country has a row without
-- one, where a report from any country counts. The same rules as in figures/openapc.R
COPY (
  WITH reports AS (
    SELECT
      doi,
      country,
      min(CASE WHEN agreement IS NULL THEN 'with a charge' ELSE 'under an agreement' END) AS reported
    FROM 'my_data/openapc.parquet'
    JOIN names USING (country_code)
    GROUP BY ALL
  ), x AS (
    SELECT doi, year, journal, issn_l, publisher, access, eligible, eligible_countries
    FROM '{out}/articles-*.parquet'
  ), estimate AS (
    SELECT
      doi,
      unnest(if(len(eligible_countries) > 0, eligible_countries, [NULL])) AS country
    FROM x
    WHERE eligible AND access <> 'subscription'
  ), compared AS (
    SELECT doi, country, estimate.doi IS NOT NULL AS eligible_open, reports.reported
    FROM estimate
    FULL JOIN reports USING (doi, country)
    WHERE estimate.doi IS NOT NULL OR reports.reported = 'under an agreement'
  ), anywhere AS (
    SELECT doi, min(reported) AS reported
    FROM reports
    GROUP BY doi
  ), complete AS (
    SELECT
      doi,
      country,
      eligible_open,
      CASE WHEN country IS NULL THEN anywhere.reported ELSE compared.reported END AS reported
    FROM compared
    LEFT JOIN anywhere USING (doi)
  )
  SELECT
    country,
    year,
    publisher,
    journal,
    issn_l,
    doi,
    access,
    eligible_open,
    reported,
    row_number() OVER (
      PARTITION BY doi
      ORDER BY eligible_open DESC, reported NULLS LAST, country
    ) = 1 AS one_per_article
  FROM complete
  JOIN x USING (doi)
  ORDER BY ALL
) TO '{out}/openapc.parquet' (FORMAT parquet, COMPRESSION zstd, COMPRESSION_LEVEL 19);

-- ---- To pick from in the form ----------------------------------------------------------
-- Institutions with 20 or more articles in the last complete year, and the hospitals and
-- institutes in unit_ids. One abroad, as the Max Planck Institute for Psycholinguistics, counts
-- as an institution of its own
COPY (
  WITH counts AS (
    SELECT id, count(*) AS n
    FROM (
      SELECT unnest(institution_ids) AS id
      FROM '{out}/places-{last_year}.parquet'
      WHERE in_crossref
    )
    GROUP BY 1
  )
  SELECT id, institution || ', ' || country AS label, NULL AS kind
  FROM counts
  JOIN '{out}/institutions.parquet' ON institution_id = id
  WHERE n >= 20 AND NOT starts_with(institution, 'ROR ')
  UNION ALL
  SELECT
    'u:' || short(kb.ror),
    CASE
      WHEN kb_unit IS NULL
        THEN coalesce(listed.name, page.institution) || ', only ROR ' || short(kb.ror)
      ELSE kb_unit || ', Germany, ROR ' || short(kb.ror)
    END,
    'unit'
  FROM kb
  JOIN page USING (top)
  LEFT JOIN listed ON id = short(kb.ror)
  WHERE has_units
    AND short(kb.ror) IN (SELECT unnest(unit_ids) FROM '{out}/places-*.parquet')
  ORDER BY label, id
) TO '{lists}/institutions.json' (ARRAY true);
COPY (
  SELECT agreement_id AS id, left(agreement, 80) || ', ' || agreement_id AS label
  FROM '{out}/agreements.parquet'
  ORDER BY label, id
) TO '{lists}/agreements.json' (ARRAY true);

-- Which choices of the form have articles together. `m`: a bit per year and access type.
-- A country fits an agreement if one of its institutions takes part, not if an author from
-- a participating institution abroad has a second address there
CREATE TEMP TABLE x AS
  SELECT
    publisher,
    countries,
    agreements,
    eligible_through,
    unit_ids,
    in_crossref,
    1::BIGINT << (
      (year - {first_year}) * 3
      + CASE access WHEN 'hybrid open access' THEN 0 WHEN 'fully open access' THEN 1 ELSE 2 END
    ) AS m
  FROM '{out}/places-*.parquet';
CREATE TEMP TABLE through AS
  SELECT DISTINCT split_part(pair, ':', 1) AS a, split_part(pair, ':', 2) AS id, unit_ids
  FROM (SELECT unnest(eligible_through) AS pair, unit_ids FROM x WHERE in_crossref);
COPY (
  SELECT '' AS a, publisher, c, bit_or(m) AS m
  FROM (SELECT publisher, unnest(list_append(countries, '')) AS c, m FROM x)
  GROUP BY ALL
  UNION ALL
  SELECT a, publisher, c, bit_or(m)
  FROM (
    SELECT a, publisher, unnest(list_append(countries, '')) AS c, m
    FROM (SELECT unnest(agreements) AS a, publisher, countries, m FROM x WHERE in_crossref)
  )
  WHERE c = ''
    OR (a, c) IN (
      SELECT (a, country)
      FROM through
      JOIN '{out}/institutions.parquet' ON id = institution_id
    )
  GROUP BY ALL
  ORDER BY a, publisher, c
) TO '{lists}/together.csv';
COPY (
  SELECT DISTINCT a, id FROM through
  UNION
  SELECT DISTINCT a, 'u:' || u.institution_id
  FROM (SELECT a, id, unnest(unit_ids) AS unit FROM through)
  JOIN '{out}/institutions.parquet' u ON u.institution_id = unit AND part_of = id
  ORDER BY ALL
) TO '{lists}/taking_part.csv';
