-- Data release 2026-12-22. Last complete year: 2025. 2026 is in progress
-- Written by site/R/skill.mjs. {data} is the folder or address of the files
CREATE OR REPLACE VIEW articles AS SELECT * FROM read_parquet([
  '{data}/articles-2019.parquet',
  '{data}/articles-2020.parquet',
  '{data}/articles-2021.parquet',
  '{data}/articles-2022.parquet',
  '{data}/articles-2023.parquet',
  '{data}/articles-2024.parquet',
  '{data}/articles-2025.parquet',
  '{data}/articles-2026.parquet'
], union_by_name = true);
CREATE OR REPLACE VIEW institutions AS SELECT * FROM read_parquet('{data}/institutions.parquet');
CREATE OR REPLACE VIEW agreement_names AS SELECT * FROM read_parquet('{data}/agreements.parquet');
CREATE OR REPLACE VIEW openapc AS SELECT * FROM read_parquet('{data}/openapc.parquet');
CREATE OR REPLACE VIEW openapc_agreements AS SELECT * FROM read_parquet('{data}/openapc-agreements.parquet');
CREATE OR REPLACE VIEW article_countries AS SELECT *, countries[1] AS country FROM articles WHERE len(countries) > 0
  UNION ALL SELECT *, unnest(countries[2:]) AS country FROM articles WHERE len(countries) > 1;
CREATE OR REPLACE VIEW article_institutions AS SELECT * FROM (SELECT *, institution_ids[1] AS institution_id FROM articles WHERE len(institution_ids) > 0
  UNION ALL SELECT *, unnest(institution_ids[2:]) AS institution_id FROM articles WHERE len(institution_ids) > 1) JOIN institutions USING (institution_id);
CREATE OR REPLACE VIEW article_participants AS SELECT * FROM (SELECT * EXCLUDE (pair), split_part(pair, ':', 1) AS agreement_id, split_part(pair, ':', 2) AS institution_id FROM (SELECT *, eligible_through[1] AS pair FROM articles WHERE len(eligible_through) > 0
  UNION ALL SELECT *, unnest(eligible_through[2:]) AS pair FROM articles WHERE len(eligible_through) > 1)) JOIN institutions USING (institution_id);
CREATE OR REPLACE VIEW article_agreements AS SELECT * FROM (SELECT *, agreements[1] AS agreement_id FROM articles WHERE len(agreements) > 0
  UNION ALL SELECT *, unnest(agreements[2:]) AS agreement_id FROM articles WHERE len(agreements) > 1) JOIN agreement_names USING (agreement_id);
