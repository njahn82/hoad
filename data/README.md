# Tables missing in data release 2026-11-18

These are tables of [jn_analytics](https://github.com/njahn82/jn_analytics), copied on 22 December 2026. `site/R/data.R` puts them into `my_data/`. Delete this folder and the last lines of `data.R` once a release has them.

- `institutions.parquet`: name, other names, country and type per ROR ID, from OpenAlex, for all institutions of first authors and all participants of agreements.
- `kb_institutions.parquet`: German institutions and sectors as coded by the Kompetenznetzwerk Bibliometrie, by ROR ID.
- `openapc.parquet`: articles reported to [OpenAPC](https://github.com/OpenAPC/openapc-de), data of 18 December 2026, under the [Open Database License 1.0](https://opendatacommons.org/licenses/odbl/1-0/). Name OpenAPC as the source wherever these numbers are used.
