# DuckDB-WASM 1.29.0 (DuckDB 1.1.1)

Downloaded from jsDelivr on 2026-12-15, so that the data viewer does not need a CDN.

| File | Source | Licence |
|---|---|---|
| `duckdb-eh.wasm.gz`, `duckdb-browser-eh.worker.js` | npm `@duckdb/duckdb-wasm@1.29.0`, SHA-256 compared with jsDelivr's list; the `.wasm` was then compressed with `gzip -9` | MIT |
| `duckdb.mjs` | the same package as a module (`+esm`) | MIT |
| `apache-arrow.mjs`, `flatbuffers.mjs` | `apache-arrow@17.0.0`, `flatbuffers@24.3.25` (`+esm`) | Apache 2.0 |
| `v1.1.1/wasm_eh/parquet.duckdb_extension.wasm` | `extensions.duckdb.org/v1.1.1/`, unchanged; DuckDB checks the signature when it loads the file | MIT |
| `tslib.mjs` | `tslib@2.6.3` (`+esm`) | 0BSD |

In the `.mjs` files, only the import addresses were changed to these local files and the source map lines removed.
Needs Chrome or Edge 95, Firefox 113, Safari 16.4 or later.

## Publishing with Quarto

Quarto does not find these files by itself. List them in `_quarto.yml`:

```yaml
project:
  resources:
    - duckdb/**
    - figures/**
    - data.js
    - data-questions.js
    - sql-colours.js
```
