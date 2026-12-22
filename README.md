# territorios_negros

Data processing pipeline for the **"Mapa da Segregação"** dashboard.

## Overview

This project implements a sequential pipeline to estimate racial segregation indices across Brazilian territories using 2010 and 2022 Census data. The final output is a set of optimized Parquet files that power the interactive visualization dashboard.

Census tract data comes from IBGE through [censobr](https://github.com/ipeaGIT/censobr), and geographies come from [geobr](https://github.com/ipeaGIT/geobr).

Indices are calculated for census tracts, municipalities and metropolitan areas (RMs):

- Multigroup dissimilarity (D) and information theory index (H), using five groups: branca, preta, parda, amarela and indigena.
- Exposure and isolation, with preta and parda combined (`pp`), plus amarela and indigena in relation to branca.

Column definitions are available in the [data dictionary](data/metadata/data_dictionary.md).

## Project Structure

```text
src/                             # Source code for pipelines and business logic
├── main.R                       # Entry point: runs the whole pipeline
├── 01_geo_br.R                  # Geo data prep (geobr) -> data/2_silver (transformed)
├── 02_population.R              # Census pull (censobr) -> data/1_bronze (raw)
├── 03_segregation_indices.R     # Segregation indices -> data/3_gold
└── utils/                       # Constants, setup, logging and index formulas
sandbox/                         # Drafts and exploratory scripts (not used by the pipeline)
reports/                         # Reserved for reports
tests/                           # testthat tests
data/
├── 1_bronze/                    # Raw cache of census and original vector data
├── 2_silver/                    # Cleaned/integrated data (e.g. geo_br)
├── 3_gold/                      # Consolidated final indices and aggregates
└── metadata/                    # Data dictionary
makefile                         # Declarative orchestrator for infrastructure and execution
```

> **Code review.** Pull requests are reviewed by the Gui do Bosque bot, which lives in
> [Afro-Cebrap/gui-do-bosque](https://github.com/Afro-Cebrap/gui-do-bosque). Request the
> `gui-do-bosque` team as reviewer; this repo only holds the caller workflow
> (`.github/workflows/gui_do_bosque.yml`) and the `GEMINI_API_KEY` secret.

> **Medallion tiering.** Raw `read_*()` pulls land in `1_bronze`; transformed/joined
> products in `2_silver`; consumption-ready indices in `3_gold`. Tier *contents* are
> git-ignored (skeleton preserved via `.gitkeep`); `data/metadata/` is versioned.

## Setup & Execution

Run all commands from the repository root. The R and package versions are recorded in `renv.lock` (R 4.5.0). An internet connection is needed to download the data.

### 1. Environment Setup
The project uses `renv` for dependency management.
```r
source("src/utils/setup.R")
```

### 2. Pipeline Execution
```r
source("src/main.R")
```
runs the scripts in order for each year in `CENSUS_YEARS` (`src/utils/constants.R`).

With `make`:
```bash
make setup
make all
```
### 3. Outputs

| File | Content |
|---|---|
| `data/1_bronze/census_tracts_br_<year>.parquet` | Census tract data as returned by censobr |
| `data/2_silver/geo_br_<year>.parquet` | Census tract, municipality and RM geographies |
| `data/3_gold/sf_segregation_indices_<year>.parquet` | Indices and population for one year |
| `data/3_gold/sf_segregation_indices_all_years.parquet` | Both years combined |

> **Before using the data:** census tracts in a metropolitan area have two rows (`unit_type` = `muni` and `metro`). Filter by `unit_type` before adding population counts.

### 4. Tests
Install `testthat` first with `renv::install("testthat")`.
```bash
make test
```
Tests that need pipeline outputs are skipped when the files do not exist.

## License

This project is licensed under the MIT License - see the [LICENSE.md](LICENSE.md) file for details.
