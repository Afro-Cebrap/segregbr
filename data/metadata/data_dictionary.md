# Data dictionary

Final dataset: `data/3_gold/sf_segregation_indices_<year>.parquet` and `sf_segregation_indices_all_years.parquet`.

## Row types

| Row | `code_tract` | `code_muni` | `unit_type` |
|---|---|---|---|
| Census tract, relative to its municipality | tract code | municipality code | `muni` |
| Same tract, relative to its metropolitan area (RM) | tract code | municipality code | `metro` |
| Municipality total | `Total` | municipality code | `muni` |
| RM total | `Total` | `Total` | `metro` |


 Use `unit_type`, not `name_metro`, to choose the reference unit.

## Identification

| Column | Description |
|---|---|
| `year` | Census year (2010 or 2022) |
| `code_tract` | Census tract code or `Total` |
| `code_muni` | Municipality code or `Total` |
| `name_metro` | Metropolitan area name. `NA` outside an RM |
| `abbrev_state` | State abbreviation |
| `unit_type` | Reference unit for the indices: `muni`, `metro` or `NA` |
| `geometry` | Geometry from geobr. RM geometry is the union of its municipalities |

Other columns inherited from geobr may be present and depend on the geobr version. `src/main.R` removes some of them from the combined file only, so the yearly files can have more columns.

## Population

Counts and proportions refer to the tract on tract rows, and to the whole unit on total rows

| Count | Proportion | Group |
|---|---|---|
| `n_branca` | `percent_branca` | Branca |
| `n_preta` | `percent_preta` | Preta |
| `n_parda` | `percent_parda` | Parda |
| `n_amarela` | `percent_amarela` | Amarela |
| `n_indigena` | `percent_indigena` | Indígena |
| `n_preta_ou_parda` | `percent_preta_ou_parda` | Preta + parda |
| `n_total` | | Sum of the five groups |

## Segregation indices

**On total rows** the value is the index of the unit

| Column | Meaning |
|---|---|
| `dissimilarity` | Multigroup dissimilarity (D) |
| `index_h` | Information theory index (H) |
| `iso_branca_branca` | Isolation of branca |
| `iso_pp_pp` | Isolation of preta + parda (`pp`) |
| `exp_branca_pp` | Exposure of branca to `pp` |
| `exp_pp_branca` | Exposure of `pp` to branca |
| `exp_branca_amarela` | Exposure of branca to amarela |
| `exp_amarela_branca` | Exposure of amarela to branca |
| `iso_amarela_amarela` | Isolation of amarela |
| `exp_branca_indigena` | Exposure of branca to indigena |
| `exp_indigena_branca` | Exposure of indigena to branca |
| `iso_indigena_indigena` | Isolation of indigena |
