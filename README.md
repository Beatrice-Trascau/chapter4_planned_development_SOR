# Planned development areas and species occurrence records in Norway

Code for Chapter 4 (Paper 4) of my PhD thesis. The analysis asks whether areas zoned for future development in Norwegian municipal plans are sampled differently by biodiversity occurrence data (GBIF) than the land around them, and whether this differs for red-listed and alien species.

Each **development polygon** is paired with a **buffer** of roughly equal area around it, giving 129,881 polygon–buffer pairs across 353 municipalities. Most models compare the two sides of each pair, with municipality (and pair) as random effects.

## Hypotheses

| | Hypothesis | Script |
|---|---|---|
| **H1** | Development polygons are less likely than their buffers to have zero records | `4.1` |
| **H2a** | Polygons hold a greater (area-adjusted) share of species occurrence records (SOR) than buffers | `4.1` |
| **H2b** | The polygon share of SOR increases with area | `4.1` |
| **H2c** | Polygons have higher species richness than buffers | `4.2` |
| **H2d** | Polygons have higher sampling completeness than buffers | `4.3` |
| **H3** | Urban and near-urban polygons have more SOR than other development types | `5.1`–`5.4` |
| **H4a–d** | As H2a–d, for red-listed species (CR, EN, VU, NT, DD), compared against a Least Concern baseline | `6.1`–`6.3` |
| **H5a–d** | As H2a–d, for alien species, plus a split into high-impact (SE, HI) and lower-impact categories | `7.1`–`7.3` |

## Data

Raw data are not in this repository. Download them from the sources below and place them in `data/raw_data/`.

| Data | Source | File name expected |
|---|---|---|
| Planned development areas | NINA, [*Planlagt utbyggingsareal i Norge*](https://maps.nina.no/planlagt-utbyggingsareal-i-norge) (downloaded 28.10.2025) | `nina_planagt.gpkg` |
| Species occurrences | GBIF: Norway, 2008–2024, with coordinates. **DOI: [10.15468/dl.ykqkyn](https://doi.org/10.15468/dl.ykqkyn)** | created by `2.1` |
| Land cover | Hovedøkosystem (main ecosystem map of Norway) | `Hovedokosystem_nedlasting/Hovedokosystem.gdb` |
| Norwegian Red List 2021 | Artsdatabanken | `rødliste-2021.xlsx` |
| Norwegian Alien Species List 2023 | Artsdatabanken (Fremmedartslista) | `fremmedartslista-2023.xlsx` |
| Manual taxonomic harmonisation | Author-compiled (non-exact GBIF backbone matches for both lists) | `Species_Taxonomic_Harmonisation.xlsx` |
| Population grid (250 m) | SSB, via [GeoNorge](https://www.geonorge.no) | `ssb_population_grid_250m.gdb` |
| Municipality boundaries (2024) | Kartverket, via GeoNorge | `Basisdata_0000_Norge_25833_Kommune_GeoJSON.geojson` |

The polygon buffers (`data/derived_data/NoAggPlanBufferNew.gpkg`) were made outside this pipeline and are read in by `3.5`.

All spatial data are projected to ETRS89 / UTM zone 33N (EPSG:25833).

## Repository structure

```
├── scripts/            # analysis scripts (run in numerical order)
├── data/
│   ├── raw_data/       # downloaded inputs (not tracked)
│   ├── derived_data/   # intermediate .rds/.csv outputs
│   └── models/         # fitted models (.RData) and inference objects (.rds)
└── figures/            # figures (.png/.pdf) and results tables (.csv)
```

`0_setup.R` installs and loads the required packages and creates this folder structure. Every other script sources it first, and paths are built with `here::here()`, so open the project from its root (e.g. the `.Rproj` file).

## Workflow

Run the scripts in numerical order. Each script reads what the previous ones saved to `data/derived_data/`.

### 0. Setup
- **`0_setup.R`**: installs and loads packages and creates the project folders.

### 1. Planned development data
- **`1.1_planlagt_preparation.R`**: downloads the NINA dataset (through Google Drive) and inspects it.
- **`1.2_planlagt_exploration.R`**: makes summary statistics by development category (Table S1), a map of the polygons (Fig. S1) and area distributions (Fig. S2).

### 2. GBIF occurrence data
- **`2.1_GBIF_download.R`**: requests and imports the GBIF download. Add your own GBIF credentials before running it.
- **`2.2_GBIF_data_cleaning.R`**: removes fossil, living and material-citation records; keeps only Animalia, Plantae and Fungi recorded to species level; drops duplicates and records flagged by `CoordinateCleaner`, records with coordinate uncertainty ≥ 1 km and absence records. Writes `clean_occurrences_1km.txt`.

### 3. Data integration
- **`3.3_redlist_GBIF_planlagt.R`**: matches Red List names to the GBIF backbone and makes the red-list composition figure (Fig. 5).
- **`3.4_alien_species_list_GBIF_planlagt.R`**: matches alien-list names to the GBIF backbone (non-exact matches resolved by hand), saves the cleaned list and makes the alien-composition figures (Figs. 6–7).
- **`3.5_create_buffers_add_landcover.R`**: repairs invalid geometries, removes Ports & Marinas, computes areas from geometry, assigns the dominant terrestrial land cover, removes polygons lying entirely in water, pairs polygons with their buffers and saves `polygon_buffer_data.rds`.
- **`3.8_polygons_extract_GBIF_occurrences.R`**: spatially joins occurrences to polygons and buffers, in chunks across 4 forked cores. Saves the per-side counts (`h2_polygon_buffer_data.rds`) and the occurrence-level join (`h2d_polygon_buffer_occurrence_join.rds`), and makes the descriptive figures (Figs. 1–4, 8) and the municipality maps (Fig. 3, supplementary maps).
- **`3.9_polygon_GBIF_quality_check.R`**: runs pass/fail integrity checks on the join, including recomputing counts for a random sample directly from the geometries.

### 4. H1 and H2: all species
- **`4.1_H2ab_models.R`**: fits a beta-binomial model of the polygon share of SOR within record-bearing pairs, with an area offset (H2a, H2b), and a binomial presence model on both sides of each pair (H1).
- **`4.2_H2c_models.R`**: fits negative binomial and zero-inflated NB models of species richness (H2c).
- **`4.3_H2d_models.R`**: computes completeness from Chao1 and ICE (with years as sampling units), modelled with ordered-beta GLMMs (H2d). Chao2 and event-based estimates are also calculated.

### 5. H3: development type and urbanisation (development polygons only)
- **`5.1_GeoNorge_add_population_density_for_H3.R`**: computes area-weighted population density for each polygon from the SSB 250 m grid. Polygons not covered by a published cell are set to 0.
- **`5.2_H3_GLMM.R`**: models record density by development category with an NB/ZINB model and log(area) offset, followed by Tukey pairwise contrasts.
- **`5.3_H3_area_slope_models.R`**: tests whether the scaling of records with area differs between land-cover types.
- **`5.4_H3_populations_density_models.R`**: models record density against population density, overall and by land cover.

### 6. H4: red-listed species
- **`6.1_H4ab_models.R`**: builds the final harmonised Red List and the red-listed per-side datasets, then runs the share and presence models (H4a, H4b) alongside a Least Concern baseline for comparison.
- **`6.2_H4c_models.R`**: models red-listed species richness (NB / ZINB / hurdle) (H4c).
- **`6.3_H4d_models.R`**: estimates sampling completeness of red-listed species (H4d).

### 7. H5: alien species
- **`7.1_H5ab_models.R`**: builds the alien per-side datasets (all, high-impact and lower-impact), then runs the share and presence models (H5a, H5b).
- **`7.2_H5c_models.R`**: models alien species richness, with a comparison by impact category (H5c).
- **`7.3_H5d_models.R`**: estimates sampling completeness of alien species (H5d).

## Modelling approach

- **Framework:** GLMMs fitted with `glmmTMB`. Model structure (additive vs. interaction; NB vs. zero-inflated vs. hurdle) is chosen by AIC (`bbmle::AICtab`) and likelihood-ratio tests.
- **Random effects:** municipality, or pair nested in municipality where both sides of a pair are modelled.
- **Diagnostics:** simulated residuals with `DHARMa` (dispersion, zero-inflation, outliers).
- **Inference:** marginal means, contrasts and slopes from `emmeans`; predictions from `ggeffects`, made only within the observed range of each land-cover type.
- **Outputs:** coefficient tables and hypothesis summaries go to `figures/` as `.csv`. Fitted models go to `data/models/`.

## Requirements

- R (≥ 4.1, because the scripts use the native pipe `|>`)
- Packages loaded by `0_setup.R`: `here`, `sf`, `dplyr`, `tidyr`, `ggplot2`, `cowplot`, `viridis`, `ggspatial`, `scales`, `terra`, `geodata`, `CoordinateCleaner`, `stringr`, `tidyterra`, `readxl`, `rgbif`, `glmmTMB`, `DHARMa`, `emmeans`, `ggeffects`, `broom.mixed`, `bbmle`, `lme4`, `iNEXT`, `SpadeR`
- Also needed: `googledrive` (`1.1`), `patchwork` (`3.4`), `forcats` (`3.8`)

**Note:** `3.8` uses `parallel::mclapply`, which forks processes and therefore does not run in parallel on Windows. On Windows, set `n_cores <- 1` or switch to `parLapply`. The full GBIF dataset (~18.8 M records) and the spatial joins need a lot of memory.

## Citation

If you use this code, please cite the thesis chapter / paper (citation to be added) and the GBIF download:

> GBIF.org (2025) GBIF Occurrence Download https://doi.org/10.15468/dl.ykqkyn

## Contact

Beatrice M. Trascau, Norwegian University of Science and Technology (NTNU)
