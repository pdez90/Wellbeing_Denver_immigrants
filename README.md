# Neighborhood Built Environments, Subjective Well-Being, and Neighborhood Social Connectedness among Immigrants in Metropolitan Denver, Colorado

Analysis code for the paper. The scripts prepare the respondent file, estimate
the models, and write every table and figure of the main text and the
Supplementary Information that is produced from data.

**No data is included in this repository.** The survey contains approximate
residential locations of foreign-born respondents and is not publicly
redistributable; the third-party spatial datasets are large and separately
licensed. [`DATA_MANIFEST.md`](DATA_MANIFEST.md) lists every input and where to
obtain it. The only results in the repository are the aggregate tables and
figures the interactive explorer in [`app/`](app/) displays.

---

## The analysis in brief

The data are a 2019 survey of 381 foreign-born adults in the six-county Denver
metropolitan area. Two outcomes are modelled in parallel with ordinary least
squares:

- **Subjective well-being (SWB)**, the mean of six items.
- **Neighborhood social connectedness (NSC)**, the mean of four items.

Each outcome is regressed on fourteen neighborhood built environment (NBE)
measures in four domains (density, location and urban form; transportation
infrastructure; green space; safety and environmental quality), fifteen
individual characteristics and four neighborhood demographic controls. For each
outcome there is a controls-only model, one model per domain and a full model
with all fourteen measures. Every model is estimated on the same 304
respondents: those who were geocoded, answered both outcome scales and are
complete on every control and every built environment measure. The two
outcomes are treated as parallel; neither is a predictor of the other.

[`scripts/model_specification.R`](scripts/model_specification.R) holds the
specification: outcomes, domains, controls, variants and the printed label of
every term.

---

## Quick start

```bash
git clone https://github.com/pdez90/Wellbeing_Denver_immigrants.git
cd Wellbeing_Denver_immigrants

# install the package versions recorded for the project
Rscript -e 'install.packages("renv"); renv::restore()'

# place the data folder (see DATA_MANIFEST.md) next to scripts/, then:
cd scripts
Rscript run_all.R --analysis     # models, tables and figures (scripts 08-15)
Rscript run_all.R                # everything, including data preparation (01-07)
```

Expected layout:

```
Wellbeing_Denver_immigrants/
├── renv.lock
├── scripts/
│   ├── 00_config.R
│   ├── 01_geocode_acs.R
│   ├── ...
│   └── run_all.R
├── app/              <- the interactive explorer and its aggregate inputs
└── data/             <- all raw inputs AND all outputs (not in this repository)
    ├── swb_data.csv
    ├── DRCOG_2020_Landcover/
    └── ...
```

`00_config.R` locates the data folder by looking for `swb_data.csv` in
`../data`, `data/`, `..` and `.`, in that order. To point elsewhere, set the
`WELLBEING_DIR` environment variable:

```bash
WELLBEING_DIR=/path/to/data Rscript run_all.R --analysis
```

Scripts are run from the `scripts/` folder, each in its own R session, and each
reads its inputs from disk.

---

## The scripts

### Data preparation

Scripts 01 to 07 form a chain: each reads the previous script's output and adds
columns to the respondent file. They assemble a wider set of neighborhood
measures than the reported models use.

| Script | What it does | Writes |
|---|---|---|
| `00_config.R` | Paths, coordinate reference system, buffer radii, seed, shared helpers. Sourced by every script. | — |
| `01_geocode_acs.R` | Attaches census tract and block group to each geocoded residence; merges 2015–2019 ACS estimates. | `respondents_with_acs.csv` |
| `02_enviro_zoning_walkability_landcover.R` | Colorado EnviroScreen, zoning, EPA Smart Location Database, National Walkability Index, HUD Jobs Proximity; DRCOG land cover within 400, 800 and 1,600 m. | `respondents_with_acs_enviro_zoning_sld_walkability_jobs_landcover.csv` |
| `03_tree_parks.R` | Tree Equity Score; distance to the nearest park and park acreage within a half mile. | `respondents_with_all_built_environment_tree_parks.csv` |
| `04_transport_connectivity_crash.R` | Street connectivity; sidewalk, bicycle-facility and active-corridor density; crash density; distance to the nearest regional urban center. | `respondents_with_full_transport_connectivity_crash_urban_density.csv` |
| `05_ht_poi_stoz_diversity.R` | H+T Affordability Index, point-of-interest measures, short-trip opportunity zones, racial-ethnic diversity. | `respondents_with_transport_ht_segpoi_stoz_diversity.csv` |
| `06_additional_measures.R` | Percent non-Hispanic white and multifamily housing share from the ACS; short names for the EnviroScreen PM2.5, ozone and Superfund-proximity measures. | `respondents_with_additional_measures.csv` |
| `07_rail_and_2020_geography.R` | Rail stations within 400, 800 and 1,600 m and distance to the nearest station; joins the sources published on 2020 census geography to the 2020 block group containing each residence. | `respondents_analysis.csv` |

### Models, tables and figures

| Script | What it does | Writes |
|---|---|---|
| `model_specification.R` | The specification (sourced, not run). | — |
| `analysis_frame.R` | Builds the analysis frame: scale scores, indicators, the common sample, standardization (sourced, not run). | — |
| `08_models.R` | Controls-only, domain and full models for both outcomes; the specification variants; variance inflation factors; sample counts, reliability and power. | `results_coefficients.csv`, `results_model_fit.csv`, `results_vif.csv`, `results_summary.csv`, `results_domain_pca.csv`, `results_models.rds` |
| `09_robustness.R` | Buffer radius (400 and 1,600 m), cluster-robust and Conley spatial standard errors, robust MM-estimator, nonparametric bootstrap. | `results_buffer_sensitivity.csv`, `results_standard_errors.csv`, `results_robust_mm.csv`, `results_bootstrap.csv` |
| `10_tables_figures.R` | Formats the model tables and draws the coefficient plot. | `results_tables/Table3_main_models.csv`, `results_tables/TableS3…S14_*.csv`, `figures/Figure3_coefficients.png/.pdf` |
| `11_minimum_items.R` | Re-estimates the models with scale scores that require at least half of the items. | `results_tables/TableS15_minimum_items.csv` |
| `12_descriptives_supplement.R` | Sample characteristics, the variable table, neighborhood descriptives and the correlation figure; assembles Tables S1–S15 and Figure S1 into one Word document. | `results_tables/Table2_sample_characteristics.csv`, `TableS1_variable_table.csv`, `TableS2_neighborhood_descriptives.csv`, `figures/FigureS1_nbe_correlations.png/.pdf`, `results_tables/Supplementary_Information.docx` |
| `13_item_and_distance_checks.R` | The NSC model with a three-item score and with the fourth item alone; distance to the nearest urban center in kilometres and in bands. | `results_nsc_item_check*.csv`, `results_urban_center_*.csv`, `results_extra_checks.txt` |
| `14_region_of_origin.R` | Respondents' region of birth, set beside the foreign-born population of the six counties (ACS table B05006). | `results_region_of_origin.csv`, `results_region_of_origin_notes.csv`, `results_region_of_origin.txt` |
| `15_respondent_map.R` | Map of the analytic sample as counts per census tract, with the regional urban centers outlined. | `figures/Figure2_respondents_by_tract.png/.pdf` |
| `run_all.R` | Runs the scripts in order, each in a fresh R session. | `sessionInfo.txt` |
| `check_reproduction.R` | Compares a re-run with the tables shipped in `app/data`. | printed report |

Run order matters in two places: 10 must run before 11, and 11 before 12.
`run_all.R` follows the order above.

---

## Where each table and figure comes from

| In the paper | Content | Script |
|---|---|---|
| Table 1 | Variables and data sources | 12 (drawn from Table S1) |
| Table 2 | Sample characteristics | 12 |
| Table 3 | Full models, both outcomes | 08, 10 |
| Figure 2 | Respondents per census tract | 15 |
| Figure 3 | Built environment coefficients, both outcomes | 08, 10 |
| Tables S1–S2, Figure S1 | Variable definitions, neighborhood descriptives, correlations | 12 |
| Tables S3–S6 | Controls-only, domain and full models with every coefficient | 08, 10 |
| Tables S7–S9 | Specification variants; single belonging item as the outcome | 08, 10 |
| Table S10 | Variance inflation factors | 08, 10 |
| Tables S11–S14 | Buffer radius, standard errors, MM-estimator, bootstrap | 09, 10 |
| Table S15 | Minimum number of answered scale items | 11 |
| Table S16 | Region of origin | 14 |
| Table S17 | NSC without the fourth item | 13 |
| Table S18 | Distance to the nearest urban center in bands | 13 |

Figure 1, the conceptual framework, is a drawing and is not produced by code.

---

## Analytic notes

**One sample.** Every model uses the same 304 respondents, so coefficients are
comparable across models and outcomes. The specification variants use
measures that are observed for all 304; the single-item belonging check uses
the 303 who answered that item.

**Standardization.** Outcomes, continuous built environment measures and
neighborhood controls are standardized within the analytic sample, after the
sample is fixed. The rail-station indicator is entered as 0/1. Individual
characteristics are entered in their survey units.

**Scale scores.** Each scale score is the mean of the items a respondent
answered. `11_minimum_items.R` repeats the analysis requiring at least half of
the items.

**Buffers and distances.** Buffer measures are computed within 400 m, 800 m and
1,600 m of each residence; the models use 800 m and `09_robustness.R` swaps in
the other two radii. Park acreage is measured within a half mile. All buffer
and distance computations use NAD83 / UTM zone 13N (EPSG:26913), in metres.

**2020 census geography.** Colorado EnviroScreen is published on 2020 block
groups, while the respondent file carries 2010-vintage identifiers.
`07_rail_and_2020_geography.R` therefore joins each residence to the 2020
block group it falls in.

**Standard errors.** `09_robustness.R` computes cluster-robust (HC1) standard
errors by census tract and block group with `sandwich::vcovCL`, and Conley
spatial standard errors with a Bartlett kernel over great-circle distances
between residences at 1, 2 and 5 km, implemented directly in the script.

**Random seed.** The MM-estimator's starting values and the 2,000 bootstrap
resamples draw from `WB_SEED` in `00_config.R`.

**Respondent locations are never published.** No script writes a respondent
row, a coordinate or an identifier to a table or figure intended for
publication. Maps show respondents only as counts per census tract in four
classes, with one and two pooled into the lowest class. `01_geocode_acs.R`
writes a point map for checking the geocoding; it stays in the data folder.

---

## Checking a re-run

After `Rscript run_all.R --analysis`:

```bash
Rscript check_reproduction.R
```

compares every table in `app/data` with the same table in the data folder and
reports any difference.

---

## Interactive explorer

[`app/`](app/) is a Shiny application that displays the models, the
specification variants, the robustness checks, the descriptive tables and the
tract map. It reads only the aggregate files in `app/data` and `app/www`; see
[`app/README.md`](app/README.md).

---

## Requirements

R 4.3 or later. Package versions are recorded in `renv.lock` (written under
R 4.5.0); `renv::restore()` installs them. `run_all.R` writes `sessionInfo.txt` to the
data folder after each run.

Data preparation (01–07): `tidyverse`, `janitor`, `sf`, `terra`, `tigris`,
`tidycensus`, `foreign`, `haven`.
Models, tables and figures (08–15): `dplyr`, `tidyr`, `readr`, `psych`, `car`,
`broom`, `MASS`, `sandwich`, `flextable`, `officer`, `ggplot2`, `sf`,
`tigris`, `tidycensus`.
Explorer: `shiny`, `DT`, `dplyr`, `readr`, `ggplot2`, `sf`, and `leaflet` for
the interactive map.

**Scripts 01, 06 and 14 use the Census API** and need a free key from
<https://api.census.gov/data/key_signup.html>:

```r
tidycensus::census_api_key("YOUR_KEY", install = TRUE)
```

Restart R afterwards. Script 14 skips its ACS comparison if no key is found.

**Script 02 is the long-running step.** It extracts land cover from a 6.6 GB
raster for three buffer radii around each residence.

---

## License

Code is released under the MIT License (see [`LICENSE`](LICENSE)). If you use
it, please cite the paper.
