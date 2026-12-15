# Data manifest

Every input the scripts read, which script reads it, and where it comes from.
Place all of these in the `data/` folder (or wherever `WELLBEING_DIR` points),
keeping the subfolder names in the Path column: the scripts build paths from
those names.

The folder is roughly 9 GB, most of it the DRCOG land-cover raster.

Inputs marked **(models)** supply a measure that enters a reported model. The
others are read by the data-preparation scripts, which assemble a wider set of
neighborhood measures than the models use.

## Survey

| Path | Used by | Source |
|---|---|---|
| `swb_data.csv` **(models)** | 01, 13, 14 | 2019 survey of foreign-born adults in the Denver metropolitan area. **Not publicly redistributable: it contains approximate residential coordinates.** Restricted access. |

## Census

| Path | Used by | Source |
|---|---|---|
| *(API)* **(models)** | 01, 06 | American Community Survey 2015–2019 five-year estimates at block group and tract, through `tidycensus`. Needs a free Census API key. |
| *(API)* | 14 | ACS 2015–2019 table B05006 (place of birth of the foreign-born population), six study counties. |
| *(API)* **(models)** | 01, 07, 15 | Tract, block-group and county boundaries through `tigris`, cached locally. Script 07 saves the 2020 block groups of the six counties as `census_bg_2020_six_counties.gpkg`. |

## Neighborhood built environment

| Path | Used by | Source |
|---|---|---|
| `WalkabilityIndex/Natl_WI.gdb` **(models)** | 02 | U.S. EPA National Walkability Index (2021). |
| `Enviroscreen.csv` **(models)** | 02, 07 | Colorado EnviroScreen 2.0, 2020 block groups: fine particle pollution (PM2.5) and proximity to National Priorities List (Superfund) sites. |
| `DRCOG_2020_Landcover/LULC_2020_DRCOG.tif` **(models)** | 02 | Denver Regional Council of Governments (DRCOG) regional land cover, 2020: tree canopy and impervious surface. A 6.6 GB raster; reading it is the slow step. |
| `pros_2024/pros_2024.shp` **(models)** | 03 | DRCOG parks and open space, 2024. |
| `planimetrics_2022_centerline_sidewalks_total/*.shp` **(models)** | 04 | DRCOG planimetric sidewalk centerlines, 2022. |
| `bicycle_facility_inventory/*.shp` **(models)** | 04 | DRCOG bicycle facility inventory, 2023. |
| `urban_centers_2019/*.shp` **(models)** | 04, 15 | DRCOG regional urban centers, 2019. |
| `crash_2019.csv` **(models)** | 04 | DRCOG regional crash records, 2019. A shapefile version exists at `crash_2019/drcog_crash_2019.shp`; the CSV is the one used. |
| `rtd_rail_stations/rtd_rail_stations.csv` **(models)** | 07 | Regional Transportation District (RTD) light-rail and commuter-rail stations with their opening dates. Columns `station`, `lon`, `lat`, `opened`. |
| `diversity_CO.csv` **(models, one specification variant)** | 05 | Residential racial-ethnic diversity by census tract. Xu, W., Wang, Z., Attia, N., Attia, Y., Zhang, Y., & Zong, H. (2024). An experienced racial-ethnic diversity dataset in the United States using human mobility data. *Scientific Data*, 11, 638. doi:10.1038/s41597-024-03490-y. |
| `Zoning/ALL_DenverMSA_10.3.23.shp` | 02 | Harmonized Denver MSA parcel zoning, October 2023. |
| `SmartLocationDatabaseV3/SmartLocationDatabase.gdb` | 02 | U.S. EPA Smart Location Database, version 3. |
| `Jobs_Proximity_Index_*.csv` | 02, 07 | U.S. Department of Housing and Urban Development Jobs Proximity Index. Matched by filename prefix; keep one file. |
| `co_shp/co_tes.shp` | 03, 07 | American Forests Tree Equity Score, Colorado. |
| `ICPSR_38580/DS0003/38580-0003-Data.rda` | 04, 07 | National Neighborhood Data Archive street connectivity by census tract, 2020 (ICPSR 38580). Densities are per square mile. |
| `active_transportation_corridors/*.shp` | 04 | DRCOG active transportation corridors. |
| `pedestrian_focus_areas/*.shp` | 04 | DRCOG pedestrian focus areas. |
| `short_trip_opportunity_zones/*.shp` | 05 | DRCOG short-trip opportunity zones. Only the geometry is used. |
| `htaindex2019_data_blkgrps_08.csv` | 05 | Center for Neighborhood Technology Housing + Transportation Affordability Index, 2019, Colorado block groups. |
| `seg_poi.csv` | 05 | Experienced income segregation and travel distance by block group. Replication data for Zhou, Y., & Lu, Y. (2025). Varying relationships between experienced income segregation and travel behaviour across neighbourhood social and urban contexts. *Nature Communications*, 16, 11236. doi:10.1038/s41467-025-66585-z. |

The 2015–2019 ACS measures (population density, multifamily housing share and
the four neighborhood demographic controls) come from the Census API rows
above. Distance to downtown Denver, used in one specification variant, is
computed from the geocoded coordinates.

## Geography vintage

Colorado EnviroScreen, the HUD Jobs Proximity Index and the Tree Equity Score
are published on 2020 block groups, and the street-connectivity file on 2020
tracts. The respondent file carries 2010-vintage identifiers from the
2015–2019 ACS. `07_rail_and_2020_geography.R` joins each residence to the 2020
block group that contains it and uses those values.

## Files written by the scripts

Outputs are written into the same folder as the inputs and are regenerated on
each run:

`respondents_with_*.csv`, `respondents_analysis.csv`, `results_*.csv`,
`results_*.txt`, `results_models.rds`, `results_tables/`, `figures/`,
`census_bg_2020_six_counties.gpkg`, `sessionInfo.txt`, and the diagnostic
tables and the checking map of scripts 01 to 05.

`results_region_of_origin_mapping.csv`, written by script 14, lists individual
survey answers. Keep it with the data; do not share it.
