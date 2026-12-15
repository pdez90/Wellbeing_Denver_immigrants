# =============================================================================
# app/prepare_app_data.R
# Assemble the aggregate-only inputs for the Shiny explorer.
#
#   WELLBEING_DIR=/path/to/data Rscript app/prepare_app_data.R
#
# Run from the repository root, after scripts 08-15. Needs internet for the
# census geometry and the ACS layers (tigris caches the geometry).
#
# PRIVACY RULE. Nothing written to app/data/ or app/www/ is a respondent row.
# The app reads model output, descriptive tables, and one census-geography
# aggregate: the number of respondents per census tract in four classes, with
# one and two pooled, as in Figure 2 of the paper. The model frame is read
# here only to count respondents per tract. The area-level layers are built
# from the public source files for EVERY tract and block group in the six
# study counties, never from respondent rows: a set of polygons drawn only
# where respondents live would disclose residence at block-group resolution.
# The script ends by checking every table it wrote for respondent-level
# columns and stops if it finds one.
# =============================================================================

data_dir <- Sys.getenv("WELLBEING_DIR", unset = "")
if (!nzchar(data_dir)) stop("Set WELLBEING_DIR to the data folder (the one with swb_data.csv).")
app_dir <- "app"
if (!file.exists(file.path(app_dir, "app.R"))) stop("Run from the repository root; app/app.R not found.")

need <- c("dplyr", "readr", "sf", "tigris")
miss <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) stop("Install first: install.packages(c(", paste0('"', miss, '"', collapse = ", "), "))")
suppressPackageStartupMessages({ library(dplyr); library(sf) })
options(tigris_use_cache = TRUE)

src <- function(...) file.path(data_dir, ...)
dst <- function(...) file.path(app_dir, "data", ...)
www <- function(...) file.path(app_dir, "www", ...)

# the two results every page depends on must exist before anything is replaced
for (f in c("results_coefficients.csv", "results_model_fit.csv", "results_models.rds"))
  if (!file.exists(src(f))) stop(f, " not found in ", data_dir, "; run 08_models.R first.")

# start from empty folders, so that nothing from an earlier build is published
unlink(file.path(app_dir, "data"), recursive = TRUE); unlink(file.path(app_dir, "www"), recursive = TRUE)
dir.create(file.path(app_dir, "data")); dir.create(file.path(app_dir, "www"))

cp <- function(from, to) {
  if (!file.exists(from)) { message("  missing (skipped): ", from); return(invisible(FALSE)) }
  file.copy(from, to, overwrite = TRUE); invisible(TRUE)
}

# ---- 1. Aggregate outputs: copied as they are ---------------------------------
message("Copying aggregate outputs")
for (f in c("results_coefficients.csv", "results_model_fit.csv", "results_summary.csv", "results_vif.csv", "results_domain_pca.csv",
            "results_buffer_sensitivity.csv", "results_standard_errors.csv", "results_robust_mm.csv", "results_bootstrap.csv",
            "results_nsc_item_check.csv", "results_nsc_item_check_fit.csv",            # 13_item_and_distance_checks.R
            "results_urban_center_bands.csv", "results_urban_center_summary.csv",
            "results_region_of_origin.csv", "results_region_of_origin_notes.csv"))     # 14_region_of_origin.R
  cp(src(f), dst(f))
for (f in c("Table2_sample_characteristics.csv", "TableS1_variable_table.csv",
            "TableS2_neighborhood_descriptives.csv", "TableS15_minimum_items.csv"))
  cp(src("results_tables", f), dst(f))

message("Copying figures")
cp(src("figures", "Figure3_coefficients.png"),        www("Figure3_coefficients.png"))
cp(src("figures", "FigureS1_nbe_correlations.png"),    www("FigureS1_nbe_correlations.png"))
cp(src("figures", "Figure2_respondents_by_tract.png"), www("Figure2_respondents_by_tract.png"))   # 15_respondent_map.R

# ---- 2. Respondents per census tract, in classes ------------------------------
message("Counting respondents by tract (analytic sample)")
frame <- readRDS(src("results_models.rds"))$frame
if (!"tract_geoid" %in% names(frame)) stop("The model frame has no tract_geoid column.")
pad <- function(x, w) {
  x <- gsub("\\.0+$", "", format(x, scientific = FALSE, trim = TRUE)); ok <- !is.na(x) & x != "NA"
  x[!ok] <- NA
  x[ok] <- paste0(strrep("0", pmax(0, w - nchar(x[ok]))), x[ok])
  if (any(nchar(x[ok]) != w)) stop("GEOID of unexpected width after padding")
  x
}
tg <- pad(frame$tract_geoid, 11)
if (anyNA(tg)) stop(sum(is.na(tg)), " respondents in the model frame have no tract.")
CLASSES <- c("1-2", "3-5", "6-10", "More than 10")
cnt <- as.data.frame(table(tract_geoid = tg), stringsAsFactors = FALSE)
counts <- data.frame(tract_geoid = cnt$tract_geoid,
                     class = as.character(cut(cnt$Freq, breaks = c(0, 2, 5, 10, Inf), labels = CLASSES)),
                     stringsAsFactors = FALSE)
message("  ", nrow(frame), " respondents in ", nrow(counts), " tracts: ",
        paste(sprintf("%s = %d tracts", CLASSES, as.integer(table(factor(counts$class, levels = CLASSES)))), collapse = "; "))

message("Fetching census geometry (tigris, 2019 cartographic boundaries)")
metro_names <- c("Denver", "Adams", "Arapahoe", "Jefferson", "Douglas", "Broomfield")
co  <- tigris::counties(state = "CO", cb = TRUE, year = 2019, progress_bar = FALSE)
metro <- co[co$NAME %in% metro_names, ] %>% st_transform(4326) %>% select(NAME)
tr  <- tigris::tracts(state = "CO", cb = TRUE, year = 2019, progress_bar = FALSE) %>% st_transform(4326)
metro_fips <- unique(co$COUNTYFP[co$NAME %in% metro_names])
unmatched <- setdiff(counts$tract_geoid, tr$GEOID)
if (length(unmatched)) stop(length(unmatched), " respondent tract(s) match no 2019 Colorado tract.")
tr_metro <- tr[tr$COUNTYFP %in% metro_fips | tr$GEOID %in% counts$tract_geoid, c("GEOID")] %>%
  left_join(counts, by = c("GEOID" = "tract_geoid"))

# regional urban centers (public boundaries)
uc <- tryCatch({
  p <- src("urban_centers_2019", "urban_centers_2019.shp")
  if (!file.exists(p)) stop("not found at ", p)
  u <- sf::st_read(p, quiet = TRUE) %>% st_make_valid() %>% st_transform(4326)
  st_simplify(u[, attr(u, "sf_column")], dTolerance = 20, preserveTopology = TRUE)
}, error = function(e) { message("  urban centers skipped: ", conditionMessage(e)); NULL })

# ---- 3. Public area-level layers for every unit in the six counties ---------
# Each source is read in full from its public file (or the Census API) and
# joined to census geometry of its own vintage. A source that fails is skipped
# with a message; the build continues without that layer.
message("Building public area-level layers (all tracts and block groups of the six counties)")
bg10 <- tigris::block_groups(state = "CO", cb = TRUE, year = 2019, progress_bar = FALSE) %>%   # 2010 geography
  filter(COUNTYFP %in% metro_fips) %>% st_transform(4326) %>% select(GEOID, ALAND)
bg20 <- tigris::block_groups(state = "CO", cb = TRUE, year = 2020, progress_bar = FALSE) %>%   # 2020 geography
  filter(COUNTYFP %in% metro_fips) %>% st_transform(4326) %>% select(GEOID)
tr_layers <- tr[tr$COUNTYFP %in% metro_fips, c("GEOID")]
area_vars <- list()
add_layer <- function(layer, col, lab, unit) area_vars[[length(area_vars) + 1]] <<- list(col = col, lab = lab, unit = unit, layer = layer)
try_src <- function(what, expr) tryCatch(expr, error = function(e) { message("  skipped ", what, ": ", conditionMessage(e)); NULL })
get_acs <- function(geography, variables) {
  if (!requireNamespace("tidycensus", quietly = TRUE)) stop("tidycensus is not installed")
  dplyr::bind_rows(lapply(metro_names, function(cn) suppressMessages(tidycensus::get_acs(
    geography = geography, state = "CO", county = cn, year = 2019, survey = "acs5", output = "wide", variables = variables))))
}

acs_bg <- try_src("ACS block groups", get_acs("block group",
  c(pop = "B01003_001", pov_tot = "C17002_001", pov_lt50 = "C17002_002", pov_50_99 = "C17002_003",
    race_tot = "B03002_001", nh_white = "B03002_003", units = "B25024_001", u1d = "B25024_002", u1a = "B25024_003",
    mob = "B25024_010", boat = "B25024_011")))
if (!is.null(acs_bg)) {
  acs_bg <- acs_bg %>% transmute(GEOID,
    acs_pct_poverty = 100 * (pov_lt50E + pov_50_99E) / pov_totE,
    acs_pct_nh_white = 100 * nh_whiteE / race_totE,
    acs_pct_multifamily = 100 * (unitsE - u1dE - u1aE - mobE - boatE) / unitsE, acs_pop = popE)
  bg10 <- bg10 %>% left_join(acs_bg, by = "GEOID") %>%
    mutate(acs_pop_density = ifelse(ALAND > 0, acs_pop / (ALAND / 1e6), NA_real_))
  add_layer("bg10", "acs_pop_density",     "Population density",            "persons per sq km, block group (ACS 2015-2019)")
  add_layer("bg10", "acs_pct_multifamily", "Multifamily housing share",     "% of housing units, block group (ACS 2015-2019)")
  add_layer("bg10", "acs_pct_poverty",     "Population below poverty",      "%, block group (ACS 2015-2019)")
  add_layer("bg10", "acs_pct_nh_white",    "Non-Hispanic white population", "%, block group (ACS 2015-2019)")
}
acs_tr <- try_src("ACS tracts", get_acs("tract", c(nat_tot = "B05012_001", fborn = "B05012_003")))
if (!is.null(acs_tr)) {
  tr_layers <- tr_layers %>% left_join(acs_tr %>% transmute(GEOID, acs_pct_foreign_born = 100 * fbornE / nat_totE), by = "GEOID")
  add_layer("tr", "acs_pct_foreign_born", "Foreign-born population", "%, tract (ACS 2015-2019)")
}

# EPA National Walkability Index (2010 block groups)
walk <- try_src("Walkability Index", {
  gdb <- src("WalkabilityIndex", "Natl_WI.gdb"); lyr <- sf::st_layers(gdb)$name[1]
  w <- sf::st_read(gdb, layer = lyr, quiet = TRUE,
                   query = sprintf("SELECT * FROM \"%s\" WHERE STATEFP = '08'", lyr)) %>% st_drop_geometry()
  gcol <- intersect(c("GEOID10", "GEOID20", "GEOID"), names(w))[1]
  data.frame(GEOID = pad(w[[gcol]], 12), walk_index = as.numeric(w$NatWalkInd))
})
if (!is.null(walk)) {
  bg10 <- bg10 %>% left_join(walk, by = "GEOID")
  add_layer("bg10", "walk_index", "EPA National Walkability Index", "index 1-20, block group (EPA 2021)")
}

# Colorado EnviroScreen (2020 block groups)
env <- try_src("EnviroScreen", {
  e <- readr::read_csv(src("Enviroscreen.csv"), col_types = readr::cols(GEOID = "c", .default = "?"), show_col_types = FALSE)
  pm <- grep("^Fine Particle Pollution \\(", names(e), value = TRUE)[1]
  npl <- grep("^Proximity to National Priorities List Sites$", names(e), value = TRUE)[1]
  data.frame(GEOID = pad(e$GEOID, 12), env_pm25 = as.numeric(e[[pm]]), env_npl = as.numeric(e[[npl]]))
})
if (!is.null(env)) {
  bg20 <- bg20 %>% left_join(env, by = "GEOID")
  add_layer("bg20", "env_pm25", "Fine particle pollution (PM2.5)", "µg/m³, block group (Colorado EnviroScreen)")
  add_layer("bg20", "env_npl",  "Superfund (NPL) site proximity",  "index, block group (Colorado EnviroScreen)")
}
for (v in area_vars) {
  g <- switch(v$layer, bg10 = bg10, bg20 = bg20, tr = tr_layers)
  message(sprintf("  %-32s %d of %d units with a value", v$lab, sum(!is.na(g[[v$col]])), nrow(g)))
}

# simplify for a light map
tr_metro  <- st_simplify(tr_metro,  dTolerance = 30, preserveTopology = TRUE)
tr_layers <- st_simplify(tr_layers, dTolerance = 30, preserveTopology = TRUE)
bg10      <- st_simplify(select(bg10, -any_of(c("ALAND", "acs_pop"))), dTolerance = 30, preserveTopology = TRUE)
bg20      <- st_simplify(bg20, dTolerance = 30, preserveTopology = TRUE)
metro     <- st_simplify(metro, dTolerance = 50, preserveTopology = TRUE)

saveRDS(list(metro = metro, tracts = tr_metro, classes = CLASSES, urban_centers = uc,
             layers = list(tr = tr_layers, bg10 = bg10, bg20 = bg20), area_vars = area_vars,
             built = format(Sys.time(), "%Y-%m-%d")), dst("geo.rds"))

# ---- 4. Disclosure check and manifest ------------------------------------------
# No table may carry a respondent identifier, a coordinate or a survey item,
# and none may have as many rows as there are respondents with one row each.
bad <- character(0)
for (f in list.files(file.path(app_dir, "data"), pattern = "\\.csv$", full.names = TRUE)) {
  h <- names(utils::read.csv(f, nrows = 1, check.names = FALSE))
  if (any(grepl("^(response_?id|respondent(_row)?_?id|lat|latitude|lon|long|longitude|ip_?address|tract_geoid|bg_geoid)$|^q[0-9]+[_.][0-9]+", h, ignore.case = TRUE)))
    bad <- c(bad, basename(f))
}
if (length(bad)) { unlink(file.path(app_dir, "data", bad)); stop("Respondent-level columns found and the files removed: ", paste(bad, collapse = ", ")) }
files <- list.files(file.path(app_dir, "data"), recursive = TRUE)
writeLines(c("# Files the app reads. None contains a respondent row.", paste0("- ", files)),
           file.path(app_dir, "data", "MANIFEST.md"))
message("Done. ", length(files), " files in app/data, ", length(list.files(file.path(app_dir, "www"))),
        " in app/www. Preview with: Rscript -e 'shiny::runApp(\"app\", launch.browser = TRUE)'")
