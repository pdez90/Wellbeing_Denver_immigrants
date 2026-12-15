# =============================================================================
# run_all.R
# Runs the scripts in order, each in a fresh R session.
#
#   Rscript run_all.R              # everything: data preparation and analysis
#   Rscript run_all.R --analysis   # models, tables and figures only (08-15)
#   Rscript run_all.R --from 07    # start at the script with this number
#
# Run from the scripts/ folder. Set WELLBEING_DIR if the data folder is not
# beside scripts/ (see 00_config.R).
#
# Data preparation (01-07) is slow: most of the time goes to the land-cover
# raster extraction in script 02. It needs the raw inputs listed in
# DATA_MANIFEST.md and a Census API key. The analysis (08-15) takes a few
# minutes and needs only respondents_analysis.csv and swb_data.csv, plus
# internet access for the census boundaries of the map and the ACS table of
# script 14 on their first run.
#
# The run stops at the first script that fails, because later scripts read the
# output of earlier ones; --keep-going continues past failures.
# =============================================================================

args <- commandArgs(trailingOnly = TRUE)

preparation <- c(
  "01_geocode_acs.R",
  "02_enviro_zoning_walkability_landcover.R",
  "03_tree_parks.R",
  "04_transport_connectivity_crash.R",
  "05_ht_poi_stoz_diversity.R",
  "06_additional_measures.R",
  "07_rail_and_2020_geography.R"
)
analysis <- c(
  "08_models.R",
  "09_robustness.R",
  "10_tables_figures.R",
  "11_minimum_items.R",
  "12_descriptives_supplement.R",
  "13_item_and_distance_checks.R",
  "14_region_of_origin.R",
  "15_respondent_map.R"
)

scripts <- if ("--analysis" %in% args) analysis else c(preparation, analysis)
if ("--from" %in% args) {
  from <- args[match("--from", args) + 1]
  if (is.na(from) || !grepl("^[0-9]{2}$", from)) stop("--from needs a two-digit script number, for example --from 07")
  start <- match(from, substr(scripts, 1, 2))
  if (is.na(start)) stop("--from ", from, ": no script with that number in this run")
  scripts <- scripts[start:length(scripts)]
}
keep_going <- "--keep-going" %in% args
if (!all(file.exists(c("00_config.R", scripts)))) stop("Run this from the scripts/ folder.")

rscript <- file.path(R.home("bin"), "Rscript")
status <- setNames(rep(NA_integer_, length(scripts)), scripts)
for (f in scripts) {
  cat("\n", strrep("=", 78), "\n== ", f, "\n", strrep("=", 78), "\n", sep = "")
  t0 <- Sys.time()
  status[[f]] <- system2(rscript, shQuote(f))
  cat(sprintf("== %s %s in %.1f min\n", f, if (status[[f]] == 0) "finished" else "FAILED",
              as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  if (status[[f]] != 0 && !keep_going) {
    cat("\nStopping: ", f, " failed and later scripts depend on its output.\n",
        "Fix it and re-run from there with --from ", substr(f, 1, 2), ".\n", sep = "")
    break
  }
}

cat("\n", strrep("=", 78), "\nSUMMARY\n", strrep("=", 78), "\n", sep = "")
for (f in scripts)
  cat(sprintf("  %-45s %s\n", f, if (is.na(status[[f]])) "not run" else if (status[[f]] == 0) "OK" else "FAILED"))

source("00_config.R")
wb_write_session_info()

if (anyNA(status) || any(status != 0)) quit(status = 1)
