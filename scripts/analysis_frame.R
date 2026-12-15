# =============================================================================
# analysis_frame.R
# Build the analysis frame: outcomes, individual controls, neighborhood
# demographic controls and the four neighborhood built environment (NBE)
# domains, standardized, on one common sample. Sourced by 08_models.R,
# 11_minimum_items.R and 12_descriptives_supplement.R; not run on its own.
#
# Returns (into the calling environment):
#   wb_dat         the analysis frame, one row per respondent in the common sample
#   wb_full        the full frame before the common-sample filter (for counts)
#   wb_spec        list: controls_ind, controls_nbhd, domains (z names), all_nbe
#   wb_alpha       Cronbach's alpha for the two scales in the common sample
#   wb_alpha_all   the same among all respondents
#   wb_counts      respondents at each step from surveyed to analytic
# =============================================================================

if (!exists(".wb_config_loaded")) source("00_config.R")
source("model_specification.R")
wb_require(c("dplyr", "readr", "psych"))

in_file <- file.path(out_dir, "respondents_analysis.csv")
if (!file.exists(in_file)) stop("analysis_frame.R: run 07_rail_and_2020_geography.R first (", in_file, ")")
raw <- readr::read_csv(in_file, show_col_types = FALSE, guess_max = 5000)

to_num <- function(x) suppressWarnings(as.numeric(as.character(x)))
zscore <- function(x) as.numeric(scale(x))

# ---- 1. Survey items -> readable names ---------------------------------------
rename_map <- c(
  year_born = "q3_1", gender = "q3_2", marital = "x2", children = "q3_4",
  hispanic = "q3_5", race = "q3_6", imm_status = "q3_7", income_hh = "q3_10",
  engl_speak = "q3_11_1", edu_level = "q3_14",
  time_live_denver = "q5_9", time_live_hood = "q5_10",
  sat_stand_liv = "q8_1_1", sat_health = "q8_1_2", sat_life_achieve = "q8_1_3",
  feel_safe = "q8_1_4", feel_accepted = "q8_1_5", feel_conf_finance = "q8_1_6",
  hood_belong = "q9_7_1", hood_trust_people = "q9_7_2",
  hood_borrow = "q9_7_3", hood_contacts = "q9_7_4"
)
for (nm in names(rename_map)) {
  old <- rename_map[[nm]]
  if (old %in% names(raw) && !nm %in% names(raw)) names(raw)[names(raw) == old] <- nm
}

# ---- 2. Outcomes -------------------------------------------------------------
swb_items <- c("sat_stand_liv", "sat_health", "sat_life_achieve",
               "feel_safe", "feel_accepted", "feel_conf_finance")
nsc_items <- c("hood_belong", "hood_trust_people", "hood_borrow", "hood_contacts")
dat <- raw %>%
  dplyr::mutate(dplyr::across(dplyr::all_of(c(swb_items, nsc_items)), to_num)) %>%
  dplyr::mutate(
    swb_index  = rowMeans(dplyr::across(dplyr::all_of(swb_items)), na.rm = TRUE),
    nsc_index  = rowMeans(dplyr::across(dplyr::all_of(nsc_items)), na.rm = TRUE),
    swb_index  = ifelse(is.nan(swb_index), NA_real_, swb_index),
    nsc_index  = ifelse(is.nan(nsc_index), NA_real_, nsc_index),
    belong1    = hood_belong,
    age        = survey_year - to_num(year_born)
  )
wb_alpha <- c(
  swb = unname(psych::alpha(dat[, swb_items], warnings = FALSE)$total$raw_alpha),
  nsc = unname(psych::alpha(dat[, nsc_items], warnings = FALSE)$total$raw_alpha)
)

# ---- 3. Individual controls (indicators) -------------------------------------
dat <- dat %>%
  dplyr::mutate(
    ind_female       = as.numeric(to_num(gender)     == 1),
    ind_married      = as.numeric(to_num(marital)    == 1),
    ind_prev_married = ifelse(is.na(to_num(marital)), NA_real_,
                              as.numeric(to_num(marital) %in% c(2, 3, 4))),
    ind_hispanic     = as.numeric(to_num(hispanic)   == 0),
    ind_race_white   = as.numeric(to_num(race)       == 4),
    ind_lpr          = as.numeric(to_num(imm_status) == 1),
    ind_undocumented = as.numeric(to_num(imm_status) == 2),
    ind_imm_other    = ifelse(is.na(to_num(imm_status)), NA_real_,
                              as.numeric(to_num(imm_status) %in% c(3, 4, 5, 6, 7)))
  )
controls_ind <- c("age", "children", "income_hh", "edu_level", "engl_speak",
                  "time_live_denver", "time_live_hood",
                  "ind_female", "ind_married", "ind_prev_married", "ind_hispanic",
                  "ind_race_white", "ind_lpr", "ind_undocumented", "ind_imm_other")

# ---- 4. Neighborhood variables: registry check, numeric, standardized --------
variant_vars <- names(WB_VARIANT_VARS)
buffer_alt <- unlist(lapply(c(400, 1600), function(r) sprintf(WB_BUFFER_VARS, r)))
registered <- unique(c(WB_CONTROL_VARS, unlist(WB_DOMAIN_VARS), variant_vars, buffer_alt))
absent <- setdiff(registered, names(dat))
if (length(absent)) stop("analysis_frame.R: predictors missing from the analysis file: ",
                         paste(absent, collapse = ", "), call. = FALSE)

numeric_vars <- setdiff(registered, WB_BINARY)
dat <- dat %>%
  dplyr::mutate(dplyr::across(dplyr::all_of(c(controls_ind, registered)), to_num))
zn <- function(v) ifelse(v %in% WB_BINARY, v, paste0(v, "_z"))

wb_spec <- list(
  controls_ind  = controls_ind,
  controls_nbhd = zn(WB_CONTROL_VARS),
  domains       = lapply(WB_DOMAIN_VARS, zn),
  variant       = list(with_downtown = zn("dist_downtown_km"),
                       ped_crash     = zn("ped_crash_density_800"),
                       resdiv        = zn("div_total_diversity_resi"),
                       rail_dist     = zn("rail_station_nearest_km"))
)
wb_spec$all_nbe <- unlist(wb_spec$domains, use.names = FALSE)

# ---- 5. Common sample, then standardization ----------------------------------
# One sample for every model: respondents with both outcomes, every control and
# every NBE measure of the main specification. Variant-only measures must be
# observed for the whole common sample (08_models.R stops otherwise), so every
# variant uses the same rows; the single-item check uses the rows that answered it.
# Standardization happens AFTER the sample is fixed, so that "one standard
# deviation" in every coefficient means one SD among the respondents in the
# models, and the 400 m / 1,600 m versions used by 09_robustness.R are on the
# same footing as the 800 m versions. (Any *_z columns already in the file are
# overwritten here on purpose.)
core_raw <- c("swb_index", "nsc_index", controls_ind, WB_CONTROL_VARS, unlist(WB_DOMAIN_VARS))
wb_full <- dat
wb_dat  <- dat[stats::complete.cases(dat[, core_raw]), ]
wb_dat  <- wb_dat %>%
  dplyr::mutate(
    swb_z     = zscore(swb_index),
    nsc_z     = zscore(nsc_index),
    belong1_z = zscore(belong1),
    dplyr::across(dplyr::all_of(numeric_vars), zscore, .names = "{.col}_z")
  )
# Cronbach's alpha in the analytic sample (the one reported); the full-sample
# values are kept for reference
wb_alpha_all <- wb_alpha
wb_alpha <- c(
  swb = unname(psych::alpha(wb_dat[, swb_items], warnings = FALSE)$total$raw_alpha),
  nsc = unname(psych::alpha(wb_dat[, nsc_items], warnings = FALSE)$total$raw_alpha)
)
core <- c("swb_z", "nsc_z", controls_ind, wb_spec$controls_nbhd, wb_spec$all_nbe)

# constant predictors would make a specification silently different from the
# one written down
const <- names(wb_dat[, core])[vapply(wb_dat[, core], function(x) length(unique(x)) < 2, logical(1))]
if (length(const)) stop("analysis_frame.R: constant in the common sample: ", paste(const, collapse = ", "))

wb_counts <- c(
  surveyed       = nrow(dat),
  geocoded       = sum(!is.na(dat$latitude)),
  both_outcomes  = sum(!is.na(dat$swb_index) & !is.na(dat$nsc_index)),
  geo_both       = sum(!is.na(dat$latitude) & !is.na(dat$swb_index) & !is.na(dat$nsc_index)),
  geo_both_env   = sum(!is.na(dat$latitude) & !is.na(dat$swb_index) & !is.na(dat$nsc_index) & !is.na(dat$env_pm25)),
  analytic       = nrow(wb_dat)
)
cat(sprintf("Analysis frame: %d respondents (of %d surveyed; %d geocoded; %d geocoded with both outcomes; %d of those inside EnviroScreen coverage; %d complete on every covariate)\n",
            wb_counts[["analytic"]], wb_counts[["surveyed"]], wb_counts[["geocoded"]], wb_counts[["geo_both"]],
            wb_counts[["geo_both_env"]], wb_counts[["analytic"]]))
cat(sprintf("Cronbach's alpha, analytic sample: SWB %.3f (6 items), NSC %.3f (4 items); all respondents: %.3f, %.3f\n",
            wb_alpha["swb"], wb_alpha["nsc"], wb_alpha_all["swb"], wb_alpha_all["nsc"]))
