# =============================================================================
# model_specification.R
# The model specification in one place: two parallel OLS outcomes, four
# neighborhood built environment (NBE) domains, the neighborhood demographic
# controls, the specification variants and the printed label of every term.
#
# Sourced by analysis_frame.R and by scripts 09 and 10; nothing in the analysis
# scripts names a predictor directly, so a change here moves the models, the
# tables and the figures together.
# =============================================================================

# ---- Outcomes ---------------------------------------------------------------
# SWB = subjective well-being, a six-item composite. NSC = neighborhood social
# connectedness, a four-item composite. The single belonging item (q9_7_1) is
# a sensitivity outcome.
WB_OUTCOMES <- c(swb = "swb_z", nsc = "nsc_z")
WB_OUTCOME_LABELS <- c(swb = "Subjective well-being", nsc = "Neighborhood social connectedness",
                       belong1 = "Single-item belonging")

# ---- Neighborhood demographic controls --------------------------------------
# Variant "resdiv" adds residential racial-ethnic diversity to these.
WB_CONTROL_VARS <- c(
  "pct_poverty",             # ACS 2015-2019, block group
  "pct_non_native",          # ACS 2015-2019, tract
  "neighborhood_ses_index",  # composite of income, rent, home value
  "pct_nh_white"             # ACS 2015-2019, block group
)

# ---- NBE domains ------------------------------------------------------------
WB_DOMAIN_VARS <- list(
  # Location is measured as distance to the nearest regional urban center, which
  # speaks to the region's polycentric structure; variant "with_downtown" adds
  # distance to downtown Denver.
  density_location = c("pop_density", "pct_multifamily", "walk_nat_walk_ind",
                       "urban_center_nearest_dist_m"),
  transport_infra  = c("sidewalk_density_800", "bike_facility_density_800",
                       "rail_station_800"),          # 07_rail_and_2020_geography.R
  green_space      = c("park_acres_half_mile", "park_nearest_dist_m",
                       "lc_800m_tree_canopy"),
  safety_env       = c("crash_density_800", "lc_800m_impervious_surfaces",
                       "env_pm25", "env_npl_proximity")
)

WB_DOMAIN_LABELS <- c(
  density_location = "Density, location and urban form",
  transport_infra  = "Transportation infrastructure",
  green_space      = "Green space",
  safety_env       = "Safety and environmental quality"
)

# Binary predictors are entered as 0/1, not standardized.
WB_BINARY <- c("rail_station_800", "rail_station_400", "rail_station_1600")

# Variants of the main specification, each changing one thing:
#   with_downtown  : adds distance to downtown Denver to the density domain
#   ped_crash      : pedestrian crash density instead of all-crash density
#   one_per_domain : one representative measure per domain instead of all
#                    fourteen, as a check on statistical power. The
#                    representative is chosen without reference to the
#                    outcomes: the measure loading most heavily on the first
#                    principal component of its domain.
#   domain_pc      : the first principal component of each domain instead of
#                    its measures (four NBE terms)
#   resdiv         : adds residential racial-ethnic diversity to the controls
#   rail_dist      : distance to the nearest station (km) instead of the
#                    0/1 indicator
#   belong1        : single-item belonging as the NSC outcome
WB_VARIANTS <- c("with_downtown", "ped_crash", "one_per_domain", "domain_pc", "resdiv", "rail_dist", "belong1")

# Single measures used only by variants (they must be observed for the whole
# analytic sample; analysis_frame.R checks)
WB_VARIANT_VARS <- c(dist_downtown_km = "density_location", ped_crash_density_800 = "safety_env",
                     rail_station_nearest_km = "transport_infra", div_total_diversity_resi = "controls")

# Buffer-derived measures that exist at 400 m and 1,600 m as well as 800 m.
WB_BUFFER_VARS <- c(
  sidewalk_density_800        = "sidewalk_density_%d",
  bike_facility_density_800   = "bike_facility_density_%d",
  rail_station_800            = "rail_station_%d",
  lc_800m_tree_canopy         = "lc_%dm_tree_canopy",
  crash_density_800           = "crash_density_%d",
  lc_800m_impervious_surfaces = "lc_%dm_impervious_surfaces"
)

WB_LABELS <- c(
  pop_density                 = "Population density",
  pct_multifamily             = "Multifamily housing share",
  dist_downtown_km            = "Distance to downtown Denver",
  walk_nat_walk_ind           = "EPA National Walkability Index",
  urban_center_nearest_dist_m = "Distance to nearest urban center",
  ped_crash_density_800       = "Pedestrian crash density",
  sidewalk_density_800        = "Sidewalk density",
  bike_facility_density_800   = "Bicycle facility density",
  rail_station_800            = "Rail station within 800 m",
  rail_station_nearest_km     = "Distance to nearest rail station",
  park_acres_half_mile        = "Park acreage within 800 m",
  park_nearest_dist_m         = "Distance to nearest park",
  lc_800m_tree_canopy         = "Tree canopy land cover",
  crash_density_800           = "Crash density",
  lc_800m_impervious_surfaces = "Impervious surface",
  env_pm25                    = "Fine particle pollution (PM2.5)",
  env_npl_proximity           = "Superfund (NPL) site proximity",
  pct_poverty                 = "Percent below poverty",
  pct_non_native              = "Percent foreign-born",
  neighborhood_ses_index      = "Neighborhood SES index",
  pct_nh_white                = "Percent non-Hispanic white",
  div_total_diversity_resi    = "Residential racial-ethnic diversity",
  age = "Age", children = "Number of children", income_hh = "Household income",
  edu_level = "Education", engl_speak = "English proficiency",
  time_live_denver = "Years in Denver metro", time_live_hood = "Years in neighborhood",
  ind_female = "Female", ind_married = "Married",
  ind_prev_married = "Previously married", ind_hispanic = "Hispanic",
  ind_race_white = "Race: White", ind_lpr = "Lawful permanent resident",
  ind_undocumented = "No official status (undocumented)",
  ind_imm_other = "DACA, visa, refugee, or asylee",
  nsc_z = "Neighborhood social connectedness",
  pc_density_location = "Density, location and urban form (first principal component)",
  pc_transport_infra  = "Transportation infrastructure (first principal component)",
  pc_green_space      = "Green space (first principal component)",
  pc_safety_env       = "Safety and environmental quality (first principal component)"
)
wb_label <- function(term) {
  base <- sub("_z$", "", term)
  out <- unname(WB_LABELS[base])
  ifelse(is.na(out), term, out)
}
