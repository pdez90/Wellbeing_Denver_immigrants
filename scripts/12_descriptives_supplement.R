# =============================================================================
# 12_descriptives_supplement.R
# Sample description, variable documentation and assembly of the supplement's
# tables into one Word document.
#
#   INPUT : analysis_frame.R (analysis frame), results_summary.csv (08_models.R),
#           results_tables/results_model_tables.rds (10_tables_figures.R),
#           results_tables/results_min_items_table.rds (11_minimum_items.R)
#   OUTPUT: results_tables/Table2_sample_characteristics.csv      main text, Table 2
#           results_tables/TableS1_variable_table.csv             supplement, Table S1
#           results_tables/TableS2_neighborhood_descriptives.csv  supplement, Table S2
#           figures/FigureS1_nbe_correlations.png / .pdf          supplement, Figure S1
#           results_tables/Supplementary_Information.docx         Tables S1-S15 and Figure S1
#
# Table S1/S2 and Figure S1 cover exactly the variables of the reported models (at 800 m;
# the S1 note covers the 400/1,600 m versions used in Table S11).
# Only aggregates are written; no respondent rows, coordinates
# or identifiers leave this script.
# =============================================================================

if (!exists(".wb_config_loaded")) source("00_config.R")
source("analysis_frame.R")          # wb_dat, wb_full, wb_counts, wb_alpha, wb_spec
wb_require(c("dplyr", "readr", "flextable", "officer", "ggplot2"))

tab_dir <- file.path(out_dir, "results_tables"); dir.create(tab_dir, showWarnings = FALSE)
fig_dir <- file.path(out_dir, "figures");   dir.create(fig_dir, showWarnings = FALSE)
sm  <- readr::read_csv(file.path(out_dir, "results_summary.csv"), show_col_types = FALSE)
getq <- function(q) sm$value[sm$quantity == q]
N_A <- nrow(wb_dat); N_ALL <- nrow(wb_full)
if (N_A != getq("n_common_sample")) stop("12: analytic sample differs from the one in results_summary.csv; re-run 08-10 first")

# ---- helpers ----------------------------------------------------------------
NWD <- function(n) if (n >= 1 && n <= 12) c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten", "eleven", "twelve")[n] else as.character(n)
dig <- function(x) { s <- stats::sd(x, na.rm = TRUE); if (!is.finite(s) || s == 0) return(2)
  if (s >= 100) 0 else if (s >= 10) 1 else if (s >= 0.1) 2 else 3 }
f <- function(v, d) formatC(v, format = "f", digits = d, big.mark = ",")
msd <- function(x, d = dig(x)) if (all(is.na(x))) "" else sprintf("%s (%s)", f(mean(x, na.rm = TRUE), d), f(stats::sd(x, na.rm = TRUE), d))
r1 <- function(v) floor(v * 10 + 0.5) / 10   # conventional rounding (6.25 -> 6.3), not R's round-half-to-even
npct <- function(x, cond) { ok <- !is.na(x); sprintf("%d (%.1f%%)", sum(cond[ok]), r1(100 * mean(cond[ok]))) }
nobs_ <- function(x) as.character(sum(!is.na(x)))
row_ <- function(label, a, all, n_all) data.frame(Characteristic = label, A = a, ALL = all, N = n_all)
hdr_ <- function(label) row_(label, "", "", "")
A <- wb_dat; ALL <- wb_full

# ---- 1. Table 2: sample characteristics ------------------------------------
cont <- function(label, v) row_(label, msd(A[[v]]), msd(ALL[[v]]), nobs_(ALL[[v]]))
cats <- function(label, v, codes) {
  out <- list(row_(label, "", "", nobs_(to_num(ALL[[v]]))))
  # a name may list several codes ("1|3|5") that are reported together
  for (k in names(codes)) { kk <- as.numeric(strsplit(k, "|", fixed = TRUE)[[1]])
    out[[length(out) + 1]] <- row_(paste0("    ", codes[[k]]),
      npct(to_num(A[[v]]), to_num(A[[v]]) %in% kk), npct(to_num(ALL[[v]]), to_num(ALL[[v]]) %in% kk), "") }
  dplyr::bind_rows(out)
}
ordn <- function(label, v) { r <- range(to_num(ALL[[v]]), na.rm = TRUE)
  row_(sprintf("%s (code %d-%d), mean (SD)", label, r[1], r[2]), msd(to_num(A[[v]]), 2), msd(to_num(ALL[[v]]), 2), nobs_(to_num(ALL[[v]]))) }

item_lab <- c(sat_stand_liv = "Satisfied with standard of living", sat_health = "Satisfied with health",
  sat_life_achieve = "Satisfied with what one is achieving in life", feel_safe = "Feels safe",
  feel_accepted = "Feels accepted in the community", feel_conf_finance = "Confident about future financial security",
  hood_belong = "Feels a sense of belonging to the neighborhood", hood_trust_people = "Trusts people in the neighborhood",
  hood_borrow = "Borrows or exchanges favors with neighbors", hood_contacts = "Has frequent contact with neighbors of a different race or ethnicity")

t1 <- list(
  hdr_("A. Outcomes (1-5 scales), mean (SD)"),
  cont(sprintf("Subjective well-being, %s-item mean (alpha = %.2f in the analytic sample)", NWD(length(swb_items)), wb_alpha[["swb"]]), "swb_index"),
  dplyr::bind_rows(lapply(names(item_lab)[1:6], function(v) cont(paste0("    ", item_lab[[v]]), v))),
  cont(sprintf("Neighborhood social connectedness, %s-item mean (alpha = %.2f in the analytic sample)", NWD(length(nsc_items)), wb_alpha[["nsc"]]), "nsc_index"),
  dplyr::bind_rows(lapply(names(item_lab)[7:10], function(v) cont(paste0("    ", item_lab[[v]]), v))),
  hdr_("B. Individual characteristics"),
  cont("Age in 2019 (years), mean (SD)", "age"),
  cont("Number of children, mean (SD)", "children"),
  row_("Female, n (%)", npct(to_num(A$gender), to_num(A$gender) == 1), npct(to_num(ALL$gender), to_num(ALL$gender) == 1), nobs_(to_num(ALL$gender))),
  cats("Marital status, n (%)", "marital", c(`0` = "Single, never married", `1` = "Married", `2` = "Separated", `3` = "Divorced", `4` = "Widowed")),
  row_("Hispanic, n (%)", npct(to_num(A$hispanic), to_num(A$hispanic) == 0), npct(to_num(ALL$hispanic), to_num(ALL$hispanic) == 0), nobs_(to_num(ALL$hispanic))),
  # Pacific Islander/Filipino/Hawaiian (code 1) and Native American (code 3) have
  # 1 and 3 respondents in the analytic sample and are reported with Other (5)
  cats("Race, n (%)", "race", c(`0` = "African American", `2` = "Asian", `4` = "White",
                                `1|3|5` = "Other (including Native American and Pacific Islander, Filipino or Hawaiian)")),
  cats("Immigration status, n (%)", "imm_status", c(`0` = "Naturalized citizen", `1` = "Lawful permanent resident (green card)",
       `2` = "No official status (undocumented)", `3` = "DACA", `4` = "Student visa", `5` = "Refugee", `6` = "Asylee", `7` = "Work visa")),
  ordn("Household income band", "income_hh"),
  ordn("Education level", "edu_level"),
  ordn("English-speaking proficiency", "engl_speak"),
  ordn("Time lived in the Denver metro area, band", "time_live_denver"),
  ordn("Time lived in the current neighborhood, band", "time_live_hood"),
  hdr_("C. Neighborhood demographic controls, mean (SD)"),
  dplyr::bind_rows(lapply(WB_CONTROL_VARS, function(v) cont(wb_label(v), v))),
  hdr_("D. Neighborhood built environment measures in the main models, mean (SD)")
)
for (d in names(WB_DOMAIN_VARS)) {
  t1[[length(t1) + 1]] <- hdr_(paste0("  ", WB_DOMAIN_LABELS[[d]]))
  for (v in WB_DOMAIN_VARS[[d]]) {
    t1[[length(t1) + 1]] <- if (v %in% WB_BINARY)
      row_(paste0("    ", wb_label(v), ", n (%)"), npct(A[[v]], A[[v]] == 1), npct(ALL[[v]], ALL[[v]] == 1), nobs_(ALL[[v]]))
    else cont(paste0("    ", wb_label(v)), v)
  }
}
T1 <- dplyr::bind_rows(t1)
names(T1) <- c("Characteristic", sprintf("Analytic sample (n = %d)", N_A),
               sprintf("All survey respondents (n = %d)", N_ALL), sprintf("Respondents with data (of %d)", N_ALL))
readr::write_csv(T1, file.path(tab_dir, "Table2_sample_characteristics.csv"))
T1_NOTE <- paste0(
  sprintf("Of %d respondents, %d were geocoded, %d of those answered both outcome scales, and %d were complete on every control and built environment measure (the analytic sample). ",
          wb_counts[["surveyed"]], wb_counts[["geocoded"]], wb_counts[["geo_both"]], wb_counts[["analytic"]]),
  "Scale scores average the items a respondent answered. Percentages use respondents with data on the item. Household income, education, ",
  "English proficiency and the two residence-duration bands are ordinal survey codes and enter the models as scores. ",
  "Built environment measures are in the units of Table S1; neighborhood measures for 'all survey respondents' cover geocoded respondents only. ",
  "In the models, race enters as an indicator for White, Hispanic origin as an indicator, marital status as married and previously married (separated, divorced or widowed) against never married, ",
  "and immigration status as lawful permanent resident, undocumented, and DACA/visa/refugee/asylee against naturalized citizens.")

# ---- 2. Table S1: variable table --------------------------------------------
# metadata: definition | unit | geography | vintage | source
M <- function(...) c(...)
META <- list(
  swb_index = M(paste0("Mean of the answered items among ", NWD(length(swb_items)), " (no minimum): satisfaction with standard of living, health and life achievements; feeling safe; feeling accepted in the community; confidence in future financial security"), "1-5 scale", "Respondent", "2019", "Survey; items adapted from the Personal Wellbeing Index"),
  nsc_index = M(paste0("Mean of the answered items among ", NWD(length(nsc_items)), " (no minimum): belonging in the neighborhood, trust in neighbors, exchanging favors with neighbors, frequent contact with neighbors of a different race or ethnicity"), "1-5 scale", "Respondent", "2019", "Survey"),
  belong1   = M("Single item: 'I feel like I belong in this neighborhood' (first NSC item)", "1-5 scale", "Respondent", "2019", "Survey"),
  age = M("Survey year (2019) minus year of birth", "years", "Respondent", "2019", "Survey"),
  children = M("Number of children (six or more recorded as six)", "count", "Respondent", "2019", "Survey"),
  income_hh = M("Household income band", "ordinal code", "Respondent", "2019", "Survey"),
  edu_level = M("Highest level of education", "ordinal code", "Respondent", "2019", "Survey"),
  engl_speak = M("Self-rated English-speaking proficiency", "ordinal code", "Respondent", "2019", "Survey"),
  time_live_denver = M("Time lived in the Denver metropolitan area", "ordinal band", "Respondent", "2019", "Survey"),
  time_live_hood = M("Time lived in the current neighborhood", "ordinal band", "Respondent", "2019", "Survey"),
  ind_female = M("Gender: female", "0/1", "Respondent", "2019", "Survey"),
  ind_married = M("Married (reference: never married)", "0/1", "Respondent", "2019", "Survey"),
  ind_prev_married = M("Separated, divorced or widowed (reference: never married)", "0/1", "Respondent", "2019", "Survey"),
  ind_hispanic = M("Hispanic or Latino origin", "0/1", "Respondent", "2019", "Survey"),
  ind_race_white = M("Race: White (reference: all other races)", "0/1", "Respondent", "2019", "Survey"),
  ind_lpr = M("Lawful permanent resident (reference: naturalized citizen)", "0/1", "Respondent", "2019", "Survey"),
  ind_undocumented = M("No official immigration status (reference: naturalized citizen)", "0/1", "Respondent", "2019", "Survey"),
  ind_imm_other = M("DACA, student or work visa, refugee or asylee (reference: naturalized citizen)", "0/1", "Respondent", "2019", "Survey"),
  pct_poverty = M("Share of residents with an income-to-poverty ratio below 1.00 (ACS table C17002)", "%", "Block group", "2015-2019", "American Community Survey 5-year estimates"),
  pct_non_native = M("Share of residents born outside the United States (ACS table B05012); not published below tract level", "%", "Tract", "2015-2019", "American Community Survey 5-year estimates"),
  neighborhood_ses_index = M("Mean of standardized median household income, median rent and median home value", "index", "Block group", "2015-2019", "American Community Survey 5-year estimates"),
  pct_nh_white = M("Non-Hispanic white residents as a share of the total population (ACS table B03002)", "%", "Block group", "2015-2019", "American Community Survey 5-year estimates"),
  div_total_diversity_resi = M("Probability that two residents drawn at random differ in race or ethnicity", "index, 0-1", "Tract", "2020 Census", "Xu et al. (2024), doi:10.1038/s41597-024-03490-y"),
  pop_density = M("Residents divided by block-group land area", "persons/sq km", "Block group", "2015-2019", "American Community Survey 5-year estimates"),
  pct_multifamily = M("Housing units in structures of two or more units as a share of all units (ACS table B25024)", "% of units", "Block group", "2015-2019", "American Community Survey 5-year estimates"),
  dist_downtown_km = M("Straight-line distance from the geocoded residence to central Denver (39.7392 N, 104.9903 W)", "km", "Residence", "2019", "Computed from geocoded coordinates"),
  walk_nat_walk_ind = M("EPA National Walkability Index, a block-group composite of street-network, land-use-mix, transit-proximity and employment-mix indicators", "index, 1-20", "Block group", "2021", "U.S. EPA National Walkability Index"),
  urban_center_nearest_dist_m = M("Straight-line distance to the boundary of the nearest regionally designated urban center; 0 for residences inside one", "m", "Residence", "2019", "Denver Regional Council of Governments (DRCOG) urban centers"),
  sidewalk_density_800 = M("Sidewalk centerline length within the 800 m buffer divided by buffer area", "m/sq km", "800 m buffer", "2022", "DRCOG planimetric sidewalk centerlines"),
  bike_facility_density_800 = M("Bicycle facility length within the 800 m buffer divided by buffer area", "m/sq km", "800 m buffer", "2023", "DRCOG bicycle facility inventory"),
  rail_station_800 = M("At least one RTD light-rail or commuter-rail station open by 31 December 2019 within 800 m of the residence", "0/1", "800 m of residence", "Stations open by 2019", "Regional Transportation District (RTD) rail station layer (RTD Open Data); opening dates from the published list of RTD rail stations"),
  rail_station_nearest_km = M("Straight-line distance to the nearest RTD rail station open by 31 December 2019", "km", "Residence", "Stations open by 2019", "RTD rail station layer (RTD Open Data)"),
  park_acres_half_mile = M("Total park area within a half-mile (804.7 m) of the residence", "acres", "Half-mile buffer", "2024", "DRCOG parks and open space"),
  park_nearest_dist_m = M("Straight-line distance from the residence to the nearest park polygon", "m", "Residence", "2024", "DRCOG parks and open space"),
  lc_800m_tree_canopy = M("Share of the 800 m buffer classified as tree canopy", "share of buffer", "800 m buffer", "2020", "DRCOG regional land cover"),
  crash_density_800 = M("All reported crashes within the 800 m buffer divided by buffer area", "crashes/sq km", "800 m buffer", "2019", "DRCOG regional crash records"),
  ped_crash_density_800 = M("Crashes involving a pedestrian within the 800 m buffer divided by buffer area", "crashes/sq km", "800 m buffer", "2019", "DRCOG regional crash records"),
  lc_800m_impervious_surfaces = M("Share of the 800 m buffer classified as impervious surface", "share of buffer", "800 m buffer", "2020", "DRCOG regional land cover"),
  env_pm25 = M("Modelled annual mean fine particulate (PM2.5) concentration; joined to the 2020 block group containing the residence", "micrograms/cu m", "2020 block group", "2022", "Colorado EnviroScreen 2.0"),
  env_npl_proximity = M("Proximity index rising with the number of National Priorities List (Superfund) sites nearby and falling with distance; not a distance. Joined to the 2020 block group containing the residence", "index", "2020 block group", "2022", "Colorado EnviroScreen 2.0")
)
LAB_EXTRA <- c(swb_index = "Subjective well-being (SWB)", nsc_index = "Neighborhood social connectedness (NSC)",
               belong1 = "Single-item neighborhood belonging")
lab <- function(v) if (v %in% names(LAB_EXTRA)) LAB_EXTRA[[v]] else wb_label(v)

main_nbe <- unlist(WB_DOMAIN_VARS)
pca <- readr::read_csv(file.path(out_dir, "results_domain_pca.csv"), show_col_types = FALSE)
rep_vars <- sub("_z$", "", pca$term[pca$representative])
# The supplement documents the variables that enter a reported model: the main
# specification and the sensitivity analyses.
SENS <- c(dist_downtown_km = "Sensitivity: added to the density domain (Tables S7-S8)",
          ped_crash_density_800 = "Sensitivity: replaces crash density (Tables S7-S8)",
          rail_station_nearest_km = "Sensitivity: replaces the 800 m rail indicator (Tables S7-S8)",
          div_total_diversity_resi = "Sensitivity: added to the controls (Tables S7-S8)")
if (!setequal(names(SENS), names(WB_VARIANT_VARS))) stop("12: SENS must cover exactly the variant measures in WB_VARIANT_VARS")
status_of <- function(v) {
  if (v %in% c("swb_index", "nsc_index")) return("Outcome")
  if (v == "belong1") return("Sensitivity outcome (Table S9)")
  if (v %in% c(wb_spec$controls_ind, WB_CONTROL_VARS)) return("Control, all models")
  if (v %in% rep_vars) return("Main models; domain representative in the one-measure-per-domain model")
  if (v %in% main_nbe) return("Main models")
  if (v %in% names(SENS)) return(SENS[[v]])
  stop("12: no status for ", v)
}
n_in <- function(v) sum(!is.na(A[[v]]) & A[[v]] != "")
SECTIONS <- list(
  "Outcomes" = c("swb_index", "nsc_index", "belong1"),
  "Individual characteristics" = wb_spec$controls_ind,
  "Neighborhood demographics" = c(WB_CONTROL_VARS, "div_total_diversity_resi"),
  "Built environment domain 1: Density, location and urban form" = c(WB_DOMAIN_VARS$density_location, "dist_downtown_km"),
  "Built environment domain 2: Transportation infrastructure" = c(WB_DOMAIN_VARS$transport_infra, "rail_station_nearest_km"),
  "Built environment domain 3: Green space" = WB_DOMAIN_VARS$green_space,
  "Built environment domain 4: Safety and environmental quality" = c(WB_DOMAIN_VARS$safety_env, "ped_crash_density_800")
)
# every variable of every reported model is documented exactly once, and nothing else
documented <- unlist(SECTIONS)
must <- unique(c(main_nbe, WB_CONTROL_VARS, names(WB_VARIANT_VARS), wb_spec$controls_ind, "swb_index", "nsc_index", "belong1"))
if (!setequal(must, documented)) stop("12: S1 must document exactly the modelled variables; differs on: ",
                                      paste(union(setdiff(must, documented), setdiff(documented, must)), collapse = ", "))
if (anyDuplicated(documented)) stop("12: documented twice: ", paste(documented[duplicated(documented)], collapse = ", "))
if (length(setdiff(documented, names(META)))) stop("12: no metadata for: ", paste(setdiff(documented, names(META)), collapse = ", "))
s1 <- list()
for (sec in names(SECTIONS)) {
  s1[[length(s1) + 1]] <- data.frame(Variable = sec, Definition = "", Unit = "", Geography = "", Vintage = "", Source = "", N = "", Use = "")
  for (v in SECTIONS[[sec]]) {
    m <- META[[v]]
    s1[[length(s1) + 1]] <- data.frame(Variable = lab(v), Definition = m[1], Unit = m[2], Geography = m[3], Vintage = m[4],
                                       Source = m[5], N = as.character(n_in(v)), Use = status_of(v))
  }
}
TS1 <- dplyr::bind_rows(s1)
names(TS1)[names(TS1) == "N"] <- sprintf("N (of %d)", N_A)
readr::write_csv(TS1, file.path(tab_dir, "TableS1_variable_table.csv"))

# ---- 3. Table S2: neighborhood measures, raw units, analytic sample ---------
num_rows <- list()
for (sec in names(SECTIONS)[-(1:2)]) {
  num_rows[[length(num_rows) + 1]] <- data.frame(Measure = sec, Unit = "", N = "", Mean = "", SD = "", Median = "", Min = "", Max = "", Use = "")
  for (v in SECTIONS[[sec]]) {
    x <- to_num(A[[v]]); d <- dig(x)
    num_rows[[length(num_rows) + 1]] <- data.frame(Measure = lab(v), Unit = META[[v]][2], N = as.character(sum(!is.na(x))),
      Mean = f(mean(x, na.rm = TRUE), d), SD = f(stats::sd(x, na.rm = TRUE), d), Median = f(stats::median(x, na.rm = TRUE), d),
      Min = f(min(x, na.rm = TRUE), d), Max = f(max(x, na.rm = TRUE), d), Use = status_of(v))
  }
}
TS2 <- dplyr::bind_rows(num_rows)
readr::write_csv(TS2, file.path(tab_dir, "TableS2_neighborhood_descriptives.csv"))

# ---- 4. Figure S1: correlations among the neighborhood measures ---------------
cor_vars <- c(main_nbe, "dist_downtown_km", "ped_crash_density_800", "rail_station_nearest_km", WB_CONTROL_VARS, "div_total_diversity_resi")
CM <- stats::cor(as.data.frame(lapply(A[, cor_vars], to_num)), use = "pairwise.complete.obs")
labs_cm <- vapply(cor_vars, function(v) paste0(lab(v), ifelse(v %in% c(main_nbe, WB_CONTROL_VARS), "", " †")), "")
dimnames(CM) <- list(labs_cm, labs_cm)
cm_long <- as.data.frame(as.table(CM)); names(cm_long) <- c("a", "b", "r")
cm_long$a <- factor(cm_long$a, levels = labs_cm); cm_long$b <- factor(cm_long$b, levels = rev(labs_cm))
p <- ggplot2::ggplot(cm_long, ggplot2::aes(a, b, fill = r)) + ggplot2::geom_tile(colour = "white") +
  ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", r)), size = 2.2) +
  ggplot2::scale_fill_gradient2(low = "#2166ac", mid = "white", high = "#b2182b", limits = c(-1, 1), name = "r") +
  ggplot2::labs(x = NULL, y = NULL, caption = sprintf("Pearson correlations, analytic sample (n = %d). † used only in sensitivity analyses.", N_A)) +
  ggplot2::theme_minimal(base_size = 8) + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 60, hjust = 1), panel.grid = ggplot2::element_blank())
ggplot2::ggsave(file.path(fig_dir, "FigureS1_nbe_correlations.png"), p, width = 9, height = 8, dpi = 300, bg = "white")
ggplot2::ggsave(file.path(fig_dir, "FigureS1_nbe_correlations.pdf"), p, width = 9, height = 8,
                device = if (capabilities("cairo")) grDevices::cairo_pdf else "pdf")   # cairo keeps the dagger glyph
high <- which(abs(CM) > .7 & upper.tri(CM), arr.ind = TRUE)
cat("\nPairs with |r| > 0.70:\n")
for (i in seq_len(nrow(high))) cat(sprintf("  %-45s %-45s %.2f\n", rownames(CM)[high[i, 1]], colnames(CM)[high[i, 2]], CM[high[i, 1], high[i, 2]]))

# ---- 5. Documents -------------------------------------------------------------
MODEL_TABLES <- readRDS(file.path(tab_dir, "results_model_tables.rds"))
ids <- vapply(MODEL_TABLES, `[[`, "", "id")
fmt_ft <- function(df, note, size = 8, bold_rows = integer(0)) {
  ft <- flextable::flextable(df) %>% flextable::add_footer_lines(note) %>%
    flextable::font(fontname = "Times New Roman", part = "all") %>% flextable::fontsize(size = size, part = "all") %>%
    flextable::bold(part = "header") %>% flextable::align(j = 1, align = "left", part = "all")
  if (ncol(df) > 1) ft <- flextable::align(ft, j = 2:ncol(df), align = "center", part = "body")
  if (length(bold_rows)) ft <- flextable::bold(ft, i = bold_rows)
  # fit to the page width (portrait or landscape) instead of the natural content width,
  # which runs off the page for the long-text tables
  flextable::set_table_properties(ft, layout = "autofit", width = 1)
}
add_tab <- function(doc, id, title, ft, landscape = FALSE) {
  doc <- officer::body_add_par(doc, sprintf("%s. %s", id, title), style = "heading 2")
  doc <- flextable::body_add_flextable(doc, ft); doc <- officer::body_add_par(doc, "")
  if (landscape) officer::body_end_section_landscape(doc) else officer::body_end_section_portrait(doc)
}
add_model_tab <- function(doc, id) {
  t <- MODEL_TABLES[[match(id, ids)]]
  hdr <- if (id == "Table 3" && ncol(t$df) >= 3) which(t$df[[2]] == "" & t$df[[3]] == "") else integer(0)
  ft <- fmt_ft(t$df, t$note, size = if (ncol(t$df) > 6) 7 else 8, bold_rows = hdr)
  add_tab(doc, t$id, t$title, ft, landscape = ncol(t$df) > 6)
}
add_fig <- function(doc, path, caption, w, h) {
  doc <- officer::body_add_img(doc, path, width = w, height = h)
  officer::body_add_par(doc, caption, style = "Normal")
}
# Table S1 is mostly text: fixed column widths (inches, landscape) and left-aligned prose
s1_widths <- function(ft) {
  ft <- flextable::set_table_properties(ft, layout = "fixed")
  ft <- flextable::width(ft, j = 1:8, width = c(1.3, 2.5, 0.75, 0.8, 0.65, 1.5, 0.45, 1.05))
  flextable::align(ft, j = c(2, 6, 8), align = "left", part = "all")
}
t1_bold <- which(grepl("^[A-D]\\. ", T1$Characteristic))
s1_bold <- which(TS1[[2]] == "")
s2_bold <- which(TS2$Unit == "")

# supplement
mi_file <- file.path(tab_dir, "results_min_items_table.rds")
if (!file.exists(mi_file)) stop("12: run 11_minimum_items.R before 12 (Table S15)")
MI <- readRDS(mi_file)
# Table S15 must have been built against the current main results (11 run after 08)
co_now <- readr::read_csv(file.path(out_dir, "results_coefficients.csv"), show_col_types = FALSE)
fp_now <- co_now[co_now$frame == "main" & co_now$block == "full" & paste(co_now$outcome, co_now$term) %in% names(MI$fingerprint), ]
fp_now <- setNames(round(fp_now$estimate, 10), paste(fp_now$outcome, fp_now$term))
if (is.null(MI$fingerprint) || MI$n_main != N_A || length(fp_now) != length(MI$fingerprint) ||
    max(abs(fp_now[names(MI$fingerprint)] - MI$fingerprint)) > 1e-8)
  stop("12: results_min_items_table.rds is out of date relative to the main models; re-run 11 (after 08-10), then 12")
P <- function(doc, txt, style = "Normal") officer::body_add_par(doc, txt, style = style)
doc <- officer::read_docx()
doc <- P(doc, "Supplementary Information", "heading 1")
doc <- P(doc, "Neighborhood built environments, subjective well-being, and neighborhood social connectedness among immigrants in metro Denver")
doc <- P(doc, sprintf("All models are estimated on one analytic sample of %d respondents, complete on both outcomes, every individual and neighborhood control, and every built environment measure of the main specification. Both outcomes, the built environment measures and the neighborhood demographic controls are standardized within this sample; the rail station indicator and the individual indicators are 0/1, and age, number of children and the ordinal survey bands are in their original units. The single-item belonging check (Table S9) uses the %d of these respondents who answered that item, and the minimum-items check (Table S15) the %d whose scale scores rest on at least half of their items, with outcomes and neighborhood measures re-standardized within that sample. Block groups and tracts for the American Community Survey measures are 2010 boundaries; EnviroScreen measures are assigned from the 2020 block group containing each residence. Section S1 documents the variables; Section S2 reports the controls-only, domain and full models, the specification variants, the single-item belonging outcome and variance inflation factors; Section S3 reports robustness checks, including the minimum-items check.", N_A, getq("n_belong1"), MI$n))
doc <- P(doc, "Abbreviations", "heading 2")
for (a in c("ACS: American Community Survey", "CI: confidence interval",
            "DACA: Deferred Action for Childhood Arrivals", "DRCOG: Denver Regional Council of Governments", "EPA: U.S. Environmental Protection Agency",
            "HC1: heteroskedasticity-consistent covariance estimator with a degrees-of-freedom correction (clustered by tract or block group in Table S12)", "MM: robust regression estimator combining an initial high-breakdown S-estimate with an efficient M-estimate",
            "NBE: neighborhood built environment", "NPL: National Priorities List (Superfund)",
            "NSC: neighborhood social connectedness", "OLS: ordinary least squares", "PM2.5: fine particulate matter", "RTD: Regional Transportation District",
            "SD: standard deviation", "SE: standard error", "SES: socioeconomic status", "SWB: subjective well-being", "VIF: variance inflation factor"))
  doc <- P(doc, a)
doc <- officer::body_end_section_portrait(doc)
doc <- P(doc, "S1. Variables and descriptive statistics", "heading 1")
doc <- add_tab(doc, "Table S1", "Variables, definitions, sources and use in the analysis",
  s1_widths(fmt_ft(TS1, sprintf("N = respondents in the analytic sample (n = %d) with a value. Use: whether the variable enters the main models or only a sensitivity analysis. The 400 m and 1,600 m versions of the buffer measures used in Table S11 are defined as the 800 m versions with the stated radius.", N_A), 7, s1_bold)), landscape = TRUE)
doc <- add_tab(doc, "Table S2", "Neighborhood measures in original units, analytic sample",
  fmt_ft(TS2, sprintf("Analytic sample (n = %d). The models use these measures standardized within this sample (rail indicator 0/1).", N_A), 7, s2_bold), landscape = TRUE)
doc <- P(doc, "Figure S1. Correlations among the neighborhood measures", "heading 2")
doc <- add_fig(doc, file.path(fig_dir, "FigureS1_nbe_correlations.png"), sprintf("Pearson correlations in the analytic sample (n = %d) among the built environment measures and neighborhood demographic controls of the main models, and the measures used only in sensitivity analyses (marked †).", N_A), 6.5, 5.85)
doc <- officer::body_end_section_portrait(doc)
doc <- P(doc, "S2. Model output, specification variants, alternative outcome and variance inflation factors", "heading 1")
for (id in sprintf("Table S%d", 3:10)) doc <- add_model_tab(doc, id)
doc <- P(doc, "S3. Robustness checks", "heading 1")
for (id in sprintf("Table S%d", 11:14)) doc <- add_model_tab(doc, id)
doc <- P(doc, "Minimum number of answered scale items", "heading 2")
doc <- P(doc, MI$method); doc <- P(doc, MI$result)
mi_ft <- fmt_ft(MI$df, MI$note, 8, which(MI$df[[2]] == ""))
mi_ft <- flextable::align(mi_ft, j = 2:ncol(MI$df), align = "center", part = "header")
doc <- add_tab(doc, "Table S15", "Full models with scale scores requiring at least half of their items", mi_ft)
print(doc, target = file.path(tab_dir, "Supplementary_Information.docx"))

cat(sprintf("\nTable 2: %d rows; Table S1: %d rows; Table S2: %d rows\n", nrow(T1), nrow(TS1), nrow(TS2)))
cat("Wrote Table2_sample_characteristics.csv, TableS1_variable_table.csv, TableS2_neighborhood_descriptives.csv,\n      FigureS1_nbe_correlations.png/.pdf, Supplementary_Information.docx\n")
