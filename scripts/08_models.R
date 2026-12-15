# =============================================================================
# 08_models.R
# Parallel OLS models of subjective well-being (SWB) and neighborhood social
# connectedness (NSC) on the neighborhood built environment (NBE).
#
#   INPUT : respondents_analysis.csv (07_rail_and_2020_geography.R), through
#           analysis_frame.R and model_specification.R
#   OUTPUT: results_coefficients.csv   every coefficient of every model, long
#           results_model_fit.csv      n, R2, adjusted R2, F per model
#           results_vif.csv            VIFs for the full models
#           results_summary.csv        sample counts, reliability, power
#           results_domain_pca.csv     first-principal-component loadings per domain
#                                      (variants one_per_domain and domain_pc)
#           results_models.rds         the lm objects and the analysis frame
#
# DESIGN. For each outcome: a baseline with individual and neighborhood
# demographic controls only; one model per NBE domain (controls + that
# domain); and a full model with all four domains. Every model is estimated on
# the same respondents (complete on both outcomes, all controls and all NBE
# measures), so coefficients are comparable across models and outcomes.
# NSC is never a predictor of SWB: the two outcomes are treated as parallel.
#
# VARIANTS re-estimate the full models with one change each (see
# model_specification.R); 10_tables_figures.R tabulates them next to the main
# results:
#   with_downtown    adds distance to downtown Denver
#   ped_crash        pedestrian crash density instead of all-crash density
#   one_per_domain   one outcome-blind representative measure per domain
#   domain_pc        first principal component of each domain
#   resdiv           adds residential racial-ethnic diversity to the controls
#   rail_dist        distance to the nearest rail station instead of the 800 m flag
#   belong1          the single belonging item as the NSC outcome
#
# POWER. The full models have 33 predictors on 304 respondents. Green's (1991)
# rules of thumb, N >= 50 + 8k for the overall model and N >= 104 + k for
# individual coefficients, and the smallest effect detectable with 80% power
# are written to results_summary.csv for the full and one-per-domain models.
# =============================================================================

if (!exists(".wb_config_loaded")) source("00_config.R")
source("analysis_frame.R")
wb_require(c("dplyr", "readr", "tidyr", "car", "broom"))

fit_lm <- function(outcome, rhs, data) {
  stopifnot(all(c(outcome, rhs) %in% names(data)))
  stats::lm(stats::reformulate(rhs, response = outcome), data = data)
}
controls <- c(wb_spec$controls_ind, wb_spec$controls_nbhd)

# ---- 1. Main models ------------------------------------------------------------
MODELS <- list()
for (oc in names(WB_OUTCOMES)) {
  y <- WB_OUTCOMES[[oc]]
  MODELS[[paste(oc, "controls", sep = ":")]] <- fit_lm(y, controls, wb_dat)
  for (dn in names(wb_spec$domains))
    MODELS[[paste(oc, dn, sep = ":")]] <- fit_lm(y, c(controls, wb_spec$domains[[dn]]), wb_dat)
  MODELS[[paste(oc, "full", sep = ":")]] <- fit_lm(y, c(controls, wb_spec$all_nbe), wb_dat)
}

tidy_all <- function(models, frame_label = "main") {
  dplyr::bind_rows(lapply(names(models), function(nm) {
    m <- models[[nm]]
    parts <- strsplit(nm, ":")[[1]]
    broom::tidy(m, conf.int = TRUE) %>%
      dplyr::mutate(model = nm, outcome = parts[1], block = parts[2], frame = frame_label,
                    n = stats::nobs(m), label = wb_label(term),
                    group = dplyr::case_when(
                      term == "(Intercept)" ~ "intercept",
                      term %in% wb_spec$controls_ind ~ "Individual characteristics",
                      term %in% c(wb_spec$controls_nbhd, wb_spec$variant$resdiv) ~ "Neighborhood demographic controls",
                      term %in% paste0("pc_", names(WB_DOMAIN_LABELS)) ~ unname(WB_DOMAIN_LABELS[sub("^pc_", "", term)]),
                      term %in% unlist(wb_spec$variant[c("with_downtown", "ped_crash", "rail_dist")]) ~
                        unname(WB_DOMAIN_LABELS[WB_VARIANT_VARS[sub("_z$", "", term)]]),
                      TRUE ~ unname(WB_DOMAIN_LABELS[vapply(term, function(t) {
                        w <- names(Filter(function(v) t %in% v, wb_spec$domains)); if (length(w)) w[1] else NA_character_ }, character(1))]))) %>%
      dplyr::select(frame, model, outcome, block, group, term, label, estimate, std.error,
                    statistic, p.value, conf.low, conf.high, n)
  }))
}
fit_all <- function(models, frame_label = "main") {
  dplyr::bind_rows(lapply(names(models), function(nm) {
    s <- summary(models[[nm]]); parts <- strsplit(nm, ":")[[1]]
    data.frame(frame = frame_label, model = nm, outcome = parts[1], block = parts[2],
               n = stats::nobs(models[[nm]]), k = length(stats::coef(models[[nm]])) - 1,
               r2 = s$r.squared, adj_r2 = s$adj.r.squared,
               f = unname(s$fstatistic[1]), f_p = unname(stats::pf(s$fstatistic[1], s$fstatistic[2], s$fstatistic[3], lower.tail = FALSE)))
  }))
}
coefs <- tidy_all(MODELS)
fit   <- fit_all(MODELS)

# ---- 2. Variants ---------------------------------------------------------------
VAR <- list()
sub_frames <- list()
# Domain summaries for one_per_domain and domain_pc. The first principal
# component of each domain's (standardized) measures, computed in the analytic
# sample without reference to either outcome; its sign is set so that the
# representative measure (largest absolute loading) loads positively, and the
# score is standardized like every other continuous predictor.
pca_rows <- list(); reps <- character(0)
for (dn in names(wb_spec$domains)) {
  X  <- as.matrix(wb_dat[, wb_spec$domains[[dn]]])
  pc <- stats::prcomp(X, center = TRUE, scale. = TRUE)
  ld <- pc$rotation[, 1]; rep_i <- which.max(abs(ld))
  sgn <- sign(ld[rep_i]); ld <- ld * sgn
  wb_dat[[paste0("pc_", dn)]] <- as.numeric(scale(pc$x[, 1] * sgn))
  reps[dn] <- names(ld)[rep_i]
  pca_rows[[dn]] <- data.frame(domain = dn, term = names(ld), label = wb_label(names(ld)), loading = unname(ld),
                               var_explained = summary(pc)$importance[2, 1], representative = names(ld) == names(ld)[rep_i])
}
pca_tab <- dplyr::bind_rows(pca_rows)
cat("\nOutcome-blind domain representatives (largest PC1 loading):\n"); print(setNames(wb_label(reps), names(reps)))

# all on the common sample, where every variant measure is observed (checked)
rhs_var <- list(
  with_downtown  = c(controls, wb_spec$all_nbe, wb_spec$variant$with_downtown),
  ped_crash      = c(controls, sub("^crash_density_800_z$", wb_spec$variant$ped_crash, wb_spec$all_nbe)),
  one_per_domain = c(controls, unname(reps)),
  domain_pc      = c(controls, paste0("pc_", names(wb_spec$domains))),
  resdiv         = c(controls, wb_spec$variant$resdiv, wb_spec$all_nbe)
)
if (!"crash_density_800_z" %in% wb_spec$all_nbe) stop("08: ped_crash variant expects crash_density_800 in the main specification")
for (v in names(rhs_var)) {
  miss <- setdiff(rhs_var[[v]], names(wb_dat))
  if (length(miss)) stop("08: variant ", v, " needs ", paste(miss, collapse = ", "))
  if (anyNA(wb_dat[, rhs_var[[v]]])) stop("08: variant ", v, " has missing values in the common sample")
  sub_frames[[v]] <- wb_dat
  for (oc in names(WB_OUTCOMES))
    VAR[[paste(oc, paste0("full_", v), sep = ":")]] <- fit_lm(WB_OUTCOMES[[oc]], rhs_var[[v]], wb_dat)
}
# rail distance in place of the indicator
rhs_rd <- c(controls, setdiff(wb_spec$all_nbe, "rail_station_800"), wb_spec$variant$rail_dist)
if (anyNA(wb_dat[, rhs_rd])) stop("08: variant rail_dist has missing values in the common sample")
for (oc in names(WB_OUTCOMES))
  VAR[[paste(oc, "full_rail_dist", sep = ":")]] <- fit_lm(WB_OUTCOMES[[oc]], rhs_rd, wb_dat)
sub_frames$rail_dist <- wb_dat
# single-item belonging as the NSC outcome (same respondents, same predictors)
d_b1 <- wb_dat[!is.na(wb_dat$belong1_z), ]
sub_frames$belong1 <- d_b1
VAR[["belong1:full_belong1"]] <- fit_lm("belong1_z", c(controls, wb_spec$all_nbe), d_b1)
VAR[["nsc:full_belong1"]]     <- fit_lm("nsc_z",     c(controls, wb_spec$all_nbe), d_b1)  # composite on the same rows

vcoefs <- tidy_all(VAR, "variant")
vfit   <- fit_all(VAR, "variant")

# ---- 3. VIFs for the full models -----------------------------------------------
vif_tab <- dplyr::bind_rows(lapply(c("swb:full", "nsc:full"), function(nm) {
  v <- car::vif(MODELS[[nm]])
  data.frame(model = nm, term = names(v), label = wb_label(names(v)), vif = as.numeric(v))
}))
for (nm in names(VAR)[grepl("with_downtown|ped_crash|rail_dist", names(VAR)) & grepl("^swb:", names(VAR))]) {
  v <- car::vif(VAR[[nm]])
  vif_tab <- dplyr::bind_rows(vif_tab, data.frame(model = nm, term = names(v), label = wb_label(names(v)), vif = as.numeric(v)))
}

# ---- 4. Outcome correlation and descriptives of the frame ----------------------
r_sn <- stats::cor.test(wb_dat$swb_z, wb_dat$nsc_z)
r_b1 <- stats::cor.test(d_b1$nsc_z, d_b1$belong1_z)
summ <- data.frame(
  quantity = c("n_common_sample", "n_surveyed", "n_geocoded", "n_both_outcomes",
               "alpha_swb", "alpha_nsc", "cor_swb_nsc", "cor_swb_nsc_p",
               "cor_nsc_belong1", "n_belong1", "n_with_downtown", "n_resdiv",
               "share_rail_800", "n_rail_400", "n_rail_800", "n_rail_1600",
               "n_geocoded_both_outcomes", "n_geocoded_both_in_enviroscreen",
               "n_geocoded_with_env_idjoin", "n_geocoded_with_env_spatial",
               "df_residual_full", "sd_swb_index", "sd_nsc_index", "mean_swb_index", "mean_nsc_index",
               "alpha_swb_all", "alpha_nsc_all"),
  value = c(nrow(wb_dat), nrow(wb_full), sum(!is.na(wb_full$latitude)),
            wb_counts[["both_outcomes"]],
            wb_alpha[["swb"]], wb_alpha[["nsc"]], unname(r_sn$estimate), r_sn$p.value,
            unname(r_b1$estimate), nrow(d_b1), nrow(sub_frames$with_downtown), nrow(sub_frames$resdiv),
            mean(wb_dat$rail_station_800), sum(wb_dat$rail_station_400), sum(wb_dat$rail_station_800), sum(wb_dat$rail_station_1600),
            wb_counts[["geo_both"]], wb_counts[["geo_both_env"]],
            sum(!is.na(wb_full$latitude) & !is.na(wb_full$env_pm25_idjoin)), sum(!is.na(wb_full$latitude) & !is.na(wb_full$env_pm25)),
            MODELS[["swb:full"]]$df.residual, stats::sd(wb_dat$swb_index), stats::sd(wb_dat$nsc_index),
            mean(wb_dat$swb_index), mean(wb_dat$nsc_index),
            wb_alpha_all[["swb"]], wb_alpha_all[["nsc"]]))

# power: Green (1991) rules of thumb, and the smallest effect (Cohen's f2 for a
# single coefficient) detectable with 80% power at alpha = 0.05, using Cohen's
# noncentrality lambda = f2 * (u + v + 1); G*Power's lambda = f2 * N gives a
# slightly smaller value, also written
min_f2 <- function(df_resid, u = 1, power = .80, alpha = .05, ncp_n = u + df_resid + 1) {
  fcrit <- stats::qf(1 - alpha, u, df_resid)
  stats::uniroot(function(f2) stats::pf(fcrit, u, df_resid, ncp = f2 * ncp_n, lower.tail = FALSE) - power,
                 c(1e-6, 2))$root
}
k_full <- length(stats::coef(MODELS[["swb:full"]])) - 1
k_one  <- length(stats::coef(VAR[["swb:full_one_per_domain"]])) - 1
f2_full <- min_f2(MODELS[["swb:full"]]$df.residual); f2_one <- min_f2(VAR[["swb:full_one_per_domain"]]$df.residual)
summ <- rbind(summ, data.frame(
  quantity = c("n_tracts", "n_blockgroups", "min_f2_full_gpower",
               "k_full", "green_overall_full", "green_individual_full", "min_f2_full",
               "k_one_per_domain", "green_overall_one", "green_individual_one", "min_f2_one"),
  value = c(length(unique(wb_dat$tract_geoid)), length(unique(wb_dat$bg_geoid)),
            min_f2(MODELS[["swb:full"]]$df.residual, ncp_n = nrow(wb_dat)),
            k_full, 50 + 8 * k_full, 104 + k_full, f2_full, k_one, 50 + 8 * k_one, 104 + k_one, f2_one)))
cat(sprintf("\nPower: full model k = %d (Green: N >= %d overall, >= %d per coefficient; N = %d); minimum detectable f2 = %.4f\n",
            k_full, 50 + 8 * k_full, 104 + k_full, nrow(wb_dat), f2_full))
cat(sprintf("       one-per-domain k = %d (N >= %d overall, >= %d per coefficient); minimum detectable f2 = %.4f\n",
            k_one, 50 + 8 * k_one, 104 + k_one, f2_one))

# ---- 5. Write ------------------------------------------------------------------
all_coefs <- dplyr::bind_rows(coefs, vcoefs)
readr::write_csv(all_coefs, file.path(out_dir, "results_coefficients.csv"))
readr::write_csv(dplyr::bind_rows(fit, vfit), file.path(out_dir, "results_model_fit.csv"))
readr::write_csv(vif_tab, file.path(out_dir, "results_vif.csv"))
readr::write_csv(summ, file.path(out_dir, "results_summary.csv"))
readr::write_csv(pca_tab, file.path(out_dir, "results_domain_pca.csv"))
saveRDS(list(models = MODELS, variants = VAR, frame = wb_dat, sub_frames = sub_frames,
             spec = wb_spec, alpha = wb_alpha),
        file.path(out_dir, "results_models.rds"))

# ---- 6. Console summary --------------------------------------------------------
stars <- function(p) ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .1, "+", ""))))
cat("\n== Full models, NBE terms (n =", nrow(wb_dat), ") ==\n")
show <- all_coefs %>% dplyr::filter(frame == "main", block == "full", !group %in% c("intercept", "Individual characteristics")) %>%
  dplyr::mutate(cell = sprintf("%6.3f%-3s (%.3f)", estimate, stars(p.value), std.error)) %>%
  dplyr::select(label, outcome, cell) %>% tidyr::pivot_wider(names_from = outcome, values_from = cell)
print(as.data.frame(show), row.names = FALSE)
cat("\nFit:\n"); print(fit[, c("model", "n", "adj_r2")], row.names = FALSE)
cat(sprintf("\nSWB-NSC correlation r = %.3f (p %s)\n", r_sn$estimate, format.pval(r_sn$p.value, digits = 2)))
cat(sprintf("Max VIF, full models: SWB %.2f, NSC %.2f\n",
            max(vif_tab$vif[vif_tab$model == "swb:full"]), max(vif_tab$vif[vif_tab$model == "nsc:full"])))
cat("\nWrote results_coefficients.csv, results_model_fit.csv, results_vif.csv, results_summary.csv, results_models.rds\n")
