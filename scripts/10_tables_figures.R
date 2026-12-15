# =============================================================================
# 10_tables_figures.R
# The main-text model table and coefficient plot, and the supplementary model
# tables.
#
#   INPUT : results_*.csv (08_models.R, 09_robustness.R)
#   OUTPUT: results_tables/Table3_main_models.csv        compact main-text table (Table 3)
#           results_tables/TableS*_*.csv                 supplement Tables S3-S14
#           results_tables/results_model_tables.rds      the formatted tables, for 12
#           figures/Figure3_coefficients.png / .pdf      SWB vs NSC coefficient plot (Figure 3)
# =============================================================================

if (!exists(".wb_config_loaded")) source("00_config.R")
source("model_specification.R")
wb_require(c("dplyr", "readr", "tidyr", "flextable", "officer"))

tab_dir <- file.path(out_dir, "results_tables"); dir.create(tab_dir, showWarnings = FALSE)
fig_dir <- file.path(out_dir, "figures");   dir.create(fig_dir, showWarnings = FALSE)
# clear the table CSVs of a previous run, so the folder holds only the current
# set (12_descriptives_supplement.R writes Table 2, S1 and S2 itself)
old_csv <- list.files(tab_dir, "^Table(3|S[0-9]+)_.*\\.csv$", full.names = TRUE)
invisible(file.remove(old_csv[!basename(old_csv) %in% c("TableS1_variable_table.csv", "TableS2_neighborhood_descriptives.csv")]))
# Table S15 (from 11_minimum_items.R) depends on the main models; drop its hand-off so 12 stops unless 11 is re-run after 08-10
invisible(file.remove(list.files(tab_dir, "^results_min_items_table\\.rds$", full.names = TRUE)))
co  <- readr::read_csv(file.path(out_dir, "results_coefficients.csv"), show_col_types = FALSE)
fit <- readr::read_csv(file.path(out_dir, "results_model_fit.csv"), show_col_types = FALSE)
vif <- readr::read_csv(file.path(out_dir, "results_vif.csv"), show_col_types = FALSE)
buf <- readr::read_csv(file.path(out_dir, "results_buffer_sensitivity.csv"), show_col_types = FALSE)
ses <- readr::read_csv(file.path(out_dir, "results_standard_errors.csv"), show_col_types = FALSE)
mmt <- readr::read_csv(file.path(out_dir, "results_robust_mm.csv"), show_col_types = FALSE)
bt  <- readr::read_csv(file.path(out_dir, "results_bootstrap.csv"), show_col_types = FALSE)
sm  <- readr::read_csv(file.path(out_dir, "results_summary.csv"), show_col_types = FALSE)
getq <- function(q) sm$value[sm$quantity == q]

stars <- function(p) ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .1, "+", ""))))
NWD <- function(n) if (n >= 1 && n <= 20) c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten", "eleven", "twelve",
  "thirteen", "fourteen", "fifteen", "sixteen", "seventeen", "eighteen", "nineteen", "twenty")[n] else as.character(n)
nz <- function(x) sub("^-(0\\.0+)$", "\\1", x)   # no "-0.000"
cell  <- function(b, se, p) sprintf("%s%s (%.3f)", nz(sprintf("%.3f", b)), stars(p), se)
co$cell <- cell(co$estimate, co$std.error, co$p.value)
NOTE_STARS_NBH <- "+ p < 0.10, * p < 0.05, ** p < 0.01, *** p < 0.001. Coefficients with standard errors in parentheses; built environment measures and neighborhood demographic controls in standard deviation units of the analytic sample, the rail station indicator 0/1; outcomes in standard deviation units."
NOTE_STARS <- "+ p < 0.10, * p < 0.05, ** p < 0.01, *** p < 0.001. Coefficients with standard errors in parentheses. Outcomes, built environment measures and neighborhood demographic controls are in standard deviation units of the analytic sample; the rail station indicator and the individual indicators are 0/1; age (years), number of children and the ordinal survey bands (income, education, English proficiency, years in Denver, years in neighborhood) are in their original units."

# order of terms as they appear in the registry
term_order <- c(unlist(lapply(names(WB_DOMAIN_VARS), function(d) WB_DOMAIN_VARS[[d]])), WB_CONTROL_VARS)
lab_order  <- wb_label(term_order)
ctrl_order <- wb_label(c("age", "children", "income_hh", "edu_level", "engl_speak", "time_live_denver",
                         "time_live_hood", "ind_female", "ind_married", "ind_prev_married", "ind_hispanic",
                         "ind_race_white", "ind_lpr", "ind_undocumented", "ind_imm_other"))
dom_of <- unlist(lapply(names(WB_DOMAIN_VARS), function(d) setNames(rep(WB_DOMAIN_LABELS[[d]], length(WB_DOMAIN_VARS[[d]])), wb_label(WB_DOMAIN_VARS[[d]]))))

# a two-column (SWB | NSC) table from a long frame, with domain header rows
two_col <- function(d, labels, headers = TRUE) {
  w <- d %>% dplyr::select(label, outcome, cell) %>%
    tidyr::pivot_wider(names_from = outcome, values_from = cell) %>%
    dplyr::rename(`Subjective well-being` = swb, `Neighborhood social connectedness` = nsc)
  w <- w[match(labels, w$label), ]; w <- w[!is.na(w$label), ]
  if (!headers) return(as.data.frame(w))
  out <- list(); last <- ""
  for (i in seq_len(nrow(w))) {
    dm <- unname(dom_of[w$label[i]]); dm <- ifelse(is.na(dm), "Neighborhood demographic controls", dm)
    if (dm != last) { out[[length(out) + 1]] <- data.frame(label = dm, `Subjective well-being` = "", `Neighborhood social connectedness` = "", check.names = FALSE); last <- dm }
    out[[length(out) + 1]] <- as.data.frame(w[i, ])
  }
  dplyr::bind_rows(out)
}
fit_rows <- function(block) {
  f <- fit %>% dplyr::filter(frame == "main", block == !!block)
  g <- function(oc, col, fmt) sprintf(fmt, f[[col]][f$outcome == oc])
  out <- data.frame(label = c("Observations", "Adjusted R²", "Adjusted R², controls only"),
             `Subjective well-being` = c(g("swb", "n", "%d"), g("swb", "adj_r2", "%.3f"), sprintf("%.3f", fit$adj_r2[fit$model == "swb:controls"])),
             `Neighborhood social connectedness` = c(g("nsc", "n", "%d"), g("nsc", "adj_r2", "%.3f"), sprintf("%.3f", fit$adj_r2[fit$model == "nsc:controls"])),
             check.names = FALSE)
  if (block == "controls") out[-3, ] else out
}

# ---- Table 3 (main text): full models, NBE terms + demographic controls ----------
main <- co %>% dplyr::filter(frame == "main", block == "full", group != "intercept", group != "Individual characteristics")
T1 <- dplyr::bind_rows(two_col(main, lab_order), fit_rows("full"))
readr::write_csv(dplyr::rename(T1, Predictor = label), file.path(tab_dir, "Table3_main_models.csv"))

# ---- Supplement tables ---------------------------------------------------------
# S-A: baseline (controls only), both outcomes, every coefficient
base <- co %>% dplyr::filter(frame == "main", block == "controls", !group %in% "intercept")
TSA <- dplyr::bind_rows(two_col(base, c(ctrl_order, lab_order), headers = FALSE), fit_rows("controls"))
# S-B / S-C: domain models, one table per outcome, columns = domains
dom_tab <- function(oc) {
  d <- co %>% dplyr::filter(frame == "main", outcome == oc, block %in% names(WB_DOMAIN_VARS), group != "intercept") %>%
    dplyr::mutate(block = WB_DOMAIN_LABELS[block]) %>% dplyr::select(label, block, cell) %>%
    tidyr::pivot_wider(names_from = block, values_from = cell)
  d <- d[match(c(ctrl_order, lab_order), d$label), ]; d <- d[!is.na(d$label), ]
  f <- fit %>% dplyr::filter(frame == "main", outcome == oc, block %in% names(WB_DOMAIN_VARS))
  add <- data.frame(label = c("Observations", "Adjusted R²"))
  for (b in names(WB_DOMAIN_VARS)) add[[WB_DOMAIN_LABELS[[b]]]] <- c(sprintf("%d", f$n[f$block == b]), sprintf("%.3f", f$adj_r2[f$block == b]))
  d[is.na(d)] <- ""
  dplyr::bind_rows(as.data.frame(d), add)
}
TSB <- dom_tab("swb"); TSC <- dom_tab("nsc")
# S-D: full models with every coefficient
TSD <- dplyr::bind_rows(two_col(co %>% dplyr::filter(frame == "main", block == "full", !group %in% "intercept"), c(ctrl_order, wb_label(WB_CONTROL_VARS), wb_label(unlist(WB_DOMAIN_VARS))), headers = FALSE), fit_rows("full"))
# S-E: variants, NBE terms only, columns = main | +urban center | +residential diversity | rail distance ; per outcome
var_tab <- function(oc) {
  vv <- c("with_downtown", "ped_crash", "one_per_domain", "domain_pc", "resdiv", "rail_dist")
  keep <- c(paste0(oc, ":full"), paste0(oc, ":full_", vv))
  nm <- c("Main specification", "+ Distance to downtown", "Pedestrian instead of all crashes",
          "One measure per domain", "Domain principal components", "+ Residential diversity", "Rail distance instead of 800 m flag")
  d <- co %>% dplyr::filter(model %in% keep, !group %in% c("intercept", "Individual characteristics")) %>%
    dplyr::mutate(col = nm[match(model, keep)]) %>% dplyr::select(label, col, cell) %>%
    tidyr::pivot_wider(names_from = col, values_from = cell)
  ord <- c(lab_order, wb_label(c("dist_downtown_km", "ped_crash_density_800", "rail_station_nearest_km",
                                 paste0("pc_", names(WB_DOMAIN_VARS)), "div_total_diversity_resi")))
  d <- d[match(ord, d$label), ]; d <- d[!is.na(d$label), ]; d[is.na(d)] <- ""
  f <- fit %>% dplyr::filter(model %in% keep)
  add <- data.frame(label = c("Observations", "Adjusted R²"))
  for (i in seq_along(keep)) add[[nm[i]]] <- c(sprintf("%d", f$n[f$model == keep[i]]), sprintf("%.3f", f$adj_r2[f$model == keep[i]]))
  dplyr::bind_rows(as.data.frame(d), add)
}
TSE_swb <- var_tab("swb"); TSE_nsc <- var_tab("nsc")
# S-F: single-item belonging vs composite, same respondents
b1 <- co %>% dplyr::filter(model %in% c("nsc:full_belong1", "belong1:full_belong1"), !group %in% "intercept") %>%
  dplyr::mutate(col = ifelse(outcome == "nsc", "NSC composite (4 items)", "Single belonging item")) %>%
  dplyr::select(label, col, cell) %>% tidyr::pivot_wider(names_from = col, values_from = cell)
b1 <- b1[match(c(wb_label(unlist(WB_DOMAIN_VARS)), wb_label(WB_CONTROL_VARS), ctrl_order), b1$label), ]; b1 <- b1[!is.na(b1$label), ]
fb <- fit %>% dplyr::filter(model %in% c("nsc:full_belong1", "belong1:full_belong1"))
TSF <- dplyr::bind_rows(as.data.frame(b1), data.frame(label = c("Observations", "Adjusted R²"),
  `NSC composite (4 items)` = c(sprintf("%d", fb$n[fb$model == "nsc:full_belong1"]), sprintf("%.3f", fb$adj_r2[fb$model == "nsc:full_belong1"])),
  `Single belonging item` = c(sprintf("%d", fb$n[fb$model == "belong1:full_belong1"]), sprintf("%.3f", fb$adj_r2[fb$model == "belong1:full_belong1"])), check.names = FALSE))
# S-G: VIF
TSG <- vif %>% dplyr::filter(model %in% c("swb:full", "swb:full_with_downtown")) %>%
  dplyr::mutate(col = ifelse(model == "swb:full", "VIF, main specification", "VIF, with distance to downtown"), v = sprintf("%.2f", vif)) %>%
  dplyr::select(Predictor = label, col, v) %>% tidyr::pivot_wider(names_from = col, values_from = v)
TSG[is.na(TSG)] <- ""
# S-H: buffer
TSH <- buf %>% dplyr::mutate(outcome = WB_OUTCOME_LABELS[outcome]) %>% dplyr::select(outcome, measure, radius_m, cell) %>%
  tidyr::pivot_wider(names_from = radius_m, values_from = cell, names_prefix = "") %>%
  dplyr::rename(Outcome = outcome, Measure = measure, `400 m` = `400`, `800 m` = `800`, `1,600 m` = `1600`)
# S-I: standard errors
pdf_ <- getq("df_residual_full"); pt2 <- function(b, se) 2 * stats::pt(abs(b / se), pdf_, lower.tail = FALSE)
# three decimals, four within 0.005 of 0.05 so the side of the threshold is visible
fp <- function(p) ifelse(p < .001, "<0.001", ifelse(abs(p - .05) < .005, sprintf("%.4f", p), sprintf("%.3f", p)))
TSI <- ses %>% dplyr::transmute(Outcome = WB_OUTCOME_LABELS[outcome], Predictor = label, Estimate = sprintf("%.3f", estimate),
  `SE (OLS)` = sprintf("%.3f", se_ols), `SE (tract)` = sprintf("%.3f", se_cluster_tract), `SE (block group)` = sprintf("%.3f", se_cluster_bg),
  `SE (Conley 1 km)` = sprintf("%.3f", se_conley_1km), `SE (Conley 2 km)` = sprintf("%.3f", se_conley_2km), `SE (Conley 5 km)` = sprintf("%.3f", se_conley_5km),
  `p (OLS)` = fp(p_ols), `p (tract)` = fp(p_cluster_tract), `p (block group)` = fp(pt2(estimate, se_cluster_bg)),
  `p (Conley 1 km)` = fp(pt2(estimate, se_conley_1km)), `p (Conley 2 km)` = fp(p_conley_2km), `p (Conley 5 km)` = fp(pt2(estimate, se_conley_5km)))
# S-J: MM
TSJ <- mmt %>% dplyr::transmute(Outcome = WB_OUTCOME_LABELS[outcome], Predictor = label, N = n, OLS = ols, `Robust MM` = robust_mm, Change = sprintf("%+.3f", change))
# S-K: bootstrap
TSK <- bt %>% dplyr::transmute(Outcome = WB_OUTCOME_LABELS[outcome], Predictor = label, Estimate = sprintf("%.3f", estimate),
  `Bootstrap SE` = sprintf("%.3f", boot_se), `95% percentile CI` = sprintf("(%.3f, %.3f)", ci_low, ci_high),
  `Excludes 0` = ifelse(excludes_zero, "yes", "no"), `p (OLS)` = fp(ols_p))

pca <- readr::read_csv(file.path(out_dir, "results_domain_pca.csv"), show_col_types = FALSE)
pca_rep <- pca[pca$representative, ]
VAR_NOTE <- paste0("Each column changes one thing relative to the main full model; individual and neighborhood demographic controls are included throughout. ",
  "'One measure per domain' keeps the measure loading most heavily on the first principal component of its domain, chosen without reference to either outcome (",
  paste(sprintf("%s: %s", WB_DOMAIN_LABELS[pca_rep$domain], tolower(pca_rep$label)), collapse = "; "), "). ",
  "'Domain principal components' replaces each domain's measures by its standardized first principal component (share of the domain's variance: ",
  paste(sprintf("%s %.0f%%", tolower(WB_DOMAIN_LABELS[pca_rep$domain]), 100 * pca_rep$var_explained), collapse = ", "), "). ",
  "Loadings on the first components, which give the direction of each component: ",
  paste(vapply(unique(pca$domain), function(dn) { q <- pca[pca$domain == dn, ]
    sprintf("%s: %s", tolower(WB_DOMAIN_LABELS[[dn]]), paste(sprintf("%s %.2f", q$label, q$loading), collapse = ", ")) }, ""), collapse = "; "), ".")
TABLES <- list(
  list(id = "Table 3", title = "Neighborhood built environment and the two outcomes: full models", df = T1,
       note = paste(NOTE_STARS, sprintf("Both models are estimated on the same %d respondents and additionally adjust for the %s individual characteristics reported in Table S6.", getq("n_common_sample"), NWD(length(ctrl_order))))),
  list(id = "Table S3", title = "Controls only: individual characteristics and neighborhood demographics", df = TSA, note = NOTE_STARS),
  list(id = "Table S4", title = "Subjective well-being regressed on each neighborhood built environment (NBE) domain in turn", df = TSB, note = paste(NOTE_STARS, "Every column includes the individual and neighborhood demographic controls.")),
  list(id = "Table S5", title = "Neighborhood social connectedness regressed on each neighborhood built environment (NBE) domain in turn", df = TSC, note = paste(NOTE_STARS, "Every column includes the individual and neighborhood demographic controls.")),
  list(id = "Table S6", title = "Full models with every coefficient", df = TSD, note = NOTE_STARS),
  list(id = "Table S7", title = "Specification variants, subjective well-being", df = TSE_swb, note = paste(NOTE_STARS, VAR_NOTE)),
  list(id = "Table S8", title = "Specification variants, neighborhood social connectedness", df = TSE_nsc, note = paste(NOTE_STARS, VAR_NOTE)),
  list(id = "Table S9", title = "Single belonging item versus the four-item NSC composite as the outcome", df = TSF, note = paste(NOTE_STARS, sprintf("Same predictors on the %d respondents who answered the belonging item (%d of the analytic sample did not). The two outcomes correlate at r = %.2f.", getq("n_belong1"), getq("n_common_sample") - getq("n_belong1"), getq("cor_nsc_belong1")))),
  list(id = "Table S10", title = "Variance inflation factors, full models with and without distance to downtown", df = TSG, note = "Identical for the two outcomes because the predictor set is the same. Values above 10 indicate that a measure is largely predictable from the others in the model."),
  list(id = "Table S11", title = "Buffer radius: buffer-derived measures at 400 m, 800 m and 1,600 m", df = TSH, note = paste(NOTE_STARS_NBH, sprintf("All %s buffer measures are swapped to the stated radius at once; park acreage is available at 800 m only and is held fixed, as are the non-buffer measures and controls. In the analytic sample %d respondents have a rail station within 400 m, %d within 800 m and %d within 1,600 m.", NWD(sum(names(WB_BUFFER_VARS) != "park_acres_half_mile")), getq("n_rail_400"), getq("n_rail_800"), getq("n_rail_1600")))),
  list(id = "Table S12", title = "Clustered and spatial standard errors, full models", df = TSI, note = paste0("OLS = ordinary least squares. Cluster-robust (HC1) standard errors by census tract and block group, and Conley spatial heteroskedasticity- and autocorrelation-consistent standard errors with a Bartlett kernel at 1, 2 and 5 km. ", sprintf("The analytic sample spans %d census tracts and %d block groups (2010 vintage). Point estimates are unchanged; all p-values use the OLS residual degrees of freedom (%d), and the Conley estimator has no finite-sample adjustment. p-values within 0.005 of 0.05 are shown to four decimals.", getq("n_tracts"), getq("n_blockgroups"), getq("df_residual_full")))),
  list(id = "Table S13", title = "Robust MM-estimator, full models", df = TSJ, note = paste(NOTE_STARS_NBH, "OLS = ordinary least squares. Change = MM estimate minus OLS estimate. MM p-values use the OLS residual degrees of freedom.")),
  list(id = "Table S14", title = "Nonparametric bootstrap, full models", df = TSK, note = sprintf("%s resamples of respondents; percentile intervals. OLS = ordinary least squares. p-values within 0.005 of 0.05 are shown to four decimals.", format(unique(bt$n_boot), big.mark = ",")))
)
TABLES <- lapply(TABLES, function(t) { if (names(t$df)[1] == "label") names(t$df)[1] <- "Predictor"; t })
for (t in TABLES[-1]) readr::write_csv(t$df,   # Table 3 is written once, above, as Table3_main_models.csv
 file.path(tab_dir, paste0(gsub(" ", "", t$id), "_", gsub("[^A-Za-z0-9]+", "_", substr(t$title, 1, 40)), ".csv")))

# 12_descriptives_supplement.R assembles the supplementary tables into the Word document; Table 3 goes in the manuscript.
saveRDS(TABLES, file.path(tab_dir, "results_model_tables.rds"))   # read by 12_descriptives_supplement.R

# ---- Figure: SWB vs NSC, full-model NBE coefficients ----------------------------
D <- main %>% dplyr::filter(group != "Neighborhood demographic controls") %>%
  dplyr::mutate(lo90 = estimate - stats::qt(.95, getq("df_residual_full")) * std.error,
                hi90 = estimate + stats::qt(.95, getq("df_residual_full")) * std.error)
D$label <- factor(D$label, levels = rev(lab_order[lab_order %in% D$label]))
SWBCOL <- "#A6293B"; BELCOL <- "#1F4E5F"
draw <- function() {
  par(mar = c(6.2, 13.5, 3.2, 1), family = "serif")
  labs <- levels(D$label); n <- length(labs)
  doms <- unname(dom_of[labs])
  # rows are 1 unit apart within a domain and 1.9 units apart across domains,
  # leaving room for the domain label and separator
  dom_id <- as.integer(factor(doms, levels = unique(doms)))
  ypos <- seq_len(n) + 0.9 * (dom_id - 1)
  xr <- range(c(D$conf.low, D$conf.high)); xr <- xr + c(-0.05, 0.05) * diff(xr)
  plot(NA, xlim = xr, ylim = c(0.5, max(ypos) + 1.2), axes = FALSE, xlab = "", ylab = "")
  ticks <- pretty(xr, 5); abline(v = ticks, col = "#E6E6E6", lwd = .7); abline(v = 0, col = "#777777", lwd = 1.1)
  axis(1, at = ticks, labels = sprintf("%.1f", ticks), cex.axis = .8, col = "#777777", col.axis = "#333333", tck = -.012, mgp = c(2, .5, 0))
  mtext("Coefficient, outcome SD per SD of the measure; rail: 0/1 (90% and 95% CI)", side = 1, line = 2.1, cex = .85)
  for (dm in unique(doms)) {
    ys <- ypos[doms == dm]
    text(xr[1] - .02 * diff(xr), max(ys) + .72, dm, xpd = NA, adj = c(1, .5), cex = .72, font = 3, col = "#555555")
    if (max(ys) < max(ypos)) abline(h = max(ys) + 1.15, col = "#BBBBBB", lwd = .6, lty = 2)
  }
  for (i in seq_len(n)) {
    text(xr[1] - .02 * diff(xr), ypos[i], labs[i], xpd = NA, adj = 1, cex = .82)
    for (k in c("swb", "nsc")) {
      r <- D[D$label == labs[i] & D$outcome == k, ]; y <- ypos[i] + ifelse(k == "swb", .17, -.17)
      col <- ifelse(k == "swb", SWBCOL, BELCOL)
      segments(r$conf.low, y, r$conf.high, y, col = col, lwd = 1.2)
      segments(r$lo90, y, r$hi90, y, col = col, lwd = 2.8)
      points(r$estimate, y, pch = ifelse(k == "swb", 21, 24), cex = 1.05, lwd = 1.2, col = col, bg = ifelse(r$p.value < .05, col, "white"))
    }
  }
  title(main = "Neighborhood built environment and the two outcomes", adj = 0, line = 1.9, cex.main = 1.1)
  mtext(sprintf("Full models, n = %d; a filled marker means p < 0.05", getq("n_common_sample")), side = 3, adj = 0, line = .6, cex = .85, col = "#555555")
  legend(x = xr[1], y = -2.4, legend = c("Subjective well-being", "Neighborhood social connectedness"), pch = c(21, 24), pt.bg = c(SWBCOL, BELCOL), col = c(SWBCOL, BELCOL), bty = "n", cex = .8, horiz = TRUE, xpd = NA, x.intersp = 0.8)
}
grDevices::png(file.path(fig_dir, "Figure3_coefficients.png"), width = 8, height = 6.4, units = "in", res = 600, bg = "white"); draw(); grDevices::dev.off()
grDevices::pdf(file.path(fig_dir, "Figure3_coefficients.pdf"), width = 8, height = 6.4); draw(); grDevices::dev.off()
readr::write_csv(D %>% dplyr::select(outcome, term, label, estimate, std.error, p.value, conf.low, conf.high), file.path(fig_dir, "Figure3_coefficients.csv"))
cat("Wrote", length(TABLES), "tables to", tab_dir, "and Figure3_coefficients to", fig_dir, "\n")
