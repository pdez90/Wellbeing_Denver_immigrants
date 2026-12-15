# =============================================================================
# 11_minimum_items.R
# Sensitivity analysis: scale scores required to rest on at least half of their
# items (3 of the 6 SWB items, 2 of the 4 NSC items).
#
# The main analysis scores each scale as the mean of whatever items a respondent
# answered. Here respondents below the half-items threshold on either scale are
# dropped, the outcomes and continuous neighborhood measures are re-standardized
# within the smaller sample (as the main analysis standardizes within its own), and the controls-
# only, domain and full models are re-estimated for both outcomes.
#
#   INPUT : analysis_frame.R (analysis frame), results_models.rds (08_models.R, for the main fits)
#   OUTPUT: results_min_items_coefficients.csv, results_min_items_fit.csv
#           results_tables/TableS15_minimum_items.csv, results_tables/results_min_items_table.rds
#           (Table S15, placed in the supplement by 12_descriptives_supplement.R; run 11 before 12)
# Only aggregates are written.
# =============================================================================

if (!exists(".wb_config_loaded")) source("00_config.R")
source("analysis_frame.R")
wb_require(c("dplyr", "readr", "tidyr", "broom"))

MIN_SWB <- 3; MIN_NSC <- 2
tab_dir <- file.path(out_dir, "results_tables"); dir.create(tab_dir, showWarnings = FALSE)
obj <- readRDS(file.path(out_dir, "results_models.rds"))
# the main fits must come from the same specification and sample as this run
if (nrow(obj$frame) != nrow(wb_dat) || !identical(obj$spec$all_nbe, wb_spec$all_nbe) ||
    !identical(c(obj$spec$controls_ind, obj$spec$controls_nbhd), c(wb_spec$controls_ind, wb_spec$controls_nbhd)))
  stop("11: results_models.rds is out of date relative to analysis_frame.R / model_specification.R; re-run 08_models.R first")
controls <- c(wb_spec$controls_ind, wb_spec$controls_nbhd)
nbe <- wb_spec$all_nbe
if (sum(nbe %in% WB_BINARY) != 1) stop("11: the text below assumes exactly one 0/1 built environment term (the rail indicator)")

# ---- 1. Sample under the half-items rule --------------------------------------
n_swb <- rowSums(!is.na(wb_dat[, swb_items])); n_nsc <- rowSums(!is.na(wb_dat[, nsc_items]))
keep  <- n_swb >= MIN_SWB & n_nsc >= MIN_NSC
d <- wb_dat[keep, ]
cat(sprintf("Half-items rule: %d of %d analytic respondents kept (%d below on SWB, %d below on NSC)\n",
            nrow(d), nrow(wb_dat), sum(n_swb < MIN_SWB), sum(n_nsc < MIN_NSC)))
if (nrow(d) == nrow(wb_dat)) stop("11: the rule drops nobody; nothing to compare")

# re-standardize within this sample, exactly as analysis_frame.R does for the main one
zscore <- function(x) as.numeric(scale(x))
d <- d %>% dplyr::mutate(swb_z = zscore(swb_index), nsc_z = zscore(nsc_index),
                         dplyr::across(dplyr::all_of(setdiff(numeric_vars, character(0))), zscore, .names = "{.col}_z"))
const <- names(d[, c(controls, nbe)])[vapply(d[, c(controls, nbe)], function(x) length(unique(x)) < 2, logical(1))]
if (length(const)) stop("11: constant in the reduced sample: ", paste(const, collapse = ", "))

# ---- 2. Models ----------------------------------------------------------------
fit_lm <- function(y, rhs, data) stats::lm(stats::reformulate(rhs, response = y), data = data)
M <- list()
for (oc in names(WB_OUTCOMES)) {
  y <- WB_OUTCOMES[[oc]]
  M[[paste(oc, "controls", sep = ":")]] <- fit_lm(y, controls, d)
  for (dn in names(wb_spec$domains)) M[[paste(oc, dn, sep = ":")]] <- fit_lm(y, c(controls, wb_spec$domains[[dn]]), d)
  M[[paste(oc, "full", sep = ":")]] <- fit_lm(y, c(controls, nbe), d)
}
for (m in M) if (stats::nobs(m) != nrow(d)) stop("11: a model dropped rows")
tidy_m <- function(models, sample) dplyr::bind_rows(lapply(names(models), function(nm) {
  p <- strsplit(nm, ":")[[1]]
  broom::tidy(models[[nm]]) %>% dplyr::mutate(sample = sample, outcome = p[1], block = p[2], n = stats::nobs(models[[nm]]),
                                               label = wb_label(term))
}))
fit_m <- function(models, sample) dplyr::bind_rows(lapply(names(models), function(nm) {
  p <- strsplit(nm, ":")[[1]]; s <- summary(models[[nm]])
  data.frame(sample = sample, outcome = p[1], block = p[2], n = stats::nobs(models[[nm]]), r2 = s$r.squared, adj_r2 = s$adj.r.squared)
}))
co <- dplyr::bind_rows(tidy_m(obj$models, "main"), tidy_m(M, "min_items"))
ft <- dplyr::bind_rows(fit_m(obj$models, "main"), fit_m(M, "min_items"))
readr::write_csv(co, file.path(out_dir, "results_min_items_coefficients.csv"))
readr::write_csv(ft, file.path(out_dir, "results_min_items_fit.csv"))

# ---- 3. Comparison ------------------------------------------------------------
stars <- function(p) ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .1, "+", ""))))
cellf <- function(b, se, p) sprintf("%.3f%s (%.3f)", b, stars(p), se)
terms_show <- c(nbe, wb_spec$controls_nbhd)
full <- co %>% dplyr::filter(block == "full", term %in% terms_show)
wide <- full %>% dplyr::mutate(cell = cellf(estimate, std.error, p.value), col = paste(outcome, sample)) %>%
  dplyr::select(term, label, col, cell) %>% tidyr::pivot_wider(names_from = col, values_from = cell)
wide <- wide[match(terms_show, wide$term), ]
dom_of <- unlist(lapply(names(WB_DOMAIN_VARS), function(dn) setNames(rep(WB_DOMAIN_LABELS[[dn]], length(WB_DOMAIN_VARS[[dn]])), wb_spec$domains[[dn]])))
rows <- list(); last <- ""
for (i in seq_len(nrow(wide))) {
  g <- if (wide$term[i] %in% names(dom_of)) dom_of[[wide$term[i]]] else "Neighborhood demographic controls"
  if (g != last) { rows[[length(rows) + 1]] <- data.frame(Predictor = g, a = "", b = "", c = "", e = ""); last <- g }
  rows[[length(rows) + 1]] <- data.frame(Predictor = wide$label[i], a = wide[["swb main"]][i], b = wide[["swb min_items"]][i],
                                         c = wide[["nsc main"]][i], e = wide[["nsc min_items"]][i])
}
g <- function(oc, smp, what) { r <- ft[ft$outcome == oc & ft$sample == smp & ft$block == what, ]; r }
fr <- function(lbl, f) data.frame(Predictor = lbl, a = f("swb", "main"), b = f("swb", "min_items"), c = f("nsc", "main"), e = f("nsc", "min_items"))
TAB <- dplyr::bind_rows(rows,
  fr("Observations", function(o, s) sprintf("%d", g(o, s, "full")$n)),
  fr("Adjusted R²", function(o, s) sprintf("%.3f", g(o, s, "full")$adj_r2)),
  fr("Adjusted R², controls only", function(o, s) sprintf("%.3f", g(o, s, "controls")$adj_r2)))
names(TAB) <- c("Predictor", sprintf("SWB, all answered items (n = %d)", nrow(wb_dat)), sprintf("SWB, at least half (n = %d)", nrow(d)),
                sprintf("NSC, all answered items (n = %d)", nrow(wb_dat)), sprintf("NSC, at least half (n = %d)", nrow(d)))
readr::write_csv(TAB, file.path(tab_dir, "TableS15_minimum_items.csv"))

# change summary for the text, over every coefficient of every model
band <- function(p) cut(p, c(-Inf, .05, .1, Inf), labels = c("p<.05", "p<.10", "ns"), right = FALSE)
cmp_all <- co %>% dplyr::filter(term != "(Intercept)") %>%
  dplyr::select(sample, outcome, block, term, label, estimate, p.value) %>%
  tidyr::pivot_wider(names_from = sample, values_from = c(estimate, p.value)) %>%
  dplyr::mutate(diff = estimate_min_items - estimate_main, band_main = band(p.value_main), band_min = band(p.value_min_items),
                kind = ifelse(term %in% terms_show, "nbhd", "ind"))
cmp <- cmp_all %>% dplyr::filter(kind == "nbhd", block != "controls")
max_cont <- max(abs(cmp$diff[cmp$block == "full" & !cmp$term %in% WB_BINARY]))
changed  <- cmp_all %>% dplyr::filter(band_main != band_min)
cat("Terms whose significance band changes (all models):\n"); print(as.data.frame(changed[, c("outcome", "block", "label", "estimate_main", "p.value_main", "estimate_min_items", "p.value_min_items")]), row.names = FALSE)

# ---- 4. Standalone document ---------------------------------------------------
# lower-case only a leading ordinary word, keeping acronyms and proper names
KEEP_CAP <- "^(Superfund|Hispanic|English|EPA|DACA|Denver)"
lc1 <- function(x) ifelse(grepl("^[A-Z][a-z]", x) & !grepl(KEEP_CAP, x), paste0(tolower(substr(x, 1, 1)), substring(x, 2)), x)
pf  <- function(p) ifelse(abs(p - .05) < .005, sprintf("%.4f", p), sprintf("%.3f", p))   # as in the SI tables
NW <- function(n) tolower(Ncap(n))
Ncap <- function(n) if (n >= 1 && n <= 20) c("One", "Two", "Three", "Four", "Five", "Six", "Seven", "Eight", "Nine", "Ten", "Eleven", "Twelve",
  "Thirteen", "Fourteen", "Fifteen", "Sixteen", "Seventeen", "Eighteen", "Nineteen", "Twenty")[n] else as.character(n)
nw <- function(n, one, many) sprintf("%s %s", tolower(Ncap(n)), if (n == 1) one else many)
OC <- function(o) ifelse(o == "swb", "SWB", "NSC")
MOD <- function(b) ifelse(b == "full", "full model", ifelse(b == "controls", "controls-only model", paste(tolower(WB_DOMAIN_LABELS[b]), "domain model")))
desc <- function(r, where = TRUE) sprintf("%s for %s%s (%.3f, p = %s, to %.3f, p = %s)", lc1(r$label), OC(r$outcome),
                            if (where) paste0(" in the ", MOD(r$block)) else "", r$estimate_main, pf(r$p.value_main), r$estimate_min_items, pf(r$p.value_min_items))
listing <- function(x, where = TRUE) paste(vapply(seq_len(nrow(x)), function(i) desc(x[i, ], where), ""), collapse = "; ")
sig_main <- cmp %>% dplyr::filter(block == "full", p.value_main < .05)
lost <- sig_main %>% dplyr::filter(p.value_min_items >= .05)
held_txt <- if (nrow(sig_main) == 0) "No built environment or neighborhood coefficient is significant at p < 0.05 in the main full models." else if (nrow(lost) == 0) sprintf("Every built environment and neighborhood coefficient that is significant at p < 0.05 in the main full models (%s) remains so.",
  paste(sprintf("%s for %s", lc1(sig_main$label), OC(sig_main$outcome)), collapse = "; ")) else
  sprintf("Of the built environment and neighborhood coefficients significant at p < 0.05 in the main full models, %s no longer %s that level: %s.", tolower(Ncap(nrow(lost))), if (nrow(lost) == 1) "reaches" else "reach", listing(lost))
bin <- cmp %>% dplyr::filter(block == "full", term %in% WB_BINARY)
bin_txt <- paste(sprintf("The 0/1 indicator for %s changes from %.3f to %.3f for SWB and from %.3f to %.3f for NSC; neither is significant at p < 0.05 in either sample.",
  lc1(unique(bin$label)), bin$estimate_main[bin$outcome == "swb"], bin$estimate_min_items[bin$outcome == "swb"], bin$estimate_main[bin$outcome == "nsc"], bin$estimate_min_items[bin$outcome == "nsc"]))
if (any(bin$p.value_main < .05 | bin$p.value_min_items < .05)) bin_txt <- sub("; neither is significant at p < 0.05 in either sample", " (see the table for its significance)", bin_txt)
c_full <- changed %>% dplyr::filter(kind == "nbhd", block == "full")
c_dom  <- changed %>% dplyr::filter(kind == "nbhd", !block %in% c("full", "controls"))
c_ctl  <- changed %>% dplyr::filter(block == "controls")
c_ind  <- changed %>% dplyr::filter(kind == "ind", block != "controls")
full_txt <- if (nrow(c_full)) sprintf("In the full models, %s %s the p < 0.05 or p < 0.10 threshold: %s.", nw(nrow(c_full), "coefficient", "coefficients"), if (nrow(c_full) == 1) "crosses" else "cross", listing(c_full, where = FALSE)) else "No built environment or neighborhood coefficient in the full models crosses the p < 0.05 or p < 0.10 threshold."
n_ctrl_dom <- sum(c_dom$term %in% wb_spec$controls_nbhd)
dom_txt  <- if (nrow(c_dom)) sprintf("In the domain models, %s %s the p < 0.05 or p < 0.10 threshold (%d built environment measure%s, %d neighborhood control%s): %s.",
  nw(nrow(c_dom), "built environment or neighborhood coefficient", "built environment or neighborhood coefficients"), if (nrow(c_dom) == 1) "crosses" else "cross",
  nrow(c_dom) - n_ctrl_dom, if (nrow(c_dom) - n_ctrl_dom == 1) "" else "s", n_ctrl_dom, if (n_ctrl_dom == 1) "" else "s", listing(c_dom)) else
  "No built environment or neighborhood coefficient in the domain models crosses the p < 0.05 or p < 0.10 threshold."
ctl_txt  <- if (nrow(c_ctl)) sprintf("In the controls-only models, %s %s a threshold: %s.", nw(nrow(c_ctl), "coefficient", "coefficients"), if (nrow(c_ctl) == 1) "crosses" else "cross", listing(c_ctl, where = FALSE)) else
  "No coefficient in the controls-only models crosses the p < 0.05 or p < 0.10 threshold."
ind_txt  <- if (nrow(c_ind)) sprintf("Among the individual characteristics in the domain and full models, %s %s a threshold (the larger of their changes in an estimate is %.3f): %s.",
  nw(nrow(c_ind), "coefficient", "coefficients"), if (nrow(c_ind) == 1) "crosses" else "cross", max(abs(c_ind$diff)), listing(c_ind)) else ""
gained <- cmp %>% dplyr::filter(block == "full", p.value_main >= .05, p.value_min_items < .05)
lead <- if (nrow(lost) == 0 && max_cont < .05)
  sprintf("The built environment results are essentially unchanged: no full-model built environment or neighborhood coefficient loses significance at p < 0.05%s, and none moves by more than %.3f standard deviations.",
          if (nrow(gained)) sprintf(", %s gains it", nw(nrow(gained), "coefficient", "coefficients")) else "", max_cont) else
  "Some built environment results change."
fa <- function(o, s, b = "full") g(o, s, b)$adj_r2
txt_method <- sprintf(paste0(
  "In the main analysis each scale score is the mean of the items a respondent answered, with no minimum. ",
  "As a sensitivity analysis we required at least half of each scale's items: %s of the %s subjective well-being (SWB) items and %s of the %s neighborhood social connectedness (NSC) items. ",
  "%s of the %d respondents in the analytic sample %s below this threshold (%d on SWB, %d on NSC%s), leaving %d. ",
  "Both outcomes and the continuous neighborhood measures were re-standardized within the %d, as the main analysis standardizes within its own sample; individual characteristics enter as in the main analysis. ",
  "The controls-only, %s domain and full models were re-estimated for both outcomes with the same predictors."),
  NW(MIN_SWB), NW(length(swb_items)), NW(MIN_NSC), NW(length(nsc_items)),
  Ncap(nrow(wb_dat) - nrow(d)), nrow(wb_dat), if (nrow(wb_dat) - nrow(d) == 1) "falls" else "fall",
  sum(n_swb < MIN_SWB), sum(n_nsc < MIN_NSC), if (sum(n_swb < MIN_SWB & n_nsc < MIN_NSC)) sprintf("; %d on both", sum(n_swb < MIN_SWB & n_nsc < MIN_NSC)) else "",
  nrow(d), nrow(d), NW(length(wb_spec$domains)))
txt_result <- paste(lead,
  bin_txt, held_txt, full_txt, dom_txt, ctl_txt, ind_txt,
  sprintf("Adjusted R² is %.3f for SWB and %.3f for NSC in the full models, against %.3f and %.3f in the main analysis.",
          fa("swb", "min_items"), fa("nsc", "min_items"), fa("swb", "main"), fa("nsc", "main")))
txt_result <- gsub("  +", " ", txt_result)
NOTE <- paste("+ p < 0.10, * p < 0.05, ** p < 0.01, *** p < 0.001. Coefficients with standard errors in parentheses from the full models,",
  sprintf("which also adjust for the %s individual characteristics.", NW(length(wb_spec$controls_ind))), "Outcomes, built environment measures and neighborhood controls are in standard deviation units of each sample;",
  "the rail station indicator is 0/1. 'All answered items': the main analysis. 'At least half': scale scores required to rest on at least", sprintf("%d of %d SWB and %d of %d NSC items.", MIN_SWB, length(swb_items), MIN_NSC, length(nsc_items)))

# handed to 12_descriptives_supplement.R, which places it in the supplement as Table S15 (run 11 before 12)
# fingerprint of the main results this table was built against; 12 checks it
fp_main <- co %>% dplyr::filter(sample == "main", block == "full", term %in% terms_show) %>% dplyr::arrange(outcome, term)
saveRDS(list(df = TAB, note = NOTE, method = txt_method, result = txt_result, n = nrow(d), n_main = nrow(wb_dat),
             fingerprint = setNames(round(fp_main$estimate, 10), paste(fp_main$outcome, fp_main$term))),
        file.path(tab_dir, "results_min_items_table.rds"))
cat("\n", txt_method, "\n\n", txt_result, "\n\nWrote results_min_items_coefficients.csv, results_min_items_fit.csv, results_tables/TableS15_minimum_items.csv, results_tables/results_min_items_table.rds\n")
