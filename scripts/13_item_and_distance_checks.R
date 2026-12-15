# =============================================================================
# 13_item_and_distance_checks.R
# The wording of the NSC items, the NSC model without the fourth item
# (Table S17), and distance to the nearest urban center in kilometres and in
# bands (Table S18). Nothing here changes the main results.
#
#   INPUT : swb_data.csv, results_models.rds (written by 08_models.R)
#   OUTPUT: results_extra_checks.txt (the same text that is printed)
#           results_nsc_item_check.csv, results_nsc_item_check_fit.csv   (Table S17)
#           results_urban_center_bands.csv, results_urban_center_summary.csv   (Table S18)
#
#   Run from the scripts/ folder:
#     WELLBEING_DIR=/path/to/data Rscript 13_item_and_distance_checks.R
#
# 1. WORDING. Prints the question text stored in the survey export for the four
#    NSC items. The fourth item of question 9.7 reads "I have frequent contact
#    with people in my neighborhood who are different races/ethnicities than
#    me".
# 2. NSC WITHOUT THE FOURTH ITEM. Refits the full NSC model with a three-item
#    score (belonging, trust, favors), and with the fourth item alone.
# 3. DISTANCE TO THE NEAREST URBAN CENTER. Describes the main finding in
#    kilometres and in distance bands, and tests for curvature.
# =============================================================================

if (!exists(".wb_config_loaded")) source("00_config.R")
out_txt <- file.path(out_dir, "results_extra_checks.txt")
sink(out_txt, split = TRUE)
on.exit(sink(), add = TRUE)
z <- function(x) as.numeric(scale(x))
stars <- function(p) ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .10, "+", ""))))
# Refit a model on new data with a different outcome or predictor set. Written
# with reformulate() and not update(), because the stored models were fitted
# through a wrapper whose arguments no longer exist when the model is reloaded.
refit <- function(m, data, response = NULL, drop = NULL, add = NULL) {
  tl <- c(setdiff(attr(stats::terms(m), "term.labels"), drop), add)
  if (is.null(response)) response <- all.vars(stats::formula(m))[1]
  stats::lm(stats::reformulate(tl, response = response), data = data)
}
fmt <- function(m, term) {
  cf <- summary(m)$coefficients
  if (!term %in% rownames(cf)) return("      --")
  sprintf("%6.3f%-3s (p = %.3f)", cf[term, 1], stars(cf[term, 4]), cf[term, 4])
}

# ---- 1. Wording ---------------------------------------------------------------
cat("\n== 1. Question text in the survey export ==\n")
sv <- file.path(out_dir, "swb_data.csv")
if (file.exists(sv)) {
  hd <- utils::read.csv(sv, nrows = 1, check.names = FALSE, colClasses = "character")
  for (q in c("Q9.7_1", "Q9.7_2", "Q9.7_3", "Q9.7_4"))
    cat(sprintf("  %-7s %s\n", q, if (q %in% names(hd)) gsub("\\s+", " ", hd[[q]][1]) else "(column not found)"))
} else cat("  swb_data.csv not found in", out_dir, "\n")

# ---- models -------------------------------------------------------------------
rds <- file.path(out_dir, "results_models.rds")
if (!file.exists(rds)) stop("results_models.rds not found in ", out_dir, ": run 08_models.R first.")
obj <- readRDS(rds)
d <- obj$frame
m_nsc <- obj$models[["nsc:full"]]; m_swb <- obj$models[["swb:full"]]
if (is.null(m_nsc) || is.null(d)) stop("results_models.rds does not have the expected $models[['nsc:full']] and $frame.")
uc <- grep("urban_center", names(stats::coef(m_nsc)), value = TRUE)
cat(sprintf("\nFull NSC model: n = %d, %d coefficients. Urban center term in the model: %s\n",
            stats::nobs(m_nsc), length(stats::coef(m_nsc)) - 1, if (length(uc)) uc else "NONE"))
if (!length(uc)) cat("  NOTE: distance to the urban center is not in this full model, so these are\n",
                     " not the models behind the 3 November tables. Checks 2-3 are skipped where they need it.\n")

# ---- 2. NSC without the fourth item ---------------------------------------------
cat("\n== 2. NSC with and without the fourth item ==\n")
items <- c("hood_belong", "hood_trust_people", "hood_borrow", "hood_contacts")
if (all(items %in% names(d))) {
  d$nsc3   <- rowMeans(d[, items[1:3]], na.rm = TRUE); d$nsc3[is.nan(d$nsc3)] <- NA
  d$nsc3_z <- z(d$nsc3); d$item4_z <- z(d$hood_contacts)
  m3 <- refit(m_nsc, d[!is.na(d$nsc3_z), ], response = "nsc3_z")
  m4 <- refit(m_nsc, d[!is.na(d$item4_z), ], response = "item4_z")
  cat(sprintf("  n: four-item %d, three-item %d, fourth item alone %d\n",
              stats::nobs(m_nsc), stats::nobs(m3), stats::nobs(m4)))
  cat(sprintf("  correlation of three-item with four-item score: %.2f\n",
              stats::cor(d$nsc3, d$nsc_index, use = "complete.obs")))
  ic <- stats::cor(d[, items], use = "pairwise.complete.obs")
  cat("  correlations of the fourth item with the other three:",
      paste(sprintf("%.2f", ic[4, 1:3]), collapse = ", "), "\n")
  if (requireNamespace("psych", quietly = TRUE))
    cat(sprintf("  Cronbach's alpha: four items %.2f, three items %.2f\n",
                psych::alpha(d[, items], warnings = FALSE)$total$raw_alpha,
                psych::alpha(d[, items[1:3]], warnings = FALSE)$total$raw_alpha))
  terms <- setdiff(names(stats::coef(m_nsc)), "(Intercept)")
  terms <- terms[grepl("_z$|rail_station", terms)]
  cat(sprintf("\n  %-34s %-24s %-24s %-24s\n", "Term", "Four-item NSC (paper)", "Three-item NSC", "Fourth item alone"))
  for (t in terms) cat(sprintf("  %-34s %-24s %-24s %-24s\n", sub("_z$", "", t), fmt(m_nsc, t), fmt(m3, t), fmt(m4, t)))
  cat(sprintf("  %-34s %-24.3f %-24.3f %-24.3f\n", "Adjusted R2", summary(m_nsc)$adj.r.squared,
              summary(m3)$adj.r.squared, summary(m4)$adj.r.squared))
  # the same numbers as tables (coefficients only; no respondent rows)
  mods <- list(four_item = m_nsc, three_item = m3, fourth_item = m4)
  utils::write.csv(do.call(rbind, lapply(names(mods), function(k) {
    cf <- summary(mods[[k]])$coefficients[terms, , drop = FALSE]
    data.frame(model = k, term = terms, estimate = cf[, 1], std_error = cf[, 2], p_value = cf[, 4], row.names = NULL)
  })), file.path(out_dir, "results_nsc_item_check.csv"), row.names = FALSE)
  al <- if (requireNamespace("psych", quietly = TRUE))
    c(psych::alpha(d[, items], warnings = FALSE)$total$raw_alpha, psych::alpha(d[, items[1:3]], warnings = FALSE)$total$raw_alpha, NA) else rep(NA, 3)
  utils::write.csv(data.frame(model = names(mods), n = vapply(mods, stats::nobs, numeric(1)),
                              adj_r2 = vapply(mods, function(m) summary(m)$adj.r.squared, numeric(1)), alpha = al,
                              cor_with_four_item = c(1, stats::cor(d$nsc3, d$nsc_index, use = "complete.obs"), NA)),
                   file.path(out_dir, "results_nsc_item_check_fit.csv"), row.names = FALSE)
} else cat("  Item columns not found in the model frame:", paste(setdiff(items, names(d)), collapse = ", "), "\n")

# ---- 3. Distance to the nearest urban center ------------------------------------
cat("\n== 3. Distance to the nearest urban center ==\n")
if (length(uc) && "urban_center_nearest_dist_m" %in% names(d)) {
  km <- d$urban_center_nearest_dist_m / 1000
  b  <- stats::coef(m_nsc)[[uc]]
  cat(sprintf("  Distance (km): mean %.2f, SD %.2f, median %.2f, max %.2f; inside a center (0 km): %d of %d\n",
              mean(km), stats::sd(km), stats::median(km), max(km), sum(km == 0), length(km)))
  cat(sprintf("  Linear model: %.3f SD of NSC per SD of distance = %.3f SD per km = %.2f points on the 1-5 scale per km\n",
              b, b / stats::sd(km), b / stats::sd(km) * stats::sd(d$nsc_index)))
  d$uc_band <- cut(km, breaks = c(-Inf, 0, 1, 2, Inf),
                   labels = c("Inside a center", "Within 1 km", "1 to 2 km", "More than 2 km"))
  cat("\n  Unadjusted means by distance band (scores on the 1-5 scale):\n")
  agg <- do.call(rbind, lapply(levels(d$uc_band), function(l) {
    s <- d[d$uc_band == l, ]
    data.frame(band = l, n = nrow(s), NSC = round(mean(s$nsc_index), 2), SWB = round(mean(s$swb_index), 2))
  }))
  print(agg, row.names = FALSE)
  mb <- refit(m_nsc, d, drop = uc, add = "uc_band")
  cat("\n  Full NSC model with bands in place of the linear term (reference: inside a center),\n",
      " in SD of NSC, adjusted for everything else in the model:\n")
  cb <- summary(mb)$coefficients; cb <- cb[grepl("^uc_band", rownames(cb)), , drop = FALSE]
  for (i in seq_len(nrow(cb)))
    cat(sprintf("    %-18s %6.3f%-3s (SE %.3f, p = %.3f)\n", sub("^uc_band", "", rownames(cb)[i]),
                cb[i, 1], stars(cb[i, 4]), cb[i, 2], cb[i, 4]))
  cat(sprintf("    Adjusted R2: bands %.3f, linear term %.3f\n", summary(mb)$adj.r.squared, summary(m_nsc)$adj.r.squared))
  d$uc_sq <- d[[uc]]^2
  mq <- refit(m_nsc, d, add = "uc_sq")
  cq <- summary(mq)$coefficients["uc_sq", ]
  cat(sprintf("\n  Curvature: adding distance squared gives %.3f (p = %.3f).\n", cq[1], cq[4]),
      if (cq[4] < 0.05) "  The relationship is not a straight line; describe it with the bands.\n"
      else "  No evidence against a straight line; the per-km figure is a fair summary.\n")
  far <- which(km > stats::quantile(km, 0.99))
  mt <- refit(m_nsc, d[-far, , drop = FALSE])
  cat(sprintf("  Without the %d respondents farthest from a center (top 1%%): %s\n", length(far), fmt(mt, uc)))
  # the same numbers as tables (band summaries and coefficients; no respondent rows)
  bands <- merge(agg, data.frame(band = sub("^uc_band", "", rownames(cb)), estimate = cb[, 1], std_error = cb[, 2], p_value = cb[, 4]),
                 by = "band", all.x = TRUE, sort = FALSE)
  bands <- bands[match(levels(d$uc_band), bands$band), ]
  names(bands)[names(bands) %in% c("NSC", "SWB")] <- c("mean_nsc", "mean_swb")
  utils::write.csv(bands, file.path(out_dir, "results_urban_center_bands.csv"), row.names = FALSE)
  ct <- summary(mt)$coefficients[uc, ]
  utils::write.csv(data.frame(
    quantity = c("km_mean", "km_sd", "km_median", "km_max", "n_inside", "n", "beta_per_sd", "sd_nsc_per_km", "points_per_km",
                 "adj_r2_bands", "adj_r2_linear", "squared_term", "squared_term_p", "n_trimmed", "beta_trimmed", "beta_trimmed_p"),
    value = c(mean(km), stats::sd(km), stats::median(km), max(km), sum(km == 0), length(km), b, b / stats::sd(km),
              b / stats::sd(km) * stats::sd(d$nsc_index), summary(mb)$adj.r.squared, summary(m_nsc)$adj.r.squared,
              cq[[1]], cq[[4]], length(far), ct[[1]], ct[[4]])),
    file.path(out_dir, "results_urban_center_summary.csv"), row.names = FALSE)
} else cat("  Skipped: urban center distance is not in the model or the frame.\n")

cat("\nWrote", out_txt, "\n")
