# =============================================================================
# 14_region_of_origin.R
# Region of origin of respondents, for Table S16, from the survey itself.
# Nothing here changes any model or any other table; it only prints.
#
#   INPUT : swb_data.csv, results_models.rds (written by 08_models.R)
#   OUTPUT: results_region_of_origin.txt      (the same text that is printed)
#           results_region_of_origin.csv      (Table S16: counts by region only)
#           results_region_of_origin_mapping.csv  (every answer to question 3.9 and
#             the region it was given; for checking on this computer only.
#             It lists individual answers, so keep it with the data and do
#             not share it or commit it.)
#
#   Run from the scripts/ folder:
#     WELLBEING_DIR=/path/to/data Rscript 14_region_of_origin.R
#
# 1. SURVEY. Classifies the answer to question 3.9 ("In which country were you
#    born?") into the U.S. Census Bureau's world regions, for all respondents
#    and for the analytic sample of 304. Answers the script cannot place are
#    printed so they can be added to `manual` below.
# 2. ASIA. Splits Asia into the Census Bureau's four subregions and shows how
#    respondents born in Asia answered the race question, because more
#    respondents were born in Asia than identified their race as Asian.
# 3. ACS. Foreign-born population by region of birth for the six study
#    counties, 2015-2019 ACS five-year table B05006: the same counties and the
#    same ACS vintage as the neighborhood controls. Needs tidycensus and the
#    Census API key already used by 01_geocode_acs.R; skipped if unavailable.
# =============================================================================

if (!exists(".wb_config_loaded")) source("00_config.R")
out_txt <- file.path(out_dir, "results_region_of_origin.txt")
sink(out_txt, split = TRUE)
on.exit(sink(), add = TRUE)

# Answers the patterns below cannot place: add them here as
#   "answer exactly as printed" = "Region"
# with Region one of: "Latin America and Caribbean", "Asia", "Africa",
# "Europe", "Other", or NA to leave the answer out of the table.
manual <- c(
  # "some answer" = "Africa"
)

REGIONS <- c("Latin America and Caribbean", "Asia", "Africa", "Europe", "Other")

# ---- Census Bureau place-of-birth regions, as patterns on a simplified answer --
# (lower case, accents and punctuation removed). English and Spanish names.
pat <- list(
  "US or US territory" = "united states|estados unidos|\\busa\\b|\\beeuu\\b|^u ?s ?a?$|puerto rico|new mexico|nuevo mexico|\\bguam\\b|american samoa|virgin islands",
  "Other|Northern America" = "canada|bermuda|greenland",
  "Other|Oceania" = "australia|new zealand|nueva zelanda|\\bfiji\\b|(?<!american )samoa|\\btonga\\b|papua|micronesia|marshall islands|\\bpalau\\b",
  "Latin America and Caribbean|Mexico" = "mexic|mejic|^mex$",
  "Latin America and Caribbean|Central America" = "guatemal|salvador|hondur|nicarag|costa ?rica|panam|belize|belice|central ?america|centro ?america",
  "Latin America and Caribbean|Caribbean" = "\\bcuba|dominic|haiti|jamaica|trinidad|barbados|bahamas|grenada|lucia|antigua|caribbean|caribe",
  "Latin America and Caribbean|South America" = "colombia|venezuel|ecuador|\\bperu\\b|brazil|brasil|argentin|\\bchile|bolivia|paraguay|uruguay|guyana|surinam|south ?america|sud ?america|sur ?america|latin ?america|latino ?america",
  "Asia|Eastern Asia" = "china|hong kong|taiwan|japan|japon|korea|corea|mongolia|macau",
  "Asia|South Central Asia" = "\\bindia\\b|pakistan|bangladesh|nepal|bhutan|butan|sri lanka|afghan|afgan|\\biran\\b|persia|kazakh|uzbek|kyrgyz|tajik|turkmen|maldiv",
  "Asia|South Eastern Asia" = "viet ?nam|thai|philippin|filipin|indonesia|malaysia|malasia|singap|cambodia|camboya|\\blaos?\\b|burma|myanmar|birmania|timor|brunei",
  "Asia|Western Asia" = "\\biraq|\\birak|syria|siria|lebanon|libano|\\bjordan|israel|palestin|saudi|arabia|yemen|kuwait|qatar|bahrain|\\boman\\b|emirat|\\buae\\b|turkey|turquia|turkiye|armenia|azerbai|georgia|cyprus|chipre",
  "Africa|Africa" = "ethiop|etiop|eritrea|somali|sudan|kenya|kenia|uganda|tanzania|rwanda|ruanda|burundi|congo|\\bdrc\\b|zaire|nigeria|\\bniger\\b|ghana|senegal|\\bmali\\b|(?<!new )(?<!nueva )guinea|sierra leon|liberia|ivory coast|cote d ?ivoire|costa de marfil|\\btogo\\b|benin|burkina|camero|camerun|gambia|mauritania|\\bchad\\b|central african|centroafrican|gabon|angola|zambia|zimbabwe|malawi|mozambi|namibia|botswana|lesotho|eswatini|swaziland|madagascar|mauritius|egypt|egipto|libya|libia|tunisia|tunez|algeria|argelia|morocco|marruecos|djibouti|cape verde|cabo verde|africa",
  "Europe|Europe" = "united kingdom|\\buk\\b|england|inglaterra|scotland|escocia|wales|britain|ireland|irlanda|german|alemania|france|francia|spain|espana|italy|italia|portugal|netherlands|holland|holanda|belgium|belgica|switzerland|suiza|austria\\b|sweden|suecia|norway|noruega|denmark|dinamarca|finland|finlandia|iceland|islandia|poland|polonia|czech|checa|slovak|hungary|hungria|romania|rumania|bulgaria|greece|grecia|serbia|croatia|croacia|bosnia|albania|macedonia|kosovo|slovenia|montenegro|ukrain|ucrania|russia|rusia|belarus|moldova|lithuania|lituania|latvia|estonia|europe|europa"
)

# Accented letters are handled whatever the computer's language setting is.
for (loc in c("en_US.UTF-8", "C.UTF-8")) if (!l10n_info()[["UTF-8"]]) suppressWarnings(Sys.setlocale("LC_CTYPE", loc))
ACC <- c("\u00e1" = "a", "\u00e9" = "e", "\u00ed" = "i", "\u00f3" = "o", "\u00fa" = "u", "\u00fc" = "u", "\u00f1" = "n",
         "\u00c1" = "a", "\u00c9" = "e", "\u00cd" = "i", "\u00d3" = "o", "\u00da" = "u", "\u00dc" = "u", "\u00d1" = "n",
         "\u00f4" = "o", "\u00e8" = "e", "\u00e7" = "c", "\u00e3" = "a", "\u00ea" = "e", "\u00e2" = "a", "\u00f6" = "o")
simplify <- function(x) {
  x <- enc2utf8(x)
  for (a in names(ACC)) x <- gsub(a, ACC[[a]], x, fixed = TRUE)
  y <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "")
  bad <- is.na(y) & !is.na(x)
  if (any(bad)) y[bad] <- iconv(x[bad], from = "latin1", to = "ASCII//TRANSLIT", sub = "")
  y <- tolower(y)
  y <- gsub("[^a-z ]", " ", gsub("['`^~\"]", "", y))   # macOS writes accents as extra marks
  trimws(gsub(" +", " ", y))
}
classify <- function(raw) {
  s <- simplify(raw)
  out <- data.frame(answer = raw, simplified = s, group = NA_character_, note = "", stringsAsFactors = FALSE)
  for (i in seq_along(raw)) {
    if (is.na(raw[i]) || !nzchar(s[i])) { out$note[i] <- "blank"; next }
    if (raw[i] %in% names(manual)) { out$group[i] <- paste0(manual[[raw[i]]], "|manual"); out$note[i] <- "manual"; next }
    hit <- names(pat)[vapply(pat, function(p) grepl(p, s[i], perl = TRUE), logical(1))]
    reg <- unique(sub("\\|.*$", "", hit))
    if (length(reg) == 1) out$group[i] <- hit[1]
    else out$note[i] <- if (length(reg) == 0) "not placed" else paste("more than one region:", paste(reg, collapse = " / "))
  }
  out$region    <- sub("\\|.*$", "", out$group)
  out$subregion <- sub("^.*\\|", "", out$group)
  out$region[out$region %in% c("US or US territory", "NA")] <- NA
  out
}
pct <- function(n) if (sum(n)) 100 * n / sum(n) else n * NA

# ---- survey -------------------------------------------------------------------
cat("\n== 1. Region of origin in the survey ==\n")
sv <- file.path(out_dir, "swb_data.csv")
if (!file.exists(sv)) stop("swb_data.csv not found in ", out_dir)
raw <- utils::read.csv(sv, check.names = FALSE, colClasses = "character", encoding = "UTF-8")
names(raw) <- gsub("_+$", "", gsub("[^a-z0-9]+", "_", tolower(names(raw))))
idc <- grep("^response_?id$", names(raw), value = TRUE)[1]
if (is.na(idc)) stop("No response ID column found in swb_data.csv.")
if (!"q3_9" %in% names(raw)) stop("Question 3.9 (column Q3.9) not found in swb_data.csv. Columns starting q3: ",
                                  paste(grep("^q3", names(raw), value = TRUE), collapse = ", "))
cat("  Question text stored with the column:", gsub("\\s+", " ", raw$q3_9[1]), "\n")
raw <- raw[!is.na(raw[[idc]]) & nzchar(raw[[idc]]) & !raw[[idc]] %in% c("Response ID", "response_id") &
           !grepl("^\\{", raw[[idc]]), , drop = FALSE]
cat(sprintf("  Respondents in swb_data.csv: %d (the paper reports 381)\n", nrow(raw)))

rds <- file.path(out_dir, "results_models.rds")
if (!file.exists(rds)) stop("results_models.rds not found in ", out_dir, ": run 08_models.R first.")
d <- readRDS(rds)$frame
idd <- grep("^response_?id$", names(d), value = TRUE)[1]
if (!is.na(idd)) {
  raw$analytic <- raw[[idc]] %in% as.character(d[[idd]])
} else if ("respondent_row_id" %in% names(d)) {
  raw$analytic <- seq_len(nrow(raw)) %in% d$respondent_row_id      # row order of script 01
} else stop("The model frame has neither a response ID nor respondent_row_id, so the analytic sample cannot be identified.")
cat(sprintf("  Of these, in the analytic sample: %d (the paper reports 304)\n", sum(raw$analytic)))
if (sum(raw$analytic) != nrow(d)) cat("  NOTE: this does not match the model frame (", nrow(d), "rows ); check before using the table.\n")

cl <- classify(raw$q3_9)
raw$region <- cl$region; raw$subregion <- cl$subregion

tab <- function(keep) {
  n <- vapply(REGIONS, function(r) sum(raw$region[keep] == r, na.rm = TRUE), numeric(1))
  data.frame(region = REGIONS, n = n, pct = round(pct(n), 1), row.names = NULL)
}
ta <- tab(raw$analytic); tf <- tab(rep(TRUE, nrow(raw)))
cat("\n  Region                         Analytic sample      All respondents\n")
for (i in seq_along(REGIONS))
  cat(sprintf("  %-30s %4d  (%5.1f%%)       %4d  (%5.1f%%)\n", REGIONS[i], ta$n[i], ta$pct[i], tf$n[i], tf$pct[i]))
cat(sprintf("  %-30s %4d                 %4d\n", "Classified (denominator)", sum(ta$n), sum(tf$n)))
left <- function(keep) c(blank = sum(cl$note[keep] == "blank"),
                         us = sum(cl$group[keep] == "US or US territory", na.rm = TRUE),
                         open = sum(grepl("^not placed|^more than one", cl$note[keep])),
                         hand = sum(cl$note[keep] == "manual" & is.na(cl$region[keep])))
la <- left(raw$analytic); lf <- left(rep(TRUE, nrow(raw)))
cat(sprintf("  %-30s %4d                 %4d\n", "No answer", la[["blank"]], lf[["blank"]]))
cat(sprintf("  %-30s %4d                 %4d\n", "U.S. or U.S. territory", la[["us"]], lf[["us"]]))
cat(sprintf("  %-30s %4d                 %4d\n", "Not placed by the script", la[["open"]], lf[["open"]]))
if (lf[["hand"]] > 0) cat(sprintf("  %-30s %4d                 %4d\n", "Left out by hand", la[["hand"]], lf[["hand"]]))
cat("  'Other' is Northern America (Canada, Bermuda) and Oceania, as in the Census Bureau's regions.\n")

open_ans <- cl[grepl("^not placed|^more than one", cl$note), c("answer", "note")]
if (nrow(open_ans)) {
  cat("\n  Answers not placed (add each to `manual` at the top of the script, then run again):\n")
  u <- stats::aggregate(list(n = rep(1, nrow(open_ans))), open_ans, sum)
  for (i in seq_len(nrow(u))) cat(sprintf("    \"%s\"  x%d  [%s]\n", u$answer[i], u$n[i], u$note[i]))
} else cat("\n  Every answer was placed.\n")

mp <- stats::aggregate(list(n_all = rep(1, nrow(cl)), n_analytic = as.numeric(raw$analytic)),
                       list(answer = ifelse(is.na(cl$answer), "", cl$answer), region = ifelse(is.na(cl$region), "", cl$region),
                            subregion = ifelse(is.na(cl$subregion), "", cl$subregion), note = cl$note), sum)
utils::write.csv(mp[order(mp$region, -mp$n_all), ], file.path(out_dir, "results_region_of_origin_mapping.csv"), row.names = FALSE)

# ---- Asia ---------------------------------------------------------------------
cat("\n== 2. Respondents born in Asia ==\n")
asia <- !is.na(raw$region) & raw$region == "Asia"
subs <- c("Eastern Asia", "South Central Asia", "South Eastern Asia", "Western Asia", "manual")
cat("  Census subregion               Analytic sample      All respondents\n")
for (s in subs) {
  a <- sum(asia & raw$subregion == s & raw$analytic); f <- sum(asia & raw$subregion == s)
  if (f > 0) cat(sprintf("  %-30s %4d                 %4d\n", if (s == "manual") "Placed by hand" else s, a, f))
}
cat("  Western Asia is the Middle East (Iraq, Syria, Jordan and others); the Census Bureau counts it,\n",
    "  and Afghanistan and Iran (South Central Asia), as Asia.\n")
if ("q3_6" %in% names(raw)) {
  race_lab <- c("0" = "African American", "1" = "Pacific Islander, Filipino, Hawaiian", "2" = "Asian",
                "3" = "Native American", "4" = "White", "5" = "Other")
  rc <- trimws(raw$q3_6); rc[is.na(rc) | !nzchar(rc)] <- "(no answer)"
  lab <- ifelse(rc %in% names(race_lab), paste0(rc, " = ", race_lab[rc]), rc)
  cat("\n  Race reported by respondents born in Asia (codes in questionnaire order; White = 4 as in the models):\n")
  tb <- table(lab[asia], ifelse(raw$analytic[asia], "analytic", "not analytic"))
  for (r in rownames(tb)) cat(sprintf("    %-42s analytic %3d   all %3d\n", r,
      if ("analytic" %in% colnames(tb)) tb[r, "analytic"] else 0L, sum(tb[r, ])))
  cat(sprintf("  All respondents who reported their race as Asian (code 2): analytic %d, all %d\n",
              sum(rc == "2" & raw$analytic), sum(rc == "2")))
} else cat("  Race column q3_6 not found, so the comparison with race is skipped.\n")

# ---- ACS ----------------------------------------------------------------------
cat("\n== 3. Foreign-born population of the six study counties, ACS 2015-2019 (table B05006) ==\n")
acs <- tryCatch({
  if (!requireNamespace("tidycensus", quietly = TRUE)) stop("tidycensus is not installed")
  cty <- if (exists("WB_METRO_COUNTIES")) WB_METRO_COUNTIES else c("Denver", "Adams", "Arapahoe", "Jefferson", "Douglas", "Broomfield")
  g <- suppressMessages(tidycensus::get_acs(geography = "county", state = "CO", county = cty, table = "B05006",
                                            year = 2019, survey = "acs5", cache_table = TRUE))
  if (length(unique(g$GEOID)) != 6) stop("expected six counties, got ", length(unique(g$GEOID)))
  v <- suppressMessages(tidycensus::load_variables(2019, "acs5", cache = TRUE))
  v <- v[grepl("^B05006_", v$name), ]
  lab <- gsub(":", "", v$label)
  want <- c(Total = "Estimate!!Total", Europe = "Estimate!!Total!!Europe", Asia = "Estimate!!Total!!Asia",
            Africa = "Estimate!!Total!!Africa", Oceania = "Estimate!!Total!!Oceania",
            LatAm = "Estimate!!Total!!Americas!!Latin America", NorthAm = "Estimate!!Total!!Americas!!Northern America")
  code <- vapply(want, function(w) { k <- v$name[lab == w]; if (length(k) != 1) stop("label not found once: ", w); k }, character(1))
  tot <- vapply(code, function(k) sum(g$estimate[g$variable == k]), numeric(1))
  if (abs(sum(tot[-1]) - tot[["Total"]]) > 0) stop("regions do not add up to the total (", sum(tot[-1]), " vs ", tot[["Total"]], ")")
  n <- c(tot[["LatAm"]], tot[["Asia"]], tot[["Africa"]], tot[["Europe"]], tot[["Oceania"]] + tot[["NorthAm"]])
  list(n = n, pct = round(pct(n), 1), total = tot[["Total"]], codes = code)
}, error = function(e) { cat("  Skipped:", conditionMessage(e), "\n"); NULL })

if (!is.null(acs)) {
  cat(sprintf("  Foreign-born residents: %s. Variables: %s\n", format(acs$total, big.mark = ","),
              paste(names(acs$codes), acs$codes, sep = " ", collapse = "; ")))
  cat("\n== Table S16 with these numbers ==\n")
  cat("  Region                         Analytic n   Analytic %   All n   All %   ACS %   Analytic minus ACS\n")
  for (i in seq_along(REGIONS))
    cat(sprintf("  %-30s %8d   %8.1f   %6d   %5.1f   %5.1f   %+8.1f\n", REGIONS[i], ta$n[i], ta$pct[i], tf$n[i], tf$pct[i],
                acs$pct[i], ta$pct[i] - acs$pct[i]))
  cat("  ACS: all foreign-born residents of Adams, Arapahoe, Broomfield, Denver, Douglas and Jefferson counties,\n",
      "  2015-2019 five-year estimates, table B05006 (all ages; the survey is of adults).\n")
}
# Table S16 as a table: counts and percentages by region (no respondent rows)
utils::write.csv(data.frame(
  region = c(REGIONS[1:4], "Northern America and Oceania"),
  analytic_n = ta$n, analytic_pct = ta$pct, all_n = tf$n, all_pct = tf$pct,
  acs_pct = if (!is.null(acs)) acs$pct else NA, difference = if (!is.null(acs)) ta$pct - acs$pct else NA),
  file.path(out_dir, "results_region_of_origin.csv"), row.names = FALSE)
utils::write.csv(data.frame(
  quantity = c("classified_analytic", "classified_all", "no_answer_analytic", "no_answer_all", "us_recorded_analytic", "us_recorded_all",
               "western_asia_analytic", "western_asia_all", "acs_foreign_born"),
  value = c(sum(ta$n), sum(tf$n), la[["blank"]], lf[["blank"]], la[["us"]], lf[["us"]],
            sum(asia & raw$subregion == "Western Asia" & raw$analytic), sum(asia & raw$subregion == "Western Asia"),
            if (!is.null(acs)) acs$total else NA)),
  file.path(out_dir, "results_region_of_origin_notes.csv"), row.names = FALSE)
cat("\nWrote", out_txt, "\n")
