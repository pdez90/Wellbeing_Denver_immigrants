# =============================================================================
# check_reproduction.R
# Does a re-run reproduce the tables shipped with the repository?
#
#   INPUT : the tables in ../app/data (the aggregate results the explorer
#           displays), and the same tables in the data folder after a run of
#           08-15
#   OUTPUT: a printed report; exit status 1 if any table differs or is missing
#
#   Run from the scripts/ folder, after run_all.R:
#     WELLBEING_DIR=/path/to/data Rscript check_reproduction.R
#
# Numbers are compared to a tolerance of 1e-6 and text exactly.
# =============================================================================

if (!exists(".wb_config_loaded")) source("00_config.R")

ref_dir <- file.path("..", "app", "data")
if (!dir.exists(ref_dir)) stop("check_reproduction.R: ", ref_dir, " not found; run this from the scripts/ folder.")
TOL <- 1e-6

ref_files <- list.files(ref_dir, pattern = "\\.csv$")
# model output is written to the data folder, formatted tables to results_tables/
find_new <- function(f) {
  cand <- c(file.path(out_dir, f), file.path(out_dir, "results_tables", f))
  cand[file.exists(cand)][1]
}
read_tab <- function(p) utils::read.csv(p, check.names = FALSE, stringsAsFactors = FALSE,
                                        colClasses = "character", na.strings = character(0), encoding = "UTF-8")
compare <- function(a, b) {
  if (!identical(names(a), names(b))) return("column names differ")
  if (nrow(a) != nrow(b)) return(sprintf("row count differs (%d shipped, %d re-run)", nrow(a), nrow(b)))
  worst <- 0; bad <- character(0)
  for (j in names(a)) {
    x <- a[[j]]; y <- b[[j]]
    same <- x == y
    if (all(same)) next
    xn <- suppressWarnings(as.numeric(x[!same])); yn <- suppressWarnings(as.numeric(y[!same]))
    if (anyNA(xn) || anyNA(yn)) { bad <- c(bad, sprintf("%s (text, %d cells)", j, sum(!same))); next }
    d <- max(abs(xn - yn) / pmax(1, abs(xn)))
    worst <- max(worst, d)
    if (d > TOL) bad <- c(bad, sprintf("%s (largest difference %.3g)", j, d))
  }
  if (length(bad)) return(paste("differs in:", paste(bad, collapse = "; ")))
  if (worst > 0) sprintf("OK (largest numeric difference %.1e)", worst) else "OK (identical)"
}

res <- vapply(ref_files, function(f) {
  p <- find_new(f)
  if (is.na(p)) return("MISSING from the data folder")
  compare(read_tab(file.path(ref_dir, f)), read_tab(p))
}, character(1))

cat("\nRe-run compared with the tables in app/data\n", strrep("-", 78), "\n", sep = "")
for (f in ref_files) cat(sprintf("  %-42s %s\n", f, res[[f]]))
ok <- grepl("^OK", res)
cat(strrep("-", 78), "\n", sprintf("%d of %d tables reproduced.\n", sum(ok), length(ok)), sep = "")
if (!all(ok)) quit(status = 1)
