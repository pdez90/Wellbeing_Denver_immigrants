# =============================================================================
# 15_respondent_map.R
# Figure 2 of the paper: where the 304 respondents of the analytic sample live,
# as counts per census tract, with the regional urban centers outlined.
#
#   INPUT : results_models.rds (written by 08_models.R)
#           urban_centers_2019/urban_centers_2019.shp (optional; outlined if found)
#           census geography from tigris (cached after the first download)
#   OUTPUT: figures/Figure2_respondents_by_tract.png (600 dpi) and .pdf
#           figures/Figure2_counts_by_class.csv
#
#   Run from the scripts/ folder:
#     WELLBEING_DIR=/path/to/data Rscript 15_respondent_map.R
#
# DISCLOSURE. Individual residential locations are never plotted. Respondents
# are shown only as binned counts per census tract, and tracts with one or two
# respondents are pooled into the lowest class.
# =============================================================================

if (!exists(".wb_config_loaded")) source("00_config.R")
wb_require(c("sf", "tigris"))
options(tigris_use_cache = TRUE)
sf::sf_use_s2(FALSE)

fig_dir <- file.path(out_dir, "figures")
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)

rds <- file.path(out_dir, "results_models.rds")
if (!file.exists(rds)) stop("results_models.rds not found in ", out_dir, ": run 08_models.R first.")
d <- readRDS(rds)$frame
if (!"tract_geoid" %in% names(d)) stop("The model frame has no tract_geoid column, so tracts cannot be counted.")
geoid <- if (exists("clean_geoid")) clean_geoid(d$tract_geoid, 11) else
  formatC(suppressWarnings(as.numeric(d$tract_geoid)), width = 11, format = "f", digits = 0, flag = "0")
if (anyNA(geoid)) stop(sum(is.na(geoid)), " respondents in the model frame have no tract.")
cat(sprintf("Analytic sample: %d respondents in %d census tracts\n", length(geoid), length(unique(geoid))))

# ---- geography ------------------------------------------------------------------
METRO <- if (exists("WB_METRO_COUNTIES")) WB_METRO_COUNTIES else
  c("Denver", "Adams", "Arapahoe", "Jefferson", "Douglas", "Broomfield")
CRS <- 26913                                   # NAD83 / UTM 13N, metres
co  <- tigris::counties(state = "CO", cb = TRUE, year = 2019, progress_bar = FALSE)
tr  <- tigris::tracts(state = "CO", cb = TRUE, year = 2019, progress_bar = FALSE)
metro <- sf::st_transform(co[co$NAME %in% METRO, ], CRS)
tr    <- sf::st_transform(tr, CRS)

cnt <- table(geoid)
tr_study <- tr[tr$GEOID %in% names(cnt), ]
if (nrow(tr_study) != length(cnt))
  stop(length(cnt) - nrow(tr_study), " tracts in the model frame were not found in the 2019 tract boundaries.")
tr_study$respondents <- as.integer(cnt[tr_study$GEOID])

# counts of one and two are pooled, so no tract is shown with an exact small count
brk_lab <- c("1-2", "3-5", "6-10", "More than 10")
fills   <- c("#DCE6EA", "#A9C0CC", "#4E7D93", "#1F4E5F")
cls <- cut(tr_study$respondents, breaks = c(0, 2, 5, 10, Inf), labels = brk_lab)
tr_study$fill <- fills[as.integer(cls)]
tab <- data.frame(class = brk_lab,
                  tracts = as.integer(table(cls)),
                  respondents = as.integer(tapply(tr_study$respondents, cls, sum)))
tab$respondents[is.na(tab$respondents)] <- 0L
utils::write.csv(tab, file.path(fig_dir, "Figure2_counts_by_class.csv"), row.names = FALSE)
cat("\nRespondents per tract:\n"); print(tab, row.names = FALSE)
stopifnot(sum(tab$respondents) == length(geoid))

# regional urban centers (outlines only)
uc_path <- file.path(out_dir, "urban_centers_2019", "urban_centers_2019.shp")
uc <- tryCatch(if (file.exists(uc_path)) sf::st_transform(sf::st_make_valid(sf::st_read(uc_path, quiet = TRUE)), CRS) else NULL,
               error = function(e) { cat("Urban centers not drawn:", conditionMessage(e), "\n"); NULL })
if (is.null(uc)) cat("\nNOTE: urban center boundaries not found at", uc_path, "; the map is drawn without them.\n") else
  cat(sprintf("\nUrban centers outlined: %d\n", nrow(uc)))

# ---- extent: the tracts with respondents, plus a margin ----------------------------
bb <- sf::st_bbox(tr_study); m <- 4000
ext <- sf::st_as_sfc(sf::st_bbox(c(xmin = bb[["xmin"]] - m, ymin = bb[["ymin"]] - m,
                                  xmax = bb[["xmax"]] + m, ymax = bb[["ymax"]] + m), crs = sf::st_crs(CRS)))
eb <- sf::st_bbox(ext)
INK <- "#1A1A1A"; MUTE <- "#6B6B6B"; UC <- "#B5532A"

# canvas: the map, plus a blank strip on the right for the legend and scale bar,
# so that neither can cover a tract
strip <- 0.30 * (eb[["xmax"]] - eb[["xmin"]])
can <- sf::st_as_sfc(sf::st_bbox(c(xmin = eb[["xmin"]], ymin = eb[["ymin"]], xmax = eb[["xmax"]] + strip, ymax = eb[["ymax"]]),
                                 crs = sf::st_crs(CRS)))
halo <- function(x, y, lab, ...) {
  for (a in seq(0, 2 * pi, length.out = 13)[-13])
    text(x + 180 * cos(a), y + 180 * sin(a), lab, col = "#FFFFFF", ...)
  text(x, y, lab, col = MUTE, ...)
}
draw <- function() {
  par(mar = c(0.2, 0.2, 0.2, 0.2), family = "sans", xaxs = "i", yaxs = "i")
  plot(can, col = "#FFFFFF", border = NA, reset = FALSE)
  plot(sf::st_geometry(metro), col = "#F6F4EF", border = NA, add = TRUE)
  plot(sf::st_geometry(tr_study), col = tr_study$fill, border = "#FFFFFF", lwd = 0.3, add = TRUE)
  plot(sf::st_geometry(metro), col = NA, border = "#8A8A8A", lwd = 0.8, add = TRUE)
  if (!is.null(uc)) plot(sf::st_geometry(uc), col = NA, border = UC, lwd = 1.0, add = TRUE)
  # county names, placed inside the visible part of each county
  vis <- suppressWarnings(sf::st_intersection(metro[, "NAME"], ext))
  if (nrow(vis)) {
    pt <- suppressWarnings(sf::st_coordinates(sf::st_point_on_surface(sf::st_geometry(vis))))
    halo(pt[, 1], pt[, 2], toupper(vis$NAME), cex = 0.55, font = 2)
  }
  # blank the strip, frame the map, then legend and scale bar in the strip
  rect(eb[["xmax"]], eb[["ymin"]] - 1e5, eb[["xmax"]] + strip + 1e5, eb[["ymax"]] + 1e5, col = "#FFFFFF", border = NA)
  rect(eb[["xmin"]], eb[["ymin"]], eb[["xmax"]], eb[["ymax"]], col = NA, border = "#B0B0B0", lwd = 0.8)
  lx <- eb[["xmax"]] + 0.06 * strip
  lab <- c(brk_lab, if (!is.null(uc)) "Urban center")
  legend(x = lx, y = eb[["ymax"]], xjust = 0, yjust = 1, legend = lab, pch = 22, pt.cex = 1.7, cex = 0.75,
         pt.bg = c(fills, if (!is.null(uc)) NA), col = c(rep("#8E8E8E", 4), if (!is.null(uc)) UC),
         pt.lwd = c(rep(0.6, 4), if (!is.null(uc)) 1.4), bty = "n", y.intersp = 1.25,
         title = "Respondents\nper census tract", title.adj = 0)
  y0 <- eb[["ymin"]] + 0.05 * (eb[["ymax"]] - eb[["ymin"]]); x0 <- lx + 0.04 * strip
  segments(x0, y0, x0 + 10000, y0, lwd = 3, lend = 1, col = INK)
  text(x0 + 5000, y0, "10 km", pos = 3, cex = 0.7, col = INK)
}

w <- 7.0; h <- w * (eb[["ymax"]] - eb[["ymin"]]) / (eb[["xmax"]] + strip - eb[["xmin"]])
png_file <- file.path(fig_dir, "Figure2_respondents_by_tract.png")
ok <- tryCatch({ grDevices::png(png_file, width = w, height = h, units = "in", res = 600, type = "cairo", bg = "white"); TRUE },
               error = function(e) FALSE, warning = function(w) FALSE)
if (!ok) grDevices::png(png_file, width = w, height = h, units = "in", res = 600, bg = "white")
draw(); invisible(grDevices::dev.off())
grDevices::pdf(file.path(fig_dir, "Figure2_respondents_by_tract.pdf"), width = w, height = h)
draw(); invisible(grDevices::dev.off())

cat(sprintf(paste0("\nCaption: Figure 2. Census tracts of residence of the analytic sample (n = %d respondents in %d tracts)%s. ",
                   "Tracts are shaded by number of respondents; tracts with one or two respondents are pooled, and individual ",
                   "residential locations are not shown.\n"),
            length(geoid), nrow(tr_study),
            if (!is.null(uc)) ", with regional urban centers designated by the Denver Regional Council of Governments outlined" else ""))
cat("\nWrote", png_file, "\n")
