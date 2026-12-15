# =============================================================================
# app/app.R
# Interactive companion to "Neighborhood Built Environments, Subjective
# Well-Being, and Neighborhood Social Connectedness among Immigrants in
# Metropolitan Denver, Colorado".
#
#   shiny::runApp("app")            # after app/prepare_app_data.R has run
#
# Reads only aggregate outputs (see app/data/MANIFEST.md). No respondent row
# is loaded; the map shows respondents per census tract in classes, with one
# and two pooled, and public area-level measures.
# =============================================================================

suppressPackageStartupMessages({
  library(shiny); library(dplyr); library(readr); library(ggplot2); library(DT); library(sf)
})
HAS_LEAFLET <- requireNamespace("leaflet", quietly = TRUE)
if (HAS_LEAFLET) suppressPackageStartupMessages(library(leaflet))

D   <- function(...) file.path("data", ...)
has <- function(f) file.exists(D(f))
rd  <- function(f, ...) readr::read_csv(D(f), show_col_types = FALSE, ...)
opt <- function(f, ...) if (has(f)) rd(f, ...) else NULL
txt <- function(f) if (has(f)) rd(f, col_types = cols(.default = "c")) else NULL

# ---- data ---------------------------------------------------------------
co   <- rd("results_coefficients.csv")
fit  <- rd("results_model_fit.csv")
smt  <- opt("results_summary.csv")
S    <- function(q, default = NA_real_) { v <- if (is.null(smt)) NA else smt$value[match(q, smt$quantity)]; if (is.na(v)) default else v }
vif  <- opt("results_vif.csv")
buf  <- opt("results_buffer_sensitivity.csv")
ses  <- opt("results_standard_errors.csv")
mmt  <- opt("results_robust_mm.csv")
bt   <- opt("results_bootstrap.csv")
mini <- txt("TableS15_minimum_items.csv")
t1   <- txt("Table2_sample_characteristics.csv")
ts1  <- txt("TableS1_variable_table.csv")
ts2  <- txt("TableS2_neighborhood_descriptives.csv")
item <- opt("results_nsc_item_check.csv"); item_fit <- opt("results_nsc_item_check_fit.csv")
bands <- opt("results_urban_center_bands.csv"); ucs <- opt("results_urban_center_summary.csv")
U <- function(q) if (is.null(ucs)) NA_real_ else ucs$value[match(q, ucs$quantity)]
roo <- opt("results_region_of_origin.csv"); roo_n <- opt("results_region_of_origin_notes.csv")
R <- function(q) if (is.null(roo_n)) NA_real_ else roo_n$value[match(q, roo_n$quantity)]
geo <- if (has("geo.rds")) readRDS(D("geo.rds")) else NULL

OUTCOME <- c(swb = "Subjective well-being", nsc = "Neighborhood social connectedness", belong1 = "Single belonging item")
SWB_COL <- "#A5243D"; NSC_COL <- "#1F4E5F"
OC_COL  <- setNames(c(SWB_COL, NSC_COL), OUTCOME[c("swb", "nsc")])
OC_SHP  <- setNames(c(21, 24), OUTCOME[c("swb", "nsc")])
DOMAIN <- c(density_location = "Density, location and urban form", transport_infra = "Transportation infrastructure",
            green_space = "Green space", safety_env = "Safety and environmental quality")
CTRL_N <- "Neighborhood demographic controls"; CTRL_I <- "Individual characteristics"
VARIANT <- c(with_downtown = "Distance to downtown Denver added", ped_crash = "Pedestrian in place of all-crash density",
             one_per_domain = "One representative measure per domain", domain_pc = "First principal component of each domain",
             resdiv = "Tract residential diversity added to the controls",
             rail_dist = "Distance to nearest rail station in place of the 800 m indicator",
             belong1 = "Single belonging item as the connectedness outcome")
VARIANT <- VARIANT[paste0("full_", names(VARIANT)) %in% co$block]

N <- S("n_common_sample", max(fit$n))
label_of <- setNames(co$label, co$term)[!duplicated(co$term)]
lab <- function(t) ifelse(is.na(label_of[t]), t, label_of[t])
stars <- function(p) ifelse(is.na(p), "", ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .10, "+", "")))))
fmt  <- function(x, d = 3) ifelse(is.na(x), "", formatC(x, digits = d, format = "f"))
pfmt <- function(p) ifelse(is.na(p), "", ifelse(p < .001, "<0.001", formatC(p, digits = 3, format = "f")))
cell <- function(b, se, p) ifelse(is.na(b), "", paste0(fmt(b), stars(p), " (", fmt(se), ")"))
STAR_NOTE <- "+ p < 0.10, * p < 0.05, ** p < 0.01, *** p < 0.001. Standard errors in parentheses."
UNIT_NOTE <- "Outcomes, built environment measures and neighborhood controls are in standard deviation units of the analytic sample; the rail station indicator and the individual indicators are 0/1."
sigfill <- function(sig, grp) ifelse(sig, as.character(grp), NA_character_)
theme_app <- function() theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        legend.position = "bottom", plot.title.position = "plot")
dt <- function(d, page = 40, dom = "t", scroll = FALSE)
  datatable(d, rownames = FALSE, width = "100%", class = "compact stripe",
            options = list(pageLength = page, dom = dom, scrollX = scroll, ordering = FALSE))
missing_note <- function(f) p(class = "note", paste0(f, " not found; run app/prepare_app_data.R."))

# residual degrees of freedom of each model, for intervals at a chosen level
fit$df <- fit$n - fit$k - 1
co <- co %>% left_join(fit %>% select(model, frame, df), by = c("model", "frame"))
main <- co %>% filter(frame == "main", term != "(Intercept)")
full <- main %>% filter(block == "full")
group_choices <- c("Built environment, all four domains" = "nbe", setNames(unname(DOMAIN), unname(DOMAIN)), setNames(CTRL_N, CTRL_N), setNames(CTRL_I, CTRL_I))

fit_wide <- fit %>% filter(frame == "main") %>%
  mutate(Model = case_when(block == "controls" ~ "Controls only", block == "full" ~ "Full model (all 14 measures)",
                           TRUE ~ paste0("Controls + ", tolower(DOMAIN[block]))),
         ord = match(block, c("controls", names(DOMAIN), "full"))) %>% arrange(ord)
fit_tab <- data.frame(Model = unique(fit_wide$Model), check.names = FALSE)
for (oc in c("swb", "nsc")) fit_tab[[paste0("Adj. R\u00b2, ", c(swb = "SWB", nsc = "NSC")[[oc]])]] <-
  fmt(fit_wide$adj_r2[fit_wide$outcome == oc][match(fit_tab$Model, fit_wide$Model[fit_wide$outcome == oc])])

fig <- function(f, max_w = 1000) if (file.exists(file.path("www", f))) img(src = f, style = sprintf("width:100%%; max-width:%dpx; margin-top:10px;", max_w))

# ---- UI -----------------------------------------------------------------
ui <- navbarPage(
  title = "Neighborhood built environments, well-being and social connectedness: Denver immigrant survey",
  id = "nav", collapsible = TRUE,
  header = tags$head(tags$style(HTML("
    .note { color:#555; font-size: 0.92em; max-width: 62em; }
    .navbar { margin-bottom: 14px; }
    .container-fluid { max-width: 1500px; }
    table.dataTable td, table.dataTable th { font-size: 0.9em; }
    table.dataTable td:first-child { white-space: pre-wrap; }
    h4 { margin-top: 18px; }"))),

  tabPanel("Overview",
    fluidRow(column(7,
      h3("What this is"),
      p(class = "note", "An interactive companion to the paper. Every number is read from the files the analysis code writes; nothing is computed on individual responses in this app, and no respondent-level data is loaded. Code: github.com/pdez90/Wellbeing_Denver_immigrants."),
      h4("Design"),
      tags$ul(
        tags$li(sprintf("%s foreign-born adults were surveyed in metropolitan Denver in 2019. The models use one analytic sample of %s respondents with a geocoded residence, both outcomes, and every control and built environment measure.",
                        format(S("n_surveyed", 381), big.mark = ","), format(N, big.mark = ","))),
        tags$li(sprintf("Two outcomes, modelled in parallel: subjective well-being (SWB; six items, Cronbach's alpha %.2f) and neighborhood social connectedness (NSC; four items, alpha %.2f). They correlate at r = %.2f.",
                        S("alpha_swb"), S("alpha_nsc"), S("cor_swb_nsc"))),
        tags$li("Fourteen neighborhood built environment measures in four domains: density, location and urban form; transportation infrastructure; green space; safety and environmental quality. They are measured in 800 m buffers around the residence or at the census block group or tract."),
        tags$li("Every model adjusts for fifteen individual characteristics and four neighborhood demographic controls."),
        tags$li("For each outcome: a controls-only model, four models that add one domain at a time, and a full model with all fourteen measures. The full models are the main results.")),
      h4("Built environment coefficients, full models"),
      fig("Figure3_coefficients.png", 900),
      p(class = "note", "Circles: subjective well-being. Triangles: neighborhood social connectedness. Thick bars are 90% and thin bars 95% confidence intervals; filled markers are p < 0.05.")
    ), column(5,
      h4("Model fit"),
      DTOutput("fit_tbl"),
      p(class = "note", sprintf("Adjusted R\u00b2 of ordinary least squares models, n = %s in every model.", format(N, big.mark = ",")))
    ))
  ),

  tabPanel("Full models",
    sidebarLayout(
      sidebarPanel(width = 3,
        selectInput("grp", "Predictors", choices = group_choices),
        checkboxGroupInput("outc", "Outcome", choices = setNames(c("swb", "nsc"), OUTCOME[c("swb", "nsc")]), selected = c("swb", "nsc")),
        checkboxInput("ci90", "Show 90% instead of 95% intervals", FALSE),
        p(class = "note", "Coefficients from the full models, which include all fourteen built environment measures and every control. Filled markers: p < 0.05."),
        p(class = "note", UNIT_NOTE)),
      mainPanel(width = 9, plotOutput("full_plot", height = "560px"), h4("Coefficients"), DTOutput("full_tbl"), p(class = "note", STAR_NOTE))
    )
  ),

  tabPanel("Domain models",
    sidebarLayout(
      sidebarPanel(width = 3,
        selectInput("dom", "Domain", choices = setNames(names(DOMAIN), DOMAIN)),
        p(class = "note", "Each domain's measures are shown as estimated when that domain alone is added to the controls (hollow outline) and in the full model with all four domains (solid outline). Filled markers: p < 0.05."),
        uiOutput("dom_fit")),
      mainPanel(width = 9, plotOutput("dom_plot", height = "460px"), h4("Coefficients"), DTOutput("dom_tbl"), p(class = "note", STAR_NOTE))
    )
  ),

  tabPanel("Specification variants",
    sidebarLayout(
      sidebarPanel(width = 3,
        if (length(VARIANT)) selectInput("variant", "Variant", choices = setNames(names(VARIANT), VARIANT)),
        p(class = "note", "Each variant changes one thing in the full model. The table sets it beside the main result, on the same respondents.")),
      mainPanel(width = 9, DTOutput("var_cmp"), p(class = "note", STAR_NOTE))
    )
  ),

  tabPanel("Robustness",
    radioButtons("rob_oc", NULL, choices = setNames(c("swb", "nsc"), OUTCOME[c("swb", "nsc")]), inline = TRUE),
    tabsetPanel(
      tabPanel("Buffer radius", br(),
        if (!is.null(buf)) fluidRow(
          column(3, selectInput("buf_m", "Measure", choices = unique(buf$measure)),
                 p(class = "note", "The six measures computed in 800 m buffers, re-estimated at 400 m and 1,600 m. All six are changed at once, on the same respondents, with every other term as in the full model.")),
          column(9, plotOutput("buf_plot", height = "360px"), DTOutput("buf_tbl"))) else missing_note("results_buffer_sensitivity.csv")),
      tabPanel("Clustered and spatial standard errors", br(),
        p(class = "note", "Standard errors of the full-model coefficients under clustering by census tract and by block group, and Conley spatial standard errors with a Bartlett kernel at 1, 2 and 5 km. The coefficients do not change."),
        DTOutput("se_tbl")),
      tabPanel("Robust regression", br(),
        p(class = "note", "Ordinary least squares beside a robust MM-estimator, which gives less weight to respondents far from the fitted surface."),
        DTOutput("mm_tbl"), p(class = "note", STAR_NOTE)),
      tabPanel("Bootstrap", br(),
        fluidRow(column(7, plotOutput("bt_plot", height = "520px")), column(5, DTOutput("bt_tbl"))),
        p(class = "note", "Percentile intervals from resampling respondents with replacement. Filled markers: the 95% interval excludes zero.")),
      tabPanel("Minimum answered items", br(),
        p(class = "note", "Scale scores average the items a respondent answered. This check requires at least half of each scale's items."),
        DTOutput("mini_tbl"), p(class = "note", STAR_NOTE)),
      tabPanel("Collinearity", br(),
        p(class = "note", "Variance inflation factors in the full model."), DTOutput("vif_tbl"))
    )
  ),

  tabPanel("Further checks",
    tabsetPanel(
      tabPanel("Three-item connectedness score", br(),
        p(class = "note", "The fourth connectedness item asks about frequent contact with neighbors of a different race or ethnicity. The full model is re-estimated with a three-item score (belonging, trust and exchanging favors) and with the fourth item alone."),
        DTOutput("item_tbl"), p(class = "note", "+ p < 0.10, * p < 0.05, ** p < 0.01, *** p < 0.001. p-values in parentheses. Each outcome is standardized among the respondents who answered it.")),
      tabPanel("Distance to the nearest urban center", br(),
        uiOutput("uc_text"),
        fluidRow(column(6, plotOutput("uc_plot", height = "360px")), column(6, DTOutput("uc_tbl"))),
        p(class = "note", "Adjusted differences in neighborhood social connectedness, in standard deviations, relative to respondents living inside an urban center, from the full model with distance bands in place of the linear term. Bars are 95% confidence intervals. Means are unadjusted scores on the 1 to 5 scale.")),
      tabPanel("Regions of origin", br(),
        p(class = "note", "Respondents' regions of birth beside the foreign-born population of the six study counties (American Community Survey 2015-2019, table B05006). Regions follow the U.S. Census Bureau's classification, in which Asia includes the Middle East."),
        DTOutput("roo_tbl"), uiOutput("roo_note"))
    )
  ),

  tabPanel("Descriptives",
    tabsetPanel(
      tabPanel("Sample characteristics", br(), DTOutput("t1_tbl")),
      tabPanel("Neighborhood measures", br(), p(class = "note", "Neighborhood measures in their original units, analytic sample."), DTOutput("ts2_tbl")),
      tabPanel("Correlations", br(), fig("FigureS1_nbe_correlations.png", 900),
               p(class = "note", "Pearson correlations in the analytic sample among the built environment measures and neighborhood demographic controls."))
    )
  ),

  tabPanel("Map",
    if (!is.null(geo) && HAS_LEAFLET) sidebarLayout(
      sidebarPanel(width = 3,
        selectInput("map_layer", "Layer", choices = as.list(c(
          "Respondents per census tract" = "counts",
          if (length(geo$area_vars)) setNames(vapply(geo$area_vars, `[[`, "", "col"), vapply(geo$area_vars, `[[`, "", "lab"))))),
        if (!is.null(geo$urban_centers)) checkboxInput("map_uc", "Outline regional urban centers", TRUE),
        p(class = "note", "Respondents are shown only as counts per census tract in four classes, with one and two pooled; no residential location is mapped. The other layers are public area-level measures drawn for every tract or block group in the six study counties from their original public sources, so they say nothing about where respondents live.")),
      mainPanel(width = 9, leafletOutput("map", height = "640px"))
    ) else tagList(fig("Figure2_respondents_by_tract.png", 1000),
      p(class = "note", "Census tracts of residence of the analytic sample, shaded by number of respondents, with regional urban centers outlined. Tracts with one or two respondents are pooled, and individual residential locations are not shown."))
  ),

  tabPanel("Variables",
    p(class = "note", "Every variable in a reported model, with its definition, unit, geography, vintage and source."),
    DTOutput("var_tbl"))
)

# ---- server -------------------------------------------------------------
server <- function(input, output, session) {

  output$fit_tbl <- renderDT(dt(fit_tab))

  # ---- full models
  sel_full <- reactive({
    lev <- if (isTRUE(input$ci90)) .95 else .975
    d <- if (input$grp == "nbe") full %>% filter(group %in% DOMAIN) else full %>% filter(group == input$grp)
    d %>% filter(outcome %in% input$outc) %>%
      mutate(lo = estimate - qt(lev, df) * std.error, hi = estimate + qt(lev, df) * std.error,
             oc = factor(OUTCOME[outcome], levels = OUTCOME[c("swb", "nsc")]), label = factor(label, levels = rev(unique(label))),
             group = factor(group, levels = unique(group)), sig = p.value < .05)
  })
  output$full_plot <- renderPlot({
    d <- sel_full(); validate(need(nrow(d) > 0, "Choose at least one outcome."))
    g <- ggplot(d, aes(x = estimate, y = label, colour = oc)) +
      geom_vline(xintercept = 0, colour = "grey60") +
      geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0, position = position_dodge(width = .6), linewidth = .7) +
      geom_point(aes(shape = oc, fill = sigfill(sig, oc)), size = 3.2, position = position_dodge(width = .6), stroke = 1) +
      scale_colour_manual(values = OC_COL) + scale_fill_manual(values = OC_COL, na.value = "white", guide = "none") +
      scale_shape_manual(values = OC_SHP) +
      labs(x = sprintf("Coefficient (%s%% confidence interval)", if (isTRUE(input$ci90)) "90" else "95"), y = NULL, colour = NULL, shape = NULL) + theme_app()
    if (input$grp == "nbe") g <- g + facet_grid(group ~ ., scales = "free_y", space = "free_y", switch = "y") +
      theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 0, hjust = 1, face = "bold", size = 10))
    g
  })
  output$full_tbl <- renderDT({
    d <- sel_full(); validate(need(nrow(d) > 0, "Choose at least one outcome."))
    out <- data.frame(Predictor = rev(levels(d$label)), check.names = FALSE)
    for (o in levels(droplevels(d$oc))) { x <- d[d$oc == o, ]; i <- match(out$Predictor, as.character(x$label))
      out[[o]] <- cell(x$estimate[i], x$std.error[i], x$p.value[i]); out[[paste0("p, ", o)]] <- pfmt(x$p.value[i]) }
    dt(out)
  })

  # ---- domain models
  sel_dom <- reactive({
    k <- input$dom
    main %>% filter(group == DOMAIN[[k]], block %in% c(k, "full"), outcome %in% c("swb", "nsc")) %>%
      mutate(lo = estimate - qt(.975, df) * std.error, hi = estimate + qt(.975, df) * std.error,
             oc = factor(OUTCOME[outcome], levels = OUTCOME[c("swb", "nsc")]),
             spec = factor(ifelse(block == "full", "Full model", "Domain model"), levels = c("Domain model", "Full model")),
             label = factor(label, levels = rev(unique(label))), sig = p.value < .05)
  })
  output$dom_plot <- renderPlot({
    d <- sel_dom()
    ggplot(d, aes(x = estimate, y = label, colour = oc, linetype = spec, group = interaction(oc, spec))) +
      geom_vline(xintercept = 0, colour = "grey60") +
      geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0, position = position_dodge(width = .75), linewidth = .7) +
      geom_point(aes(shape = oc, fill = sigfill(sig, oc)), size = 3.2, position = position_dodge(width = .75), stroke = 1) +
      scale_colour_manual(values = OC_COL) + scale_fill_manual(values = OC_COL, na.value = "white", guide = "none") +
      scale_shape_manual(values = OC_SHP) + scale_linetype_manual(values = c("Domain model" = "22", "Full model" = "solid")) +
      labs(x = "Coefficient (95% confidence interval)", y = NULL, colour = NULL, shape = NULL, linetype = NULL, title = DOMAIN[[input$dom]]) +
      theme_app() + theme(legend.box = "vertical")
  })
  output$dom_tbl <- renderDT({
    d <- sel_dom(); out <- data.frame(Measure = rev(levels(d$label)), check.names = FALSE)
    for (o in levels(d$oc)) for (s in levels(d$spec)) { x <- d[d$oc == o & d$spec == s, ]; i <- match(out$Measure, as.character(x$label))
      out[[paste0(c("Subjective well-being" = "SWB", "Neighborhood social connectedness" = "NSC")[[o]], ", ", tolower(s))]] <- cell(x$estimate[i], x$std.error[i], x$p.value[i]) }
    dt(out)
  })
  output$dom_fit <- renderUI({
    f <- fit %>% filter(frame == "main"); g <- function(oc, b) fmt(f$adj_r2[f$outcome == oc & f$block == b])
    p(class = "note", HTML(sprintf("Adjusted R\u00b2: SWB %s with controls only, %s with this domain, %s in the full model. NSC %s, %s and %s.",
      g("swb", "controls"), g("swb", input$dom), g("swb", "full"), g("nsc", "controls"), g("nsc", input$dom), g("nsc", "full"))))
  })

  # ---- variants
  output$var_cmp <- renderDT({
    req(input$variant); v <- input$variant; blk <- paste0("full_", v)
    vc <- co %>% filter(frame == "variant", block == blk, term != "(Intercept)", group != CTRL_I)
    ocs <- if (v == "belong1") c("belong1", "nsc") else c("swb", "nsc")
    terms <- unique(c(full$term[full$group != CTRL_I], vc$term)); terms <- terms[order(match(lab(terms), unique(c(full$label, vc$label))))]
    grp <- ifelse(terms %in% vc$term, vc$group[match(terms, vc$term)], full$group[match(terms, full$term)])
    ord <- order(match(grp, c(unname(DOMAIN), CTRL_N)), match(terms, c(full$term, vc$term)))
    terms <- terms[ord]; grp <- grp[ord]
    out <- data.frame(Domain = grp, Predictor = lab(terms), check.names = FALSE)
    pick <- function(d, oc) { x <- d[d$outcome == oc, ]; i <- match(terms, x$term); cell(x$estimate[i], x$std.error[i], x$p.value[i]) }
    if (v == "belong1") {
      out[["Single belonging item"]] <- pick(vc, "belong1"); out[["NSC, four items, same respondents"]] <- pick(vc, "nsc")
    } else for (oc in ocs) { nm <- c(swb = "SWB", nsc = "NSC")[[oc]]
      out[[paste0(nm, ", main")]] <- pick(full, oc); out[[paste0(nm, ", variant")]] <- pick(vc, oc) }
    fv <- fit %>% filter(block == blk); fm <- fit %>% filter(frame == "main", block == "full")
    add <- function(lbl, f) { r <- out[1, ]; r[] <- ""; r$Predictor <- lbl
      if (v == "belong1") { r[[3]] <- f(fv, "belong1"); r[[4]] <- f(fv, "nsc") } else { r[[3]] <- f(fm, "swb"); r[[4]] <- f(fv, "swb"); r[[5]] <- f(fm, "nsc"); r[[6]] <- f(fv, "nsc") }
      r }
    out <- rbind(out, add("Observations", function(f, oc) as.character(f$n[f$outcome == oc])),
                 add("Adjusted R\u00b2", function(f, oc) fmt(f$adj_r2[f$outcome == oc])))
    dt(out, scroll = TRUE)
  })

  # ---- robustness
  output$buf_plot <- renderPlot({
    d <- buf %>% filter(measure == input$buf_m, outcome %in% c("swb", "nsc")) %>%
      mutate(lo = estimate - 1.96 * std_error, hi = estimate + 1.96 * std_error, radius = factor(radius_m), sig = p_value < .05,
             oc = factor(OUTCOME[outcome], levels = OUTCOME[c("swb", "nsc")]))
    ggplot(d, aes(x = radius, y = estimate, colour = oc, group = oc)) +
      geom_hline(yintercept = 0, colour = "grey60") +
      geom_errorbar(aes(ymin = lo, ymax = hi), width = .15, position = position_dodge(width = .4)) +
      geom_line(position = position_dodge(width = .4), alpha = .5) +
      geom_point(aes(fill = sigfill(sig, oc), shape = oc), size = 3.4, position = position_dodge(width = .4), stroke = 1) +
      scale_colour_manual(values = OC_COL) + scale_fill_manual(values = OC_COL, na.value = "white", guide = "none") + scale_shape_manual(values = OC_SHP) +
      labs(x = "Buffer radius (m)", y = "Coefficient (95% confidence interval)", colour = NULL, shape = NULL, title = input$buf_m) + theme_app()
  })
  output$buf_tbl <- renderDT({
    buf %>% filter(measure == input$buf_m, outcome == input$rob_oc) %>%
      transmute(`Radius (m)` = radius_m, n, Coefficient = cell(estimate, std_error, p_value), p = pfmt(p_value), r2 = fmt(adj_r2)) %>%
      rename_with(~ "Adj. R\u00b2", "r2") %>% dt()
  })
  output$se_tbl <- renderDT({
    validate(need(!is.null(ses), "results_standard_errors.csv not found."))
    ses %>% filter(outcome == input$rob_oc) %>%
      transmute(Predictor = label, Coefficient = fmt(estimate), `SE, OLS` = fmt(se_ols), `SE, tract clusters` = fmt(se_cluster_tract),
                `SE, block-group clusters` = fmt(se_cluster_bg), `SE, Conley 1 km` = fmt(se_conley_1km), `SE, Conley 2 km` = fmt(se_conley_2km),
                `SE, Conley 5 km` = fmt(se_conley_5km), `p, OLS` = pfmt(p_ols), `p, tract clusters` = pfmt(p_cluster_tract), `p, Conley 2 km` = pfmt(p_conley_2km)) %>%
      dt(scroll = TRUE)
  })
  output$mm_tbl <- renderDT({
    validate(need(!is.null(mmt), "results_robust_mm.csv not found."))
    mmt %>% filter(outcome == input$rob_oc) %>% transmute(Predictor = label, `Ordinary least squares` = ols, `Robust MM-estimator` = robust_mm, Change = sprintf("%+.3f", change)) %>% dt()
  })
  sel_bt <- reactive({ req(bt); bt %>% filter(outcome == input$rob_oc) %>% mutate(label = factor(label, levels = rev(unique(label)))) })
  output$bt_plot <- renderPlot({
    d <- sel_bt(); col <- unname(OC_COL[OUTCOME[[input$rob_oc]]])
    ggplot(d, aes(x = estimate, y = label)) + geom_vline(xintercept = 0, colour = "grey60") +
      geom_errorbarh(aes(xmin = ci_low, xmax = ci_high), height = 0, colour = col, linewidth = .7) +
      geom_point(aes(fill = excludes_zero), shape = 21, size = 3.2, colour = col, stroke = 1) +
      scale_fill_manual(values = c(`TRUE` = col, `FALSE` = "white"), guide = "none") +
      labs(x = "Coefficient (95% bootstrap percentile interval)", y = NULL, title = OUTCOME[[input$rob_oc]]) + theme_app()
  })
  output$bt_tbl <- renderDT({
    d <- sel_bt()
    d %>% arrange(desc(label)) %>% transmute(Predictor = as.character(label), Coefficient = fmt(estimate), `Bootstrap SE` = fmt(boot_se),
                                              `95% interval` = sprintf("(%s, %s)", fmt(ci_low), fmt(ci_high))) %>% dt()
  })
  output$mini_tbl <- renderDT({ validate(need(!is.null(mini), "TableS15_minimum_items.csv not found.")); dt(mini, scroll = TRUE) })
  output$vif_tbl <- renderDT({
    validate(need(!is.null(vif), "results_vif.csv not found."))
    vif %>% filter(model == paste0(input$rob_oc, ":full")) %>% transmute(Predictor = label, VIF = fmt(vif, 2)) %>% dt(page = 40)
  })

  # ---- further checks
  output$item_tbl <- renderDT({
    validate(need(!is.null(item), "results_nsc_item_check.csv not found."))
    terms <- unique(item$term); out <- data.frame(Predictor = lab(terms), check.names = FALSE)
    cols <- c(four_item = "Four-item NSC (main analysis)", three_item = "Three-item NSC", fourth_item = "Fourth item alone")
    for (k in names(cols)) { x <- item[item$model == k, ]; i <- match(terms, x$term)
      out[[cols[[k]]]] <- paste0(fmt(x$estimate[i]), stars(x$p_value[i]), " (p ", ifelse(x$p_value[i] < .001, "< 0.001", paste("=", fmt(x$p_value[i]))), ")") }
    if (!is.null(item_fit)) { f <- item_fit[match(names(cols), item_fit$model), ]
      add <- function(lbl, v) { r <- out[1, ]; r[] <- c(lbl, v); r }
      out <- rbind(out, add("Observations", as.character(f$n)), add("Cronbach's alpha", ifelse(is.na(f$alpha), "", fmt(f$alpha, 2))), add("Adjusted R\u00b2", fmt(f$adj_r2))) }
    dt(out)
  })
  output$uc_text <- renderUI({
    if (is.null(ucs)) return(NULL)
    p(class = "note", sprintf("Respondents live a median of %.1f km from the nearest urban center (mean %.2f, maximum %.1f), and %d of %d live inside one. The full-model coefficient corresponds to %.2f standard deviations of connectedness, about %.2f points on the 1 to 5 scale, for each additional kilometer. A squared distance term is not significant (p = %.2f), and the coefficient is %.3f without the %d most distant respondents.",
      U("km_median"), U("km_mean"), U("km_max"), as.integer(U("n_inside")), as.integer(U("n")), U("sd_nsc_per_km"), U("points_per_km"),
      U("squared_term_p"), U("beta_trimmed"), as.integer(U("n_trimmed"))))
  })
  output$uc_plot <- renderPlot({
    validate(need(!is.null(bands), "results_urban_center_bands.csv not found."))
    d <- bands %>% mutate(band = factor(band, levels = band), est = ifelse(is.na(estimate), 0, estimate),
                          lo = estimate - 1.96 * std_error, hi = estimate + 1.96 * std_error, sig = !is.na(p_value) & p_value < .05)
    ggplot(d, aes(x = band, y = est)) + geom_hline(yintercept = 0, colour = "grey60") +
      geom_errorbar(aes(ymin = lo, ymax = hi), width = .12, colour = NSC_COL, na.rm = TRUE) +
      geom_point(aes(fill = sig), shape = 24, size = 3.6, colour = NSC_COL, stroke = 1) +
      scale_fill_manual(values = c(`TRUE` = NSC_COL, `FALSE` = "white"), guide = "none") +
      labs(x = "Distance to the nearest urban center", y = "Adjusted difference in NSC (SD)") + theme_app()
  })
  output$uc_tbl <- renderDT({
    validate(need(!is.null(bands), "results_urban_center_bands.csv not found."))
    bands %>% transmute(`Distance band` = band, Respondents = n, `Mean NSC` = fmt(mean_nsc, 2), `Mean SWB` = fmt(mean_swb, 2),
                        `Adjusted difference` = ifelse(is.na(estimate), "Reference", cell(estimate, std_error, p_value)), p = pfmt(p_value)) %>% dt()
  })
  output$roo_tbl <- renderDT({
    validate(need(!is.null(roo), "results_region_of_origin.csv not found."))
    roo %>% transmute(`Region of origin` = region, `Analytic sample, n` = analytic_n, `Analytic sample, %` = fmt(analytic_pct, 1),
                      `All respondents, n` = all_n, `All respondents, %` = fmt(all_pct, 1), `ACS, %` = fmt(acs_pct, 1),
                      `Analytic sample minus ACS` = ifelse(is.na(difference), "", sprintf("%+.1f", difference))) %>% dt()
  })
  output$roo_note <- renderUI({
    if (is.null(roo_n)) return(NULL)
    p(class = "note", sprintf("Percentages are of respondents with a recorded country of birth in one of these regions: %d in the analytic sample and %d of all respondents. Of those born in Asia, %d (%d in the analytic sample) were born in Western Asia.",
      as.integer(R("classified_analytic")), as.integer(R("classified_all")), as.integer(R("western_asia_all")), as.integer(R("western_asia_analytic"))))
  })

  # ---- descriptives, variables
  output$t1_tbl  <- renderDT({ validate(need(!is.null(t1),  "Table2_sample_characteristics.csv not found.")); dt(t1, page = 100, scroll = TRUE) })
  output$ts2_tbl <- renderDT({ validate(need(!is.null(ts2), "TableS2_neighborhood_descriptives.csv not found.")); dt(ts2, page = 100, scroll = TRUE) })
  output$var_tbl <- renderDT({ validate(need(!is.null(ts1), "TableS1_variable_table.csv not found.")); dt(ts1, page = 100, scroll = TRUE) })

  # ---- map
  if (!is.null(geo) && HAS_LEAFLET) {
    output$map <- renderLeaflet({
      bb <- sf::st_bbox(geo$tracts[!is.na(geo$tracts$class), ])
      leaflet() %>% addTiles(options = tileOptions(opacity = 0.7)) %>%
        addPolygons(data = geo$metro, fill = FALSE, color = "#555", weight = 1.2, group = "counties") %>%
        fitBounds(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])
    })
    # The map tab is hidden at start-up, so the leaflet widget is created only
    # when the tab is first opened. Draw only once the widget exists (it reports
    # its zoom), otherwise the first layer is sent to a map that is not there yet.
    map_ready <- reactiveVal(FALSE)
    observe({ req(input$map_zoom); if (!isolate(map_ready())) map_ready(TRUE) })
    observe({
      req(input$map_layer, map_ready())
      proxy <- leafletProxy("map") %>% clearGroup("layer") %>% clearGroup("uc") %>% clearControls()
      if (input$map_layer == "counts") {
        g <- geo$tracts[!is.na(geo$tracts$class), ]
        lev <- geo$classes; cols <- c("#DCE6EA", "#A9C0CC", "#4E7D93", "#1F4E5F")[seq_along(lev)]
        pal <- colorFactor(cols, levels = lev, ordered = TRUE)
        proxy %>% addPolygons(data = g, group = "layer", fillColor = pal(factor(g$class, levels = lev)), fillOpacity = .8, color = "white", weight = .5,
                              label = paste0(g$class, " respondents")) %>%
          addLegend("bottomright", colors = cols, labels = lev, title = "Respondents per tract", opacity = .9)
      } else {
        v <- Filter(function(x) x$col == input$map_layer, geo$area_vars)[[1]]
        g <- geo$layers[[v$layer]]; g <- g[!is.na(g[[v$col]]), ]; x <- g[[v$col]]
        brks <- unique(stats::quantile(x, probs = seq(0, 1, .2), na.rm = TRUE, names = FALSE))
        pal <- if (length(brks) >= 3) colorBin("YlGnBu", domain = x, bins = brks) else colorNumeric("YlGnBu", domain = x)
        proxy %>% addPolygons(data = g, group = "layer", fillColor = pal(x), fillOpacity = .75, color = "white", weight = .3,
                              label = paste0(v$lab, ": ", signif(x, 3))) %>%
          addLegend("bottomright", pal = pal, values = x,
                    title = paste0(v$lab, "<br><small>", v$unit, if (length(brks) >= 3) ", quintiles" else "", "</small>"))
      }
      if (!is.null(geo$urban_centers) && isTRUE(input$map_uc))
        proxy %>% addPolygons(data = geo$urban_centers, group = "uc", fill = FALSE, color = "#B5532A", weight = 1.6, opacity = 1)
    })
  }
}

shinyApp(ui, server)
