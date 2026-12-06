# Pollinia — interactive companion to the analysis pipeline.
# Every number shown is read from the pipeline outputs in data/ (built by
# R/08_app_bundle.R); nothing is hard-coded.

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(plotly)
  library(DT)
  library(ranger)
  library(markdown)  # used by includeMarkdown(); must be explicit for deployment
})
# R/utils.R (copied from the pipeline) is auto-sourced by shiny from ./R

rd <- function(f) utils::read.csv(file.path("data", f), stringsAsFactors = FALSE, check.names = FALSE)
nets <- readRDS("data/networks.rds")
pairs <- readRDS("data/pairs.rds")
final_rf <- readRDS("data/final_rf.rds")
ds <- rd("dataset_summary.csv"); totals <- rd("dataset_totals.csv")
st <- rd("network_structure.csv"); bench <- rd("benchmark.csv"); folds <- rd("cv_metrics_by_fold.csv")
delong <- rd("delong_tests.csv"); pernet <- rd("per_network_auc.csv"); fimp <- rd("feature_importance.csv")
roc <- rd("roc_curves.csv"); prc <- rd("pr_curves.csv"); calib <- rd("calibration.csv")
design <- rd("cv_design.csv"); tuning <- rd("tuning.csv"); lc <- rd("learning_curve.csv")
exr <- rd("extinction_robustness.csv"); exc <- rd("extinction_curves.csv"); exs <- rd("extinction_summary.csv")
excor <- rd("extinction_correlations.csv"); tsim <- rd("trait_simulation.csv"); timp <- rd("trait_simulation_importance.csv")
tdes <- rd("trait_simulation_design.csv")

INK <- "#191919"; INK2 <- "#666666"; GRID <- "#ececec"; BLUE <- "#257de0"; ORANGE <- "#f47230"; AQUA <- "#00b894"
MODEL_COLS <- c("Random forest" = BLUE, "Elastic-net LR" = ORANGE, "SVM (RBF)" = AQUA,
                "Baseline: degree product" = "#8c8c8c", "Baseline: 3-path count" = "#a6a6a6",
                "Baseline: SVD latent traits" = "#bfbfbf", "Control: permuted labels (RF)" = "#d9d9d9")
FEATURE_LABELS <- c(
  plant_deg_pct = "Plant degree (percentile in network)", poll_deg_pct = "Pollinator degree (percentile)",
  degree_product = "Degree product (preferential attachment)", plant_str_pct = "Plant visit total (percentile)",
  poll_str_pct = "Pollinator visit total (percentile)", plant_btw_pct = "Plant betweenness (percentile)",
  poll_btw_pct = "Pollinator betweenness (percentile)", plant_dprime = "Plant specialisation d'",
  poll_dprime = "Pollinator specialisation d'", paths3_pct = "3-path count (percentile)",
  paths3_norm = "3-paths / (degree x degree)", svd_pct = "SVD latent-trait score (percentile)",
  latent2_dist = "Distance on 2nd latent-trait axis", same_module = "Same LPAwb+ module",
  log_net_size = "log(network size)", log_plant_poll_ratio = "log(plants / pollinators)")

f3 <- function(x) formatC(x, format = "f", digits = 3)
f2 <- function(x) formatC(x, format = "f", digits = 2)
pl_layout <- function(p, xaxis = list(), yaxis = list(), margin = list(), ...) {
  base_axis <- list(gridcolor = GRID, zeroline = FALSE, automargin = TRUE)
  layout(p, font = list(family = "system-ui, -apple-system, Segoe UI, sans-serif", color = INK, size = 12),
         paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
         xaxis = utils::modifyList(base_axis, xaxis), yaxis = utils::modifyList(base_axis, yaxis),
         legend = list(orientation = "h", y = -0.25),
         margin = utils::modifyList(list(t = 30, r = 10, b = 50, l = 60), margin), ...) |>
    config(displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d"))
}
model_row <- function(m) bench[bench$model == m, ]
rf <- model_row("Random forest"); en <- model_row("Elastic-net LR"); sv <- model_row("SVM (RBF)")
ctl <- model_row("Control: permuted labels (RF)")
bl <- bench[grepl("^Baseline", bench$model), ]; best_bl <- bl[which.max(bl$roc_auc_mean), ]
net_choices <- setNames(ds$network, sprintf("%s — %s (%d x %d)", ds$network, ds$location, ds$n_plants, ds$n_pollinators))

metric_box <- function(title, value, sub = NULL)
  value_box(title = title, value = value, p(sub, class = "small text-muted mb-0"), theme = "light")

theme <- bs_theme(version = 5, bg = "#ffffff", fg = INK, primary = BLUE, secondary = "#6c757d",
                  base_font = font_collection("system-ui", "-apple-system", "Segoe UI", "Roboto", "sans-serif"),
                  "border-radius" = "0.4rem") |>
  bs_add_rules(".card-header{font-weight:600} .lead-sm{font-size:1.02rem;color:#444;max-width:62rem}
               .navbar-brand{font-weight:700;letter-spacing:.02em} table.dataTable{font-size:.88rem}
               .muted{color:#666} .pred-num{font-size:2.6rem;font-weight:700;line-height:1}
               #extCanvas{width:100%;height:360px;display:block;background:#fff}")

# ---------------------------------------------------------------------------
ui <- page_navbar(
  title = "Pollinia", theme = theme, fillable = FALSE,
  header = tags$head(tags$script(src = "extinction.js")),

  nav_panel("Overview",
    div(class = "container-xxl py-3",
      h3("Predicting plant–pollinator interactions from network structure"),
      p(class = "lead-sm", sprintf(
        "Weighted bipartite networks from %d published field studies (%s interactions, %s plant and %s pollinator taxa)
         are analysed for nestedness, specialisation and modularity against null models, used to benchmark
         leak-free link-prediction models, and stress-tested with co-extinction simulations.",
        totals$networks, format(totals$interactions, big.mark = ","), format(totals$plant_species, big.mark = ","),
        format(totals$pollinator_species, big.mark = ","))),
      layout_column_wrap(width = 1/4,
        metric_box("Networks", totals$networks, "published field studies"),
        metric_box("Interactions", format(totals$interactions, big.mark = ","), sprintf("%s visits recorded", format(totals$total_visits, big.mark = ","))),
        metric_box("Random forest ROC-AUC", f3(rf$roc_auc_mean), sprintf("± %s over 5 leak-free CV folds", f3(rf$roc_auc_sd))),
        metric_box("Targeted vs random removal", sprintf("%d / %d", exs$n_degree_lower, exs$networks), "networks less robust when hubs are lost first")),
      br(),
      layout_columns(col_widths = c(6, 6),
        card(card_header("Key findings"), card_body(uiOutput("findings"))),
        card(card_header("What the app shows"), card_body(tags$ul(
          tags$li(tags$b("Network structure:"), " incidence matrix of any network and its metrics with null-model z-scores."),
          tags$li(tags$b("Link prediction:"), " cross-validated benchmark of three models against heuristic baselines and a permutation control."),
          tags$li(tags$b("Predictor:"), " live random-forest probability for any plant–pollinator pair, with tree-level agreement."),
          tags$li(tags$b("Co-extinction:"), " run cascade simulations and watch the cascade unfold on the network."),
          tags$li(tags$b("Trait matching:"), " simulation showing when morphological trait-matching features help."))))),
      card(card_header("Datasets"), card_body(fillable = FALSE, DTOutput("dataset_table"))))),

  nav_panel("Network structure",
    div(class = "container-xxl py-3",
      layout_sidebar(
        sidebar = sidebar(width = 320,
          selectInput("net_struct", "Network", net_choices, selected = "junker2013"),
          radioButtons("mat_scale", "Cell value", c("log(1 + visits)" = "log", "Presence" = "bin"), inline = TRUE),
          p(class = "small muted", "Rows and columns are sorted by degree, so a nested network shows a filled upper-left triangle.")),
        uiOutput("struct_boxes"),
        card(card_header("Incidence matrix"), card_body(plotlyOutput("matrix_plot", height = "520px")))),
      card(card_header("All networks relative to null models"),
        card_body(p(class = "small muted", "z = (observed − null mean) / null SD. NODF: 100 curveball nulls (fixed degrees).
                    Modularity Q (Beckett LPAwb+): 30 vaznull nulls (fixed connectance). Grey band: |z| < 1.96."),
                  plotlyOutput("z_plot", height = "560px"))),
      card(card_header("Metric table"), card_body(fillable = FALSE, DTOutput("struct_table"))))),

  nav_panel("Link prediction",
    div(class = "container-xxl py-3",
      p(class = "lead-sm", sprintf(
        "%s candidate pairs (all %s observed links + up to 3 unobserved pairs per link, drawn within the same network).
         Outer 5-fold CV stratified by network and class. Features of every scored pair are computed on a graph from
         which that pair's link was deleted (test links in the outer loop, an inner 5-fold edge drop-out for training rows),
         so no model ever sees the link it predicts. Hyper-parameters are tuned inside each training fold.",
        format(design$n_candidates, big.mark = ","), format(design$n_links, big.mark = ","))),
      card(card_header("Benchmark (mean ± SD over 5 outer folds)"), card_body(fillable = FALSE, DTOutput("bench_table"),
        p(class = "small muted mt-2", sprintf("Average precision of a random ranking equals the link prevalence (%s).", f3(design$prevalence))))),
      layout_columns(col_widths = c(6, 6),
        card(card_header("ROC curves (pooled out-of-fold)"), card_body(plotlyOutput("roc_plot", height = "420px"))),
        card(card_header("Precision–recall curves (pooled out-of-fold)"), card_body(plotlyOutput("pr_plot", height = "420px")))),
      layout_columns(col_widths = c(6, 6),
        card(card_header("Random forest permutation importance"), card_body(plotlyOutput("imp_plot", height = "460px"))),
        card(card_header("Learning curve: labelled training pairs"),
             card_body(plotlyOutput("lc_plot", height = "380px"), uiOutput("lc_text")))),
      layout_columns(col_widths = c(6, 6),
        card(card_header("Performance by network (random forest)"), card_body(plotlyOutput("pernet_plot", height = "400px"))),
        card(card_header("Calibration of predicted probabilities"), card_body(plotlyOutput("calib_plot", height = "400px"),
             p(class = "small muted", "Out-of-fold predictions in 10 probability bins; bins holding fewer than 20 pairs are omitted.")))),
      card(card_header("Paired DeLong tests on pooled out-of-fold predictions"), card_body(fillable = FALSE, DTOutput("delong_table"))))),

  nav_panel("Predictor",
    div(class = "container-xxl py-3",
      layout_sidebar(
        sidebar = sidebar(width = 340,
          selectInput("pred_net", "Network", net_choices, selected = "Safariland"),
          selectizeInput("pred_plant", "Plant", choices = NULL),
          selectizeInput("pred_poll", "Pollinator", choices = NULL),
          p(class = "small muted", "Observed links are scored out-of-fold (the link was hidden from the model).
            Unrecorded pairs are scored live by the final random forest using the complete network.")),
        layout_columns(col_widths = c(5, 7),
          card(card_header("Predicted interaction probability"), card_body(uiOutput("pred_card"))),
          card(card_header("Feature values for this pair"), card_body(fillable = FALSE, DTOutput("pred_features")))),
        card(card_header("Most likely unrecorded interactions in this network"),
             card_body(p(class = "small muted", "Candidates for targeted field observation: pairs never recorded, ranked by predicted probability."),
                       DTOutput("top_missing")))))),

  nav_panel("Co-extinction",
    div(class = "container-xxl py-3",
      layout_sidebar(
        sidebar = sidebar(width = 320,
          selectInput("ext_net", "Network", net_choices, selected = "Safariland"),
          radioButtons("ext_scen", "Pollinator removal", c("Most-connected first" = "degree", "Random order" = "random")),
          conditionalPanel("input.ext_scen == 'random'",
            sliderInput("ext_nrep", "Replicates for the curve", 10, 200, 100, step = 10),
            numericInput("ext_seed", "Seed for the animated sequence", 1, min = 1, step = 1)),
          actionButton("ext_run", "Run simulation", class = "btn-primary w-100"),
          hr(),
          p(class = "small muted", "Plants go extinct when every pollinator that visited them is gone (bipartite::second.extinct).
            Robustness R is the area under the attack curve.")),
        uiOutput("ext_boxes"),
        layout_columns(col_widths = c(5, 7),
          card(card_header("Attack curve"), card_body(plotlyOutput("ext_plot", height = "360px"))),
          card(card_header("Cascade on the network"),
            card_body(
              div(class = "d-flex gap-2 align-items-center mb-2",
                tags$button(id = "extPlay", class = "btn btn-sm btn-primary", "Play"),
                tags$button(id = "extStep", class = "btn btn-sm btn-outline-secondary", "Step"),
                tags$button(id = "extReset", class = "btn btn-sm btn-outline-secondary", "Reset"),
                tags$label(class = "small muted ms-2 mb-0", "Speed"),
                tags$input(id = "extSpeed", type = "range", min = "1", max = "60", value = "12", style = "width:120px"),
                span(id = "extStatus", class = "small ms-auto")),
              tags$canvas(id = "extCanvas"),
              p(class = "small muted mb-0", "Top row: pollinators (sorted by degree). Bottom row: plants. Removed pollinators and extinct plants turn grey.")))),
        card(card_header("All networks: robustness under random vs targeted removal"),
             card_body(plotlyOutput("ext_all", height = "380px"), uiOutput("ext_text")))))),

  nav_panel("Trait matching",
    div(class = "container-xxl py-3",
      p(class = "lead-sm", "The 24 field networks carry no species-level morphology, so morphological trait-matching features
        (tongue length vs corolla-tube depth, body size vs corolla width) cannot be evaluated on them. This positive control
        simulates networks of the same sizes in which links arise from a known trait-matching rule, and compares feature sets.
        Two control arms use species traits drawn independently of the links, and noise drawn independently for every pair."),
      layout_columns(col_widths = c(7, 5),
        card(card_header("Random forest ROC-AUC by feature set (simulated networks, 5-fold CV)"), card_body(plotlyOutput("trait_plot", height = "360px"))),
        card(card_header("Generative rule"), card_body(
          tags$pre(class = "small", "logit P(link) = -2.0 * max(0, log(tube / tongue))
               -1.5 * |log(body / corolla)|
               +0.5 * log(abundance_plant)
               +0.5 * log(abundance_pollinator)"),
          uiOutput("trait_text")))),
      card(card_header("Importance in the structure + traits model"), card_body(plotlyOutput("trait_imp", height = "420px"))))),

  nav_panel("Methods",
    div(class = "container-xxl py-3", style = "max-width:900px", includeMarkdown("methods.md"))),

  nav_spacer(),
  nav_item(tags$a(href = "https://github.com/Zukhruf1/pollinia", target = "_blank", "Code on GitHub"))
)

# ---------------------------------------------------------------------------
server <- function(input, output, session) {

  output$findings <- renderUI({
    ct <- excor[excor$metric == "connectance", ]
    tags$ul(
      tags$li(sprintf("Modularity exceeds the vaznull expectation (z > 1.96) in %d of %d networks. Against degree-preserving nulls, nestedness is significantly higher in %d and significantly lower in %d networks: nestedness is largely explained by the degree distribution.",
                      sum(st$Q_z > 1.96), nrow(st), sum(st$NODF_z > 1.96), sum(st$NODF_z < -1.96))),
      tags$li(sprintf("Random forest: ROC-AUC %s ± %s, average precision %s (prevalence %s). Elastic-net LR: %s; SVM-RBF: %s; best heuristic (%s): %s.",
                      f3(rf$roc_auc_mean), f3(rf$roc_auc_sd), f3(rf$avg_precision_mean), f3(design$prevalence),
                      f3(en$roc_auc_mean), f3(sv$roc_auc_mean), sub("Baseline: ", "", best_bl$model), f3(best_bl$roc_auc_mean))),
      tags$li(sprintf("Permuted-label control: ROC-AUC %s. It is near chance; the small excess over 0.5 comes from networks differing in link prevalence, which network-size features can learn without seeing any link.", f3(ctl$roc_auc_mean))),
      tags$li(sprintf("Removing the most-connected pollinators first lowers robustness in %d of %d networks (median R %s vs %s; paired Wilcoxon p = %s).",
                      exs$n_degree_lower, exs$networks, f2(exs$R_degree_median), f2(exs$R_random_median), signif(exs$wilcoxon_p, 2))),
      tags$li(sprintf("In simulated trait-matching networks, trait features raise ROC-AUC from %s (structure only) to %s. Pair-level noise scores %s. Random species-level traits score %s alone because they act as species identifiers, and add nothing on top of structure.",
                      f3(tsim$roc_auc_mean[tsim$feature_set == "Structure only"]), f3(tsim$roc_auc_mean[tsim$feature_set == "Structure + traits"]),
                      f3(tsim$roc_auc_mean[tsim$feature_set == "Pair-level noise only"]), f3(tsim$roc_auc_mean[tsim$feature_set == "Uninformative traits only"]))))
  })

  output$dataset_table <- renderDT({
    d <- merge(ds, st[, c("network", "connectance")], by = "network")
    d <- d[order(-d$n_links), c("network", "location", "reference", "n_plants", "n_pollinators", "n_links", "total_visits", "connectance")]
    d$connectance <- round(d$connectance, 3)
    datatable(d, rownames = FALSE, options = list(pageLength = 24, dom = "t"),
              colnames = c("Network", "Location", "Source", "Plants", "Pollinators", "Links", "Visits", "Connectance"))
  })

  # --- structure ---
  output$struct_boxes <- renderUI({
    s <- st[st$network == input$net_struct, ]
    layout_column_wrap(width = 1/4,
      metric_box("Connectance", f3(s$connectance), sprintf("%d links / %d x %d", s$n_links, s$n_plants, s$n_pollinators)),
      metric_box("Nestedness NODF", f2(s$NODF), sprintf("z = %s vs curveball null", f2(s$NODF_z))),
      metric_box("Specialisation H2'", f3(s$H2), "0 = generalised, 1 = specialised"),
      metric_box("Modularity Q", f3(s$Q), sprintf("z = %s vs vaznull", f2(s$Q_z))))
  })
  output$matrix_plot <- renderPlotly({
    w <- nets[[input$net_struct]]
    w <- w[order(-rowSums(w > 0), -rowSums(w)), order(-colSums(w > 0), -colSums(w)), drop = FALSE]
    z <- if (input$mat_scale == "log") log1p(w) else (w > 0) * 1
    hover <- matrix(sprintf("Plant: %s<br>Pollinator: %s<br>Visits: %s", rownames(w)[row(w)], colnames(w)[col(w)], w), nrow(w))
    plot_ly(z = z, x = seq_len(ncol(w)), y = seq_len(nrow(w)), type = "heatmap", text = hover, hoverinfo = "text",
            colorscale = list(c(0, "#ffffff"), c(0.0001, "#d6e6f9"), c(1, "#0b4a96")), showscale = input$mat_scale == "log",
            colorbar = list(title = "log(1+visits)")) |>
      pl_layout(xaxis = list(title = sprintf("Pollinators (%d), by degree", ncol(w)), showticklabels = FALSE, showgrid = FALSE),
                yaxis = list(title = sprintf("Plants (%d), by degree", nrow(w)), autorange = "reversed", showticklabels = FALSE, showgrid = FALSE))
  })
  output$z_plot <- renderPlotly({
    d <- st[order(st$n_links), ]
    d$network <- factor(d$network, levels = d$network)
    plot_ly(d) |>
      add_markers(x = ~NODF_z, y = ~network, name = "Nestedness (NODF)", marker = list(color = BLUE, size = 9),
                  text = ~sprintf("%s<br>NODF %.1f (null %.1f), z = %.2f", network, NODF, NODF_null_mean, NODF_z), hoverinfo = "text") |>
      add_markers(x = ~Q_z, y = ~network, name = "Modularity (Q)", marker = list(color = ORANGE, size = 9, symbol = "diamond"),
                  text = ~sprintf("%s<br>Q %.3f (null %.3f), z = %.2f", network, Q, Q_null_mean, Q_z), hoverinfo = "text") |>
      pl_layout(shapes = list(list(type = "rect", x0 = -1.96, x1 = 1.96, y0 = 0, y1 = 1, yref = "paper", fillcolor = "#f1f1f1", line = list(width = 0), layer = "below")),
                xaxis = list(title = "z-score vs null model", gridcolor = GRID), yaxis = list(title = "", gridcolor = GRID))
  })
  output$struct_table <- renderDT({
    d <- st[, c("network", "n_plants", "n_pollinators", "n_links", "connectance", "NODF", "NODF_z", "wNODF", "H2", "Q", "Q_z")]
    datatable(d, rownames = FALSE, options = list(pageLength = 24, dom = "t"),
              colnames = c("Network", "Plants", "Pollinators", "Links", "Connectance", "NODF", "NODF z", "wNODF", "H2'", "Q", "Q z")) |>
      formatRound(c("connectance", "H2", "Q"), 3) |> formatRound(c("NODF", "NODF_z", "wNODF", "Q_z"), 2)
  })

  # --- link prediction ---
  output$bench_table <- renderDT({
    d <- data.frame(Model = bench$model,
                    `ROC-AUC` = sprintf("%s ± %s", f3(bench$roc_auc_mean), f3(bench$roc_auc_sd)),
                    `Average precision` = sprintf("%s ± %s", f3(bench$avg_precision_mean), f3(bench$avg_precision_sd)),
                    `Brier score` = ifelse(is.na(bench$brier_mean), "—", f3(bench$brier_mean)),
                    `Pooled ROC-AUC` = f3(bench$pooled_roc_auc), check.names = FALSE)
    datatable(d, rownames = FALSE, options = list(dom = "t", ordering = FALSE))
  })
  curve_plot <- function(d, x, y, xl, yl, ref) {
    p <- plot_ly()
    for (m in intersect(names(MODEL_COLS), unique(d$model))) {
      dm <- d[d$model == m, ]
      p <- add_lines(p, x = dm[[x]], y = dm[[y]], name = m, line = list(color = MODEL_COLS[[m]], width = 2,
                     dash = if (grepl("^Control", m)) "dot" else "solid"),
                     hovertemplate = paste0(m, "<br>", xl, " %{x:.3f}<br>", yl, " %{y:.3f}<extra></extra>"))
    }
    p |> pl_layout(xaxis = list(title = xl, range = c(0, 1), gridcolor = GRID), yaxis = list(title = yl, range = c(0, 1.02), gridcolor = GRID),
                   shapes = list(ref))
  }
  output$roc_plot <- renderPlotly(curve_plot(roc, "fpr", "tpr", "False positive rate", "True positive rate",
                                             list(type = "line", x0 = 0, y0 = 0, x1 = 1, y1 = 1, line = list(dash = "dash", color = INK2, width = 1))))
  output$pr_plot <- renderPlotly(curve_plot(prc, "recall", "precision", "Recall", "Precision",
                                            list(type = "line", x0 = 0, x1 = 1, y0 = design$prevalence, y1 = design$prevalence, line = list(dash = "dash", color = INK2, width = 1))))
  output$imp_plot <- renderPlotly({
    d <- fimp[order(fimp$importance_mean), ]
    d$label <- factor(FEATURE_LABELS[d$feature], levels = FEATURE_LABELS[d$feature])
    plot_ly(d, x = ~importance_mean, y = ~label, type = "bar", orientation = "h", marker = list(color = BLUE),
            error_x = list(type = "data", array = ~importance_sd, color = INK2, thickness = 1),
            hovertemplate = "%{y}<br>%{x:.4f}<extra></extra>") |>
      pl_layout(xaxis = list(title = "Mean decrease in accuracy when permuted", gridcolor = GRID), yaxis = list(title = ""), margin = list(l = 260))
  })
  output$lc_plot <- renderPlotly({
    plot_ly(lc, x = ~fraction * 100) |>
      add_ribbons(ymin = ~roc_auc_mean - roc_auc_sd, ymax = ~roc_auc_mean + roc_auc_sd, fillcolor = "rgba(37,125,224,0.15)",
                  line = list(width = 0), name = "± 1 SD", hoverinfo = "skip") |>
      add_trace(y = ~roc_auc_mean, type = "scatter", mode = "lines+markers", name = "Mean ROC-AUC",
                line = list(color = BLUE, width = 2), marker = list(color = BLUE, size = 8),
                text = ~sprintf("%d%% of training pairs (~%s)<br>ROC-AUC %.3f ± %.3f<br>%.1f%% of full-data AUC",
                                round(fraction * 100), format(round(n_train_mean), big.mark = ","), roc_auc_mean, roc_auc_sd, pct_of_full_auc),
                hoverinfo = "text") |>
      pl_layout(xaxis = list(title = "Labelled training pairs used (%)", dtick = 10, gridcolor = GRID), yaxis = list(title = "ROC-AUC", gridcolor = GRID), showlegend = FALSE)
  })
  output$lc_text <- renderUI({
    k95 <- lc$fraction[which(lc$pct_of_full_auc >= 95)[1]]; k99 <- lc$fraction[which(lc$pct_of_full_auc >= 99)[1]]
    p(class = "small muted", sprintf("50 runs per point (5 folds x 5 repetitions). The model reaches 95%% of its full-data ROC-AUC with %d%% of the labelled pairs and 99%% with %d%%.",
                                     round(100 * k95), round(100 * k99)))
  })
  output$pernet_plot <- renderPlotly({
    plot_ly(pernet, x = ~n_candidates, y = ~roc_auc, type = "scatter", mode = "markers", marker = list(color = BLUE, size = 9),
            text = ~sprintf("%s<br>%d links, %d candidates<br>ROC-AUC %.3f, AP %.3f", network, n_links, n_candidates, roc_auc, avg_precision),
            hoverinfo = "text") |>
      pl_layout(xaxis = list(title = "Candidate pairs (log scale)", type = "log", tickvals = c(100, 200, 500, 1000, 2000, 5000), ticktext = c("100", "200", "500", "1,000", "2,000", "5,000")), yaxis = list(title = "ROC-AUC", gridcolor = GRID),
                shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = 0.5, y1 = 0.5, line = list(dash = "dash", color = INK2, width = 1))))
  })
  output$calib_plot <- renderPlotly({
    p <- plot_ly()
    for (m in unique(calib$model)) {
      d <- calib[calib$model == m & calib$n >= 20, ]   # bins with < 20 pairs are too noisy to show
      p <- add_trace(p, x = d$pred, y = d$obs, type = "scatter", mode = "lines+markers", name = m,
                     line = list(color = MODEL_COLS[[m]], width = 2), marker = list(color = MODEL_COLS[[m]], size = 8),
                     text = sprintf("%s<br>mean predicted %.2f<br>observed rate %.2f<br>n = %d", m, d$pred, d$obs, d$n), hoverinfo = "text")
    }
    p |> pl_layout(xaxis = list(title = "Mean predicted probability (bin)", range = c(0, 1), gridcolor = GRID),
                   yaxis = list(title = "Observed link rate", range = c(0, 1), gridcolor = GRID),
                   shapes = list(list(type = "line", x0 = 0, y0 = 0, x1 = 1, y1 = 1, line = list(dash = "dash", color = INK2, width = 1))))
  })
  output$delong_table <- renderDT({
    d <- data.frame(Comparison = paste(delong$model_a, "vs", delong$model_b), `AUC A` = f3(delong$auc_a), `AUC B` = f3(delong$auc_b),
                    z = f2(delong$z), `p-value` = format.pval(delong$p_value, digits = 2, eps = 1e-16), check.names = FALSE)
    datatable(d, rownames = FALSE, options = list(dom = "t", ordering = FALSE))
  })

  # --- predictor ---
  observeEvent(input$pred_net, {
    w <- nets[[input$pred_net]]
    pl <- rownames(w)[order(-rowSums(w > 0))]
    updateSelectizeInput(session, "pred_plant", choices = pl, selected = pl[1], server = TRUE)
  })
  observeEvent(list(input$pred_net, input$pred_plant), {
    req(input$pred_plant)
    w <- nets[[input$pred_net]]
    req(input$pred_plant %in% rownames(w))
    v <- w[input$pred_plant, ]
    po <- names(sort(v, decreasing = TRUE))
    lab <- ifelse(v[po] > 0, sprintf("%s  (observed, %d visits)", po, v[po]), po)
    updateSelectizeInput(session, "pred_poll", choices = setNames(po, lab), selected = po[1], server = TRUE)
  })
  sel_pair <- reactive({
    req(input$pred_net, input$pred_plant, input$pred_poll)
    r <- pairs[pairs$network == input$pred_net & pairs$plant == input$pred_plant & pairs$pollinator == input$pred_poll, ]
    req(nrow(r) == 1)
    r
  })
  output$pred_card <- renderUI({
    r <- sel_pair()
    if (r$observed) {
      tagList(div(class = "pred-num", f3(r$prob)),
              p(class = "mt-2", tags$b("Recorded interaction"), sprintf(" (%d visits)", r$visits)),
              p(class = "small muted", "Out-of-fold probability: this link was deleted from the network before its features were computed and it was scored by a model that never saw it."))
    } else {
      pt <- predict(final_rf, r[, FEATURES], predict.all = TRUE)$predictions
      tree_p <- pt[1, "1", ]   # per-tree probability of class "1" (link); dimnames are the factor levels
      prob <- mean(tree_p); agree <- mean(tree_p > 0.5)
      w <- nets[[r$network]]
      rank_in_net <- mean(pairs$prob[pairs$network == r$network & !pairs$observed] <= prob)
      tagList(div(class = "pred-num", f3(prob)),
              p(class = "mt-2", tags$b("Not recorded in the field study")),
              p(class = "small", sprintf("Tree agreement: %.0f%% of the %d trees put this pair's link probability above 0.5.", 100 * agree, final_rf$num.trees)),
              p(class = "small", sprintf("Higher than %.1f%% of the %s unrecorded pairs in this network.", 100 * rank_in_net,
                                         format(sum(w == 0), big.mark = ","))),
              p(class = "small muted", "Computed live by the final random forest. A high value marks a plausible interaction missed by sampling, not a confirmed one."))
    }
  })
  output$pred_features <- renderDT({
    r <- sel_pair()
    net_rows <- pairs[pairs$network == r$network, FEATURES]
    d <- data.frame(Feature = unname(FEATURE_LABELS[FEATURES]), `This pair` = f3(unlist(r[, FEATURES])),
                    `Network median` = f3(vapply(net_rows, stats::median, 0)), check.names = FALSE)
    datatable(d, rownames = FALSE, options = list(dom = "t", pageLength = 20, ordering = FALSE))
  })
  output$top_missing <- renderDT({
    d <- pairs[pairs$network == input$pred_net & !pairs$observed, c("plant", "pollinator", "prob")]
    d <- head(d[order(-d$prob), ], 15)
    datatable(d, rownames = FALSE, colnames = c("Plant", "Pollinator", "Predicted probability"), options = list(dom = "t", pageLength = 15)) |>
      formatRound("prob", 3)
  })

  # --- co-extinction ---
  ext_res <- eventReactive(input$ext_run, {
    req(input$ext_net, input$ext_scen)
    w <- nets[[input$ext_net]]
    scen <- input$ext_scen
    withProgress(message = "Simulating co-extinction cascade", {
      ec <- extinction_curve(w, scen, nrep = if (scen == "random") input$ext_nrep else 1, seed = POLLINIA_SEED)
      other <- exc[exc$network == input$ext_net & exc$scenario != scen, ]
      ord <- removal_order(w, scen, seed = if (scen == "random") input$ext_seed else POLLINIA_SEED)
      list(net = input$ext_net, scen = scen, ec = ec, other = other, web = w, ord = ord,
           death = plant_death_step(w, ord))
    })
  }, ignoreNULL = FALSE)
  observeEvent(ext_res(), {
    r <- ext_res(); w <- r$web
    pol_rank <- order(order(-colSums(w > 0)))  # x-position of each pollinator
    pl_rank <- order(order(-rowSums(w > 0)))
    e <- which(w > 0, arr.ind = TRUE)
    session$sendCustomMessage("extinction-data", list(
      nPlants = nrow(w), nPolls = ncol(w), plantX = pl_rank - 1, pollX = pol_rank - 1,
      edges = unname(as.list(as.data.frame(t(e - 1)))), order = r$ord - 1, death = r$death,
      plantNames = rownames(w), pollNames = colnames(w)))
  })
  output$ext_boxes <- renderUI({
    r <- ext_res(); x <- exr[exr$network == r$net, ]
    layout_column_wrap(width = 1/3,
      metric_box(if (r$scen == "degree") "Robustness R (most-connected first)" else "Robustness R (random)", f3(r$ec$robustness), "area under the attack curve"),
      metric_box("Precomputed R, random removal", f3(x$R_random), "100 replicates"),
      metric_box("Precomputed R, most-connected first", f3(x$R_degree), "fixed degree order"))
  })
  output$ext_plot <- renderPlotly({
    r <- ext_res()
    lab <- c(degree = "Most-connected first", random = "Random removal (mean)")
    o <- r$other
    plot_ly() |>
      add_lines(x = r$ec$curve$removed, y = r$ec$curve$plants_surviving, name = paste(lab[[r$scen]], "(this run)"),
                line = list(color = if (r$scen == "degree") ORANGE else BLUE, width = 2.5, shape = "hv")) |>
      add_lines(x = o$removed, y = o$plants_surviving, name = paste(lab[[o$scenario[1]]], "(precomputed)"),
                line = list(color = if (o$scenario[1] == "degree") ORANGE else BLUE, width = 1.5, dash = "dot", shape = "hv")) |>
      pl_layout(xaxis = list(title = "Fraction of pollinators removed", range = c(0, 1), gridcolor = GRID),
                yaxis = list(title = "Fraction of plants surviving", range = c(0, 1.02), gridcolor = GRID))
  })
  output$ext_all <- renderPlotly({
    plot_ly(exr, x = ~R_random, y = ~R_degree, type = "scatter", mode = "markers",
            marker = list(color = BLUE, size = ~6 + 10 * connectance / max(connectance)),
            text = ~sprintf("%s<br>R random %.3f<br>R most-connected first %.3f<br>connectance %.3f", network, R_random, R_degree, connectance),
            hoverinfo = "text") |>
      pl_layout(xaxis = list(title = "Robustness, random removal", gridcolor = GRID), yaxis = list(title = "Robustness, most-connected first", gridcolor = GRID),
                shapes = list(list(type = "line", x0 = 0.3, y0 = 0.3, x1 = 1, y1 = 1, line = list(dash = "dash", color = INK2, width = 1))))
  })
  output$ext_text <- renderUI({
    ct <- excor[excor$metric == "connectance", ]
    p(class = "small muted", sprintf("Points below the dashed 1:1 line are networks that lose more plants when hubs disappear first (%d of %d; paired Wilcoxon p = %s). Marker size = connectance; Spearman correlation of targeted-removal robustness with connectance: rho = %s (p = %s).",
                                     exs$n_degree_lower, exs$networks, signif(exs$wilcoxon_p, 2), f2(ct$spearman_rho), signif(ct$p_value, 2)))
  })

  # --- trait simulation ---
  output$trait_plot <- renderPlotly({
    d <- tsim; d$feature_set <- factor(d$feature_set, levels = rev(d$feature_set))
    d$col <- ifelse(grepl("ninformative|noise", d$feature_set), "#8c8c8c", BLUE)
    plot_ly(d, x = ~roc_auc_mean, y = ~feature_set, type = "scatter", mode = "markers", marker = list(color = ~col, size = 11),
            error_x = list(type = "data", array = ~roc_auc_sd, color = INK2),
            text = ~sprintf("%s<br>ROC-AUC %.3f ± %.3f<br>AP %.3f<br>%d features", feature_set, roc_auc_mean, roc_auc_sd, avg_precision_mean, n_features),
            hoverinfo = "text") |>
      pl_layout(xaxis = list(title = "ROC-AUC", gridcolor = GRID), yaxis = list(title = ""), margin = list(l = 230),
                shapes = list(list(type = "line", x0 = 0.5, x1 = 0.5, yref = "paper", y0 = 0, y1 = 1, line = list(dash = "dash", color = INK2, width = 1))))
  })
  output$trait_text <- renderUI({
    g <- function(s) tsim$roc_auc_mean[tsim$feature_set == s]
    tagList(p(class = "small", sprintf("Simulated networks match the 24 field networks in size and link count (%s candidate pairs, link prevalence %s).",
                                       format(tdes$n_candidates, big.mark = ","), f3(tdes$prevalence))),
            p(class = "small", sprintf("Adding real trait-matching features to structure changes ROC-AUC from %s to %s; adding uninformative species traits gives %s.",
                                       f3(g("Structure only")), f3(g("Structure + traits")), f3(g("Structure + uninformative traits")))),
            p(class = "small", sprintf("Why do uninformative species traits alone score %s rather than 0.5? Each species keeps the same random values in every pair, so the forest uses them as species identifiers and learns how often each species interacts. Noise drawn per pair has no such identity and scores %s.",
                                       f3(g("Uninformative traits only")), f3(g("Pair-level noise only")))))
  })
  output$trait_imp <- renderPlotly({
    d <- timp[order(timp$importance_mean), ]
    lab <- c(FEATURE_LABELS, log_tongue = "log tongue length", log_tube = "log corolla-tube depth", log_body = "log body length",
             log_corolla = "log corolla width", log_tongue_tube_ratio = "log(tongue / tube)", tube_barrier = "Tube-depth barrier max(0, log(tube/tongue))",
             body_corolla_mismatch = "|log(body / corolla)|")
    d$label <- factor(lab[d$feature], levels = lab[d$feature])
    d$col <- ifelse(d$feature %in% FEATURES, "#a6a6a6", BLUE)
    plot_ly(d, x = ~importance_mean, y = ~label, type = "bar", orientation = "h", marker = list(color = ~col),
            hovertemplate = "%{y}<br>%{x:.4f}<extra></extra>") |>
      pl_layout(xaxis = list(title = "Permutation importance (blue = trait features)", gridcolor = GRID), yaxis = list(title = ""), margin = list(l = 300))
  })
}

shinyApp(ui, server)
