#' Apply Adaptive Light or Dark Theme to a ggplot2 Object for Shiny
#'
#' Harmonizes panel/plot backgrounds, gridlines, typography, and direct text
#' annotations when toggling between light and dark modes in [llmmetric_app()].
#'
#' @param p A `ggplot2::ggplot` object.
#' @param dark Logical; `TRUE` for dark mode styling, `FALSE` for light mode.
#' @return A styled `ggplot2::ggplot` object.
#' @noRd
apply_shiny_plot_theme <- function(p, dark = FALSE) {
  if (!inherits(p, "ggplot")) {
    return(p)
  }
  if (isTRUE(dark)) {
    bg_col <- "#0f172a"
    panel_col <- "#111827"
    grid_col <- "#334155"
    fg_col <- "#f8fafc"
    sub_col <- "#cbd5e1"

    # Lighten any dark fixed-color text annotations so bar/point labels stay readable
    for (i in seq_along(p$layers)) {
      ly <- p$layers[[i]]
      if (inherits(ly$geom, "GeomText") && !is.null(ly$aes_params$colour)) {
        col_val <- tolower(as.character(ly$aes_params$colour))
        if (col_val %in% c("#1f2937", "#4b5563", "#374151", "#000000", "black")) {
          p$layers[[i]]$aes_params$colour <- "#e2e8f0"
        }
      }
    }

    p +
      ggplot2::theme(
        plot.background = ggplot2::element_rect(fill = bg_col, color = NA),
        panel.background = ggplot2::element_rect(fill = panel_col, color = NA),
        panel.grid.major = ggplot2::element_line(color = grid_col, linewidth = 0.35),
        panel.grid.minor = ggplot2::element_blank(),
        text = ggplot2::element_text(color = fg_col),
        plot.title = ggplot2::element_text(color = fg_col, face = "bold"),
        plot.subtitle = ggplot2::element_text(color = sub_col),
        axis.text = ggplot2::element_text(color = sub_col),
        axis.title = ggplot2::element_text(color = fg_col),
        strip.text = ggplot2::element_text(color = fg_col, face = "bold"),
        strip.background = ggplot2::element_rect(fill = "#1e293b", color = NA),
        legend.background = ggplot2::element_rect(fill = bg_col, color = NA),
        legend.key = ggplot2::element_rect(fill = panel_col, color = NA),
        legend.text = ggplot2::element_text(color = sub_col),
        legend.title = ggplot2::element_text(color = fg_col)
      )
  } else {
    p +
      ggplot2::theme(
        plot.background = ggplot2::element_rect(fill = "#ffffff", color = NA),
        panel.background = ggplot2::element_rect(fill = "#ffffff", color = NA),
        panel.grid.major = ggplot2::element_line(color = "#e2e8f0", linewidth = 0.35),
        panel.grid.minor = ggplot2::element_blank(),
        plot.title = ggplot2::element_text(color = "#0f172a", face = "bold"),
        plot.subtitle = ggplot2::element_text(color = "#475569"),
        axis.text = ggplot2::element_text(color = "#334155"),
        axis.title = ggplot2::element_text(color = "#0f172a"),
        strip.text = ggplot2::element_text(color = "#1e1b4b", face = "bold"),
        legend.background = ggplot2::element_rect(fill = "#ffffff", color = NA)
      )
  }
}

#' Load default built-in ema_coded dataset without touching .GlobalEnv
#' @noRd
load_builtin_ema_coded <- function() {
  e <- new.env(parent = emptyenv())
  utils::data("ema_coded", package = "llmmetric", envir = e)
  tibble::as_tibble(e$ema_coded)
}

#' Build a KPI metric card for the Shiny studio
#' @noRd
llmmetric_kpi_card <- function(title, value, subtitle = NULL, accent = "#6366f1") {
  shiny::div(
    class = "llm-kpi-card",
    style = paste0("border-top: 4px solid ", accent, ";"),
    shiny::div(class = "llm-kpi-title", title),
    shiny::div(class = "llm-kpi-value", value),
    if (!is.null(subtitle)) shiny::div(class = "llm-kpi-sub", subtitle)
  )
}

#' Build the Interactive llmmetric Psychometric AI & PPI++ Studio
#'
#' Constructs a `bslib`/Shiny web application for interactive exploration of
#' Generalizability Theory (`g_study()`, `d_study()`), multi-rater agreement
#' (`irr_agreement()`), Prediction-Powered Inference (`ppi_lm()`, `ppi_mean()`,
#' `ppi_calibrated()`), Differential Prompt Functioning (`dpf_test()`),
#' subgroup PPI++ comparisons (`ppi_compare_groups()`), and joint
#' cost-reliability budget optimization (`optimize_coding_budget()`). Loads
#' the built-in [ema_coded] dataset by default and supports optional CSV upload
#' plus a live Light/Dark mode toggle with adaptive `ggplot2` diagnostics.
#'
#' Requires optional suggested packages `shiny` and `bslib`.
#'
#' @param data Optional `data.frame` (or `llm_coded_data`) to load in place
#'   of the built-in [ema_coded] dataset.
#'
#' @return A `"shiny.appobj"` object suitable for [shiny::runApp()] or
#'   interactive inspection without blocking.
#' @export
#'
#' @examples
#' if (requireNamespace("shiny", quietly = TRUE) &&
#'     requireNamespace("bslib", quietly = TRUE)) {
#'   app <- llmmetric_app()
#'   class(app)
#' }
llmmetric_app <- function(data = NULL) {
  rlang::check_installed(c("shiny", "bslib"))

  default_df <- if (is.null(data)) {
    load_builtin_ema_coded()
  } else {
    extract_data_frame(data, arg = "data")
  }

  shiny::shinyApp(
    ui = llmmetric_shiny_ui(),
    server = llmmetric_shiny_server(default_df)
  )
}

#' Build UI for the llmmetric Shiny Studio
#' @noRd
llmmetric_shiny_ui <- function() {
  app_theme <- bslib::bs_theme(
    version = 5,
    preset = "zephyr",
    primary = "#6366f1",
    secondary = "#f59e0b",
    success = "#10b981",
    info = "#38bdf8",
    warning = "#f59e0b",
    danger = "#ef4444"
  )

  studio_css <- "
    html, body { max-width: 100%; overflow-x: hidden; }
    .navbar { max-width: 100%; overflow-x: hidden; padding-left: 1rem; padding-right: 1rem; }
    .navbar-brand { flex-shrink: 1; min-width: 0; font-weight: 700; letter-spacing: -0.01em; white-space: nowrap; }
    .navbar .navbar-nav { flex-wrap: nowrap; align-items: center; }
    .navbar .nav-link { font-size: 0.9rem; padding-left: 0.6rem; padding-right: 0.6rem; white-space: nowrap; }
    [data-bs-theme='dark'] .btn-outline-secondary { color: #e2e8f0; border-color: #94a3b8; }
    [data-bs-theme='dark'] .btn-outline-secondary:hover { background-color: #334155; color: #ffffff; border-color: #cbd5e1; }
    .llm-hero {
      background: linear-gradient(120deg, #312e81 0%, #6366f1 50%, #f59e0b 100%);
      color: #ffffff;
      border-radius: 14px;
      padding: 1.15rem 1.45rem;
      margin-bottom: 1.1rem;
      box-shadow: 0 8px 24px rgba(49, 46, 129, 0.18);
    }
    .llm-hero h2 { margin: 0 0 0.25rem 0; font-size: 1.35rem; font-weight: 700; color: #ffffff; }
    .llm-hero p { margin: 0; font-size: 0.92rem; opacity: 0.94; color: #f8fafc; }
    .llm-kpi-grid {
      display: grid;
      grid-template-columns: repeat(auto-fit, minmax(150px, 1fr));
      gap: 0.75rem;
      margin-bottom: 1rem;
    }
    .llm-kpi-card {
      background: #ffffff;
      border: 1px solid var(--bs-border-color, #e2e8f0);
      border-radius: 12px;
      padding: 0.85rem 1rem;
      box-shadow: 0 2px 8px rgba(15, 23, 42, 0.05);
    }
    .llm-kpi-title {
      font-size: 0.76rem;
      text-transform: uppercase;
      letter-spacing: 0.05em;
      color: #64748b;
      font-weight: 600;
    }
    .llm-kpi-value {
      font-size: 1.45rem;
      font-weight: 700;
      margin-top: 0.2rem;
      color: #0f172a;
    }
    .llm-kpi-sub {
      font-size: 0.78rem;
      color: #64748b;
      margin-top: 0.15rem;
    }
    [data-bs-theme='dark'] .llm-kpi-card {
      background: #1e293b !important;
      border-color: #334155 !important;
      box-shadow: 0 2px 10px rgba(0, 0, 0, 0.35);
    }
    [data-bs-theme='dark'] .llm-kpi-title,
    [data-bs-theme='dark'] .llm-kpi-sub {
      color: #cbd5e1 !important;
    }
    [data-bs-theme='dark'] .llm-kpi-value {
      color: #f8fafc !important;
    }
  "

  hero_banner <- shiny::div(
    class = "llm-hero",
    shiny::h2("llmmetric Psychometric AI & PPI++ Studio"),
    shiny::p(
      "Treat large language models explicitly as fallible measurement instruments: ",
      "Generalizability Theory, multi-rater agreement, Differential Prompt Functioning, ",
      "Prediction-Powered Inference, and grant-budget optimization."
    )
  )

  bslib::page_navbar(
    title = shiny::span("llmmetric Studio"),
    theme = app_theme,
    fillable = FALSE,
    header = shiny::tagList(
      shiny::tags$head(shiny::tags$style(shiny::HTML(studio_css))),
      shiny::div(class = "container-fluid pt-3", hero_banner)
    ),
    bslib::nav_panel(
      title = "G-Study & D-Study",
      bslib::layout_sidebar(
        fillable = FALSE,
        sidebar = bslib::sidebar(
          title = "Design & Data Controls",
          width = 300,
          shiny::fileInput(
            "csv_upload",
            "Optional CSV Dataset (<= 5 MB)",
            accept = c("text/csv", ".csv")
          ),
          shiny::actionButton(
            "reset_data",
            "Reset to Built-In ema_coded",
            class = "btn-outline-secondary btn-sm w-100 mb-3"
          ),
          shiny::checkboxGroupInput(
            "g_facets",
            "Measurement Facets",
            choices = c("prompt", "model", "temperature"),
            selected = c("prompt", "model")
          ),
          shiny::sliderInput(
            "d_target",
            "Target Reliability (G / Erho^2)",
            min = 0.50, max = 0.98, value = 0.85, step = 0.01
          ),
          shiny::selectInput(
            "irr_level",
            "Agreement Scale (irr_agreement)",
            choices = c(
              "Interval" = "interval",
              "Ordinal" = "ordinal",
              "Nominal" = "nominal",
              "Ratio" = "ratio"
            ),
            selected = "interval"
          ),
          shiny::selectInput(
            "irr_rater",
            "Rater Column for Agreement",
            choices = c("prompt", "model"),
            selected = "prompt"
          )
        ),
        shiny::uiOutput("tab1_kpis"),
        bslib::layout_columns(
          col_widths = c(6, 6),
          fill = FALSE,
          bslib::card(
            fill = FALSE,
            bslib::card_header("G-Study Variance Decomposition"),
            shiny::plotOutput("g_plot", height = "370px")
          ),
          bslib::card(
            fill = FALSE,
            bslib::card_header("D-Study Reliability Projections"),
            shiny::plotOutput("d_plot", height = "370px")
          )
        ),
        bslib::layout_columns(
          col_widths = c(6, 6),
          fill = FALSE,
          bslib::card(
            fill = FALSE,
            bslib::card_header("Variance Components Table"),
            shiny::tableOutput("g_table")
          ),
          bslib::card(
            fill = FALSE,
            bslib::card_header("Krippendorff's Alpha & Gwet's AC1/AC2"),
            shiny::tableOutput("irr_table")
          )
        )
      )
    ),
    bslib::nav_panel(
      title = "PPI++ vs. Naive Inference",
      bslib::layout_sidebar(
        fillable = FALSE,
        sidebar = bslib::sidebar(
          title = "Inference Settings",
          width = 300,
          shiny::selectInput(
            "ppi_method",
            "Estimator Method",
            choices = c(
              "PPI++ (auto lambda)" = "ppi++",
              "Standard PPI (lambda = 1)" = "ppi",
              "Calibrated PPI++" = "calibrated"
            ),
            selected = "ppi++"
          ),
          shiny::selectInput(
            "ppi_model_type",
            "Target Model",
            choices = c(
              "Regression: human_score ~ x + group" = "lm_full",
              "Regression: human_score ~ x" = "lm_x",
              "Population Mean" = "mean"
            ),
            selected = "lm_full"
          ),
          shiny::sliderInput(
            "val_frac",
            "Human Validation Fraction",
            min = 0.15, max = 0.75, value = 0.42, step = 0.03
          ),
          shiny::selectInput(
            "ppi_conf",
            "Confidence Level",
            choices = c("90%" = 0.90, "95%" = 0.95, "99%" = 0.99),
            selected = 0.95
          )
        ),
        shiny::uiOutput("tab2_kpis"),
        bslib::card(
          fill = FALSE,
          bslib::card_header("Confidence Interval Comparison: Naive LLM vs. Human-Only vs. PPI++"),
          shiny::plotOutput("ppi_plot", height = "390px")
        ),
        bslib::card(
          fill = FALSE,
          bslib::card_header("Formatted APA 7th-Edition Comparison Table"),
          shiny::tableOutput("ppi_apa_table")
        )
      )
    ),
    bslib::nav_panel(
      title = "Subgroup Fairness & DPF",
      bslib::layout_sidebar(
        fillable = FALSE,
        sidebar = bslib::sidebar(
          title = "Fairness & Subgroup Controls",
          width = 300,
          shiny::selectInput(
            "dpf_plot_type",
            "DPF Diagnostic View",
            choices = c(
              "Subgroup Calibration Curves" = "curves",
              "Subgroup Bias Estimates" = "bias",
              "Per-Prompt DPF Screening" = "prompts"
            ),
            selected = "curves"
          ),
          shiny::selectInput(
            "sub_method",
            "Subgroup PPI Estimator",
            choices = c("PPI++ (optimal per group)" = "ppi++", "Standard PPI (lambda = 1)" = "ppi"),
            selected = "ppi++"
          ),
          shiny::selectInput(
            "sub_plot_type",
            "Subgroup PPI Plot",
            choices = c("Subgroup Means" = "groups", "Pairwise Contrasts" = "contrasts"),
            selected = "groups"
          ),
          shiny::selectInput(
            "sub_conf",
            "Confidence Level",
            choices = c("90%" = 0.90, "95%" = 0.95, "99%" = 0.99),
            selected = 0.95
          )
        ),
        shiny::uiOutput("tab3_kpis"),
        bslib::layout_columns(
          col_widths = c(6, 6),
          fill = FALSE,
          bslib::card(
            fill = FALSE,
            bslib::card_header("Differential Prompt Functioning (DPF)"),
            shiny::plotOutput("dpf_plot", height = "370px")
          ),
          bslib::card(
            fill = FALSE,
            bslib::card_header("Subgroup PPI++ Comparison"),
            shiny::plotOutput("sub_ppi_plot", height = "370px")
          )
        ),
        bslib::layout_columns(
          col_widths = c(6, 6),
          fill = FALSE,
          bslib::card(
            fill = FALSE,
            bslib::card_header("DPF Hypothesis Tests"),
            shiny::tableOutput("dpf_table")
          ),
          bslib::card(
            fill = FALSE,
            bslib::card_header("Subgroup PPI++ Pairwise Contrasts"),
            shiny::tableOutput("sub_contrast_table")
          )
        )
      )
    ),
    bslib::nav_panel(
      title = "Budget & Sample-Size Planner",
      bslib::layout_sidebar(
        fillable = FALSE,
        sidebar = bslib::sidebar(
          title = "Grant Budget Parameters",
          width = 300,
          shiny::numericInput("b_total", "Total Grant Budget ($)", value = 3000, min = 100, max = 500000, step = 100),
          shiny::numericInput("b_llm_cost", "Cost per LLM Call ($)", value = 0.02, min = 0.0001, max = 5, step = 0.005),
          shiny::numericInput("b_hum_cost", "Cost per Human Label ($)", value = 5.00, min = 0.10, max = 250, step = 0.50),
          shiny::numericInput("b_units", "Total Corpus Units (M)", value = 2000, min = 50, max = 100000, step = 100),
          shiny::sliderInput("b_r2", "Baseline LLM R^2", min = 0.20, max = 0.95, value = 0.72, step = 0.01),
          shiny::sliderInput("b_target_g", "Target G (Erho^2)", min = 0.50, max = 0.95, value = 0.85, step = 0.01),
          shiny::sliderInput("b_max_p", "Max Prompts", min = 1, max = 8, value = 5, step = 1),
          shiny::sliderInput("b_max_m", "Max Models", min = 1, max = 4, value = 3, step = 1)
        ),
        shiny::uiOutput("tab4_kpis"),
        bslib::card(
          fill = FALSE,
          bslib::card_header("Joint Cost-Reliability Budget Pareto Frontier"),
          shiny::plotOutput("budget_plot", height = "400px")
        ),
        bslib::card(
          fill = FALSE,
          bslib::card_header("Pareto-Optimal Resource Allocations"),
          shiny::tableOutput("budget_table")
        )
      )
    ),
    bslib::nav_spacer(),
    bslib::nav_item(bslib::input_dark_mode(id = "color_mode", mode = "light"))
  )
}

#' Build server function for the llmmetric Shiny Studio
#' @noRd
llmmetric_shiny_server <- function(default_df) {
  function(input, output, session) {
    rv_data <- shiny::reactiveVal(default_df)

    shiny::observeEvent(input$csv_upload, {
      file_info <- input$csv_upload
      if (is.null(file_info) || !file.exists(file_info$datapath)) {
        return()
      }
      if (isTRUE(file_info$size > 5 * 1024 * 1024)) {
        shiny::showNotification("Uploaded CSV exceeds the 5 MB limit.", type = "error")
        return()
      }
      uploaded <- tryCatch(
        tibble::as_tibble(utils::read.csv(file_info$datapath, stringsAsFactors = FALSE)),
        error = function(e) {
          shiny::showNotification(paste("Failed to parse CSV:", conditionMessage(e)), type = "error")
          NULL
        }
      )
      if (!is.null(uploaded)) {
        req_cols <- c("unit_id", "llm_score")
        if (!all(req_cols %in% names(uploaded))) {
          shiny::showNotification(
            "Uploaded CSV must include at least 'unit_id' and 'llm_score' columns.",
            type = "warning"
          )
          return()
        }
        rv_data(uploaded)
        shiny::showNotification(
          paste0("Loaded ", nrow(uploaded), " rows from uploaded CSV."),
          type = "message"
        )
      }
    })

    shiny::observeEvent(input$reset_data, {
      rv_data(default_df)
    })

    is_dark <- shiny::reactive({
      identical(input$color_mode, "dark")
    })

    # Active facets that have >= 2 distinct levels in current dataset
    active_facets <- shiny::reactive({
      df <- rv_data()
      sel <- input$g_facets
      if (is.null(sel) || length(sel) == 0L) {
        sel <- c("prompt", "model")
      }
      valid <- sel[vapply(sel, function(col) {
        col %in% names(df) && length(unique(df[[col]][!is.na(df[[col]])])) >= 2L
      }, logical(1L))]
      shiny::validate(
        shiny::need(
          length(valid) >= 1L,
          "Select at least one facet column with 2 or more distinct levels in the active dataset."
        )
      )
      valid
    })

    g_res <- shiny::reactive({
      df <- rv_data()
      facets <- active_facets()
      g_study(df, score_col = "llm_score", id_col = "unit_id", facets = facets)
    })

    d_res <- shiny::reactive({
      g <- g_res()
      d_study(g, target = input$d_target %||% 0.85)
    })

    irr_res <- shiny::reactive({
      df <- rv_data()
      r_col <- input$irr_rater %||% "prompt"
      if (!(r_col %in% names(df)) || length(unique(df[[r_col]])) < 2L) {
        r_col <- active_facets()[1L]
      }
      lvl <- input$irr_level %||% "interval"
      # Collapse across non-rater facets when multiple exist so (item, rater) is unique
      agg_r <- aggregate_scores(df, score_col = "llm_score", id_col = "unit_id", by = r_col)
      if (lvl %in% c("nominal", "ordinal")) {
        agg_r$llm_cat <- paste0("B", as.integer(cut(agg_r$llm_score, breaks = 4L, labels = FALSE)))
        irr_agreement(agg_r, item_col = "unit_id", rater_col = r_col, score_col = "llm_cat", level = lvl)
      } else if (identical(lvl, "ratio")) {
        agg_r$llm_pos <- pmax(agg_r$llm_score - min(agg_r$llm_score, na.rm = TRUE), 0)
        irr_agreement(agg_r, item_col = "unit_id", rater_col = r_col, score_col = "llm_pos", level = "ratio")
      } else {
        irr_agreement(agg_r, item_col = "unit_id", rater_col = r_col, score_col = "llm_score", level = "interval")
      }
    })

    output$tab1_kpis <- shiny::renderUI({
      g <- g_res()
      irr <- irr_res()
      shiny::div(
        class = "llm-kpi-grid",
        llmmetric_kpi_card("Observed G (Erho^2)", fmt_num(g$g_coef), paste0("SEM(rel) = ", fmt_num(g$sem_relative)), "#6366f1"),
        llmmetric_kpi_card("Dependability (Phi)", fmt_num(g$phi_coef), paste0("SEM(abs) = ", fmt_num(g$sem_absolute)), "#f59e0b"),
        llmmetric_kpi_card("Krippendorff's Alpha", fmt_num(irr$krippendorff_alpha), paste0("Scale: ", irr$level), "#10b981"),
        llmmetric_kpi_card(paste0("Gwet's ", irr$gwet_type), fmt_num(irr$gwet_ac), paste0("Agreement: ", fmt_num(100 * irr$percent_agreement, 1L), "%"), "#38bdf8")
      )
    })

    output$g_plot <- shiny::renderPlot({
      apply_shiny_plot_theme(autoplot(g_res()), dark = is_dark())
    })

    output$d_plot <- shiny::renderPlot({
      apply_shiny_plot_theme(autoplot(d_res()), dark = is_dark())
    })

    output$g_table <- shiny::renderTable({
      vc <- g_res()$variance_components
      tibble::tibble(
        Component = vc$component,
        Variance = round(vc$variance, 4L),
        SD = round(vc$sd, 3L),
        `Share (%)` = round(vc$pct_total, 1L),
        Role = vc$role
      )
    }, striped = TRUE, hover = TRUE, width = "100%")

    output$irr_table <- shiny::renderTable({
      m <- irr_res()$metrics
      tibble::tibble(
        Metric = m$label,
        Estimate = round(m$estimate, 3L)
      )
    }, striped = TRUE, hover = TRUE, width = "100%")

    # Unit-level aggregated dataset for PPI++ and subgroup tabs
    unit_df <- shiny::reactive({
      df <- rv_data()
      aggregate_scores(df, score_col = "llm_score", id_col = "unit_id")
    })

    # Apply interactive validation fraction subsampling safely using withr::with_seed
    ppi_data <- shiny::reactive({
      udf <- unit_df()
      shiny::validate(
        shiny::need(
          "human_score" %in% names(udf) && sum(!is.na(udf$human_score)) >= 10L,
          "Dataset must contain 'human_score' with at least 10 labeled validation units."
        )
      )
      lab_idx <- which(!is.na(udf$human_score))
      target_n <- max(12L, as.integer(round((input$val_frac %||% 0.42) * nrow(udf))))
      keep_n <- min(target_n, length(lab_idx))
      if (keep_n < length(lab_idx)) {
        drop_idx <- withr::with_seed(2026L, sample(lab_idx, size = length(lab_idx) - keep_n))
        udf$human_score[drop_idx] <- NA_real_
      }
      udf
    })

    ppi_fit <- shiny::reactive({
      df <- ppi_data()
      meth <- input$ppi_method %||% "ppi++"
      mtype <- input$ppi_model_type %||% "lm_full"
      cl <- as.numeric(input$ppi_conf %||% 0.95)

      if (identical(mtype, "mean")) {
        lam <- if (identical(meth, "ppi")) 1 else "auto"
        return(suppressWarnings(ppi_mean(df, truth_col = "human_score", pred_col = "llm_score", lambda = lam, conf_level = cl)))
      }

      has_x <- "x" %in% names(df)
      has_g <- "group" %in% names(df) && length(unique(df$group[!is.na(df$group)])) >= 2L
      form <- if (identical(mtype, "lm_full") && has_x && has_g) {
        stats::as.formula("human_score ~ x + group")
      } else if (has_x) {
        stats::as.formula("human_score ~ x")
      } else {
        stats::as.formula("human_score ~ 1")
      }

      if (identical(meth, "calibrated")) {
        suppressWarnings(ppi_calibrated(form, data = df, pred_col = "llm_score", conf_level = cl))
      } else {
        suppressWarnings(ppi_lm(form, data = df, pred_col = "llm_score", method = meth, conf_level = cl))
      }
    })

    output$tab2_kpis <- shiny::renderUI({
      fit <- ppi_fit()
      eff <- fit$efficiency
      eff_gain <- if (!is.null(eff) && "var_ratio_vs_human" %in% names(eff)) {
        mean(eff$var_ratio_vs_human, na.rm = TRUE)
      } else {
        NA_real_
      }
      se_red_pct <- if (!is.null(eff) && "se_reduction_pct" %in% names(eff)) {
        mean(eff$se_reduction_pct, na.rm = TRUE)
      } else {
        NA_real_
      }
      lam_val <- if (is.numeric(fit$lambda)) mean(fit$lambda, na.rm = TRUE) else NA_real_

      shiny::div(
        class = "llm-kpi-grid",
        llmmetric_kpi_card("Power-Tuning Lambda", fmt_num(lam_val), paste0("Method: ", toupper(fit$method)), "#6366f1"),
        llmmetric_kpi_card("Effective n Gain", paste0(fmt_num(eff_gain, 2L), "x"), "Variance ratio vs. human-only", "#10b981"),
        llmmetric_kpi_card("SE Reduction", paste0(fmt_num(se_red_pct, 1L), "%"), "Mean SE reduction vs. human-only", "#f59e0b"),
        llmmetric_kpi_card("Labeled / Unlabeled", paste0(fit$n_labeled, " / ", fit$n_unlabeled), paste0("Total M = ", fit$n_labeled + fit$n_unlabeled), "#38bdf8")
      )
    })

    output$ppi_plot <- shiny::renderPlot({
      apply_shiny_plot_theme(autoplot(ppi_fit()), dark = is_dark())
    })

    output$ppi_apa_table <- shiny::renderTable({
      format_apa_table(ppi_fit(), format = "tibble")$table
    }, striped = TRUE, hover = TRUE, width = "100%")

    # Tab 3: Subgroup Fairness & DPF
    dpf_res <- shiny::reactive({
      df <- rv_data()
      shiny::validate(
        shiny::need(
          all(c("human_score", "group") %in% names(df)),
          "Dataset must contain 'human_score' and 'group' columns for DPF analysis."
        )
      )
      p_col <- if ("prompt" %in% names(df) && length(unique(df$prompt)) >= 2L) "prompt" else NULL
      suppressWarnings(dpf_test(
        df,
        score_col = "llm_score",
        truth_col = "human_score",
        group_col = "group",
        prompt_col = p_col,
        id_col = "unit_id"
      ))
    })

    sub_ppi_res <- shiny::reactive({
      udf <- unit_df()
      shiny::validate(
        shiny::need(
          all(c("human_score", "group") %in% names(udf)),
          "Dataset must contain 'human_score' and 'group' columns for subgroup PPI++."
        )
      )
      ppi_compare_groups(
        udf,
        group_col = "group",
        truth_col = "human_score",
        pred_col = "llm_score",
        method = input$sub_method %||% "ppi++",
        conf_level = as.numeric(input$sub_conf %||% 0.95)
      )
    })

    output$tab3_kpis <- shiny::renderUI({
      dpf <- dpf_res()
      sub <- sub_ppi_res()
      u_row <- dpf$tests[dpf$tests$test == "uniform", , drop = FALSE]
      u_p <- if (nrow(u_row) > 0L) u_row$p_value[1L] else NA_real_
      c1 <- sub$contrasts[1L, , drop = FALSE]
      naive_c <- sub$contrast_benchmarks[
        sub$contrast_benchmarks$contrast == c1$contrast[1L] &
          sub$contrast_benchmarks$method == "naive_llm",
        , drop = FALSE
      ]
      naive_bias <- if (nrow(naive_c) > 0L) naive_c$estimate[1L] - c1$estimate[1L] else NA_real_

      shiny::div(
        class = "llm-kpi-grid",
        llmmetric_kpi_card("DPF Detected", if (isTRUE(dpf$dpf_detected)) "YES" else "NO", paste0("Groups: ", paste(sub$groups, collapse = " vs. ")), if (isTRUE(dpf$dpf_detected)) "#ef4444" else "#10b981"),
        llmmetric_kpi_card("Uniform DPF p-value", fmt_pval(u_p), "Conditional on human truth", "#f59e0b"),
        llmmetric_kpi_card("PPI++ Contrast", fmt_num(c1$estimate[1L]), paste0("p = ", fmt_pval(c1$p_value[1L])), "#6366f1"),
        llmmetric_kpi_card("Naive LLM Contrast Bias", fmt_num(naive_bias), "Naive minus PPI++ contrast", "#38bdf8")
      )
    })

    output$dpf_plot <- shiny::renderPlot({
      apply_shiny_plot_theme(autoplot(dpf_res(), type = input$dpf_plot_type %||% "curves"), dark = is_dark())
    })

    output$sub_ppi_plot <- shiny::renderPlot({
      apply_shiny_plot_theme(autoplot(sub_ppi_res(), type = input$sub_plot_type %||% "groups"), dark = is_dark())
    })

    output$dpf_table <- shiny::renderTable({
      t_df <- dpf_res()$tests
      tibble::tibble(
        Test = t_df$test,
        Statistic = round(t_df$statistic, 3L),
        df = round(t_df$df, 1L),
        `p-value` = fmt_pval(t_df$p_value),
        `Delta R^2` = round(t_df$delta_r2, 4L),
        Magnitude = t_df$magnitude
      )
    }, striped = TRUE, hover = TRUE, width = "100%")

    output$sub_contrast_table <- shiny::renderTable({
      cb <- sub_ppi_res()$contrast_benchmarks
      tibble::tibble(
        Contrast = cb$contrast,
        Method = toupper(cb$method),
        Estimate = round(cb$estimate, 3L),
        SE = round(cb$std_error, 3L),
        `CI Low` = round(cb$conf_low, 3L),
        `CI High` = round(cb$conf_high, 3L),
        `p-value` = fmt_pval(cb$p_value)
      )
    }, striped = TRUE, hover = TRUE, width = "100%")

    # Tab 4: Joint Budget & Sample-Size Planner
    budget_res <- shiny::reactive({
      g <- g_res()
      suppressWarnings(optimize_coding_budget(
        g_study = g,
        total_budget = max(as.numeric(input$b_total %||% 3000), 10),
        cost_per_llm_call = max(as.numeric(input$b_llm_cost %||% 0.02), 0),
        cost_per_human_label = max(as.numeric(input$b_hum_cost %||% 5), 0.01),
        n_total_units = max(as.integer(input$b_units %||% 2000), 10L),
        r2_llm = as.numeric(input$b_r2 %||% 0.72),
        max_prompts = as.integer(input$b_max_p %||% 5L),
        max_models = as.integer(input$b_max_m %||% 3L),
        target_g = as.numeric(input$b_target_g %||% 0.85)
      ))
    })

    output$tab4_kpis <- shiny::renderUI({
      bp <- budget_res()
      if (nrow(bp$recommended) == 0L) {
        return(shiny::div(
          class = "llm-kpi-grid",
          llmmetric_kpi_card("Optimal Design", "Infeasible", "Increase grant budget", "#ef4444"),
          llmmetric_kpi_card("Human-Only Baseline", as.character(bp$human_only_n), "Labels at 100% human spend", "#f59e0b")
        ))
      }
      r <- bp$recommended[1L, , drop = FALSE]
      shiny::div(
        class = "llm-kpi-grid",
        llmmetric_kpi_card("Optimal Allocation", paste0(r$n_prompts, "p x ", r$n_models, "m"), paste0("G = ", fmt_num(r$g_coef), " | R^2 = ", fmt_num(r$r2_projected)), "#6366f1"),
        llmmetric_kpi_card("Human Validation n", as.character(r$n_human), paste0("Human spend: $", fmt_num(r$human_cost, 0L)), "#f59e0b"),
        llmmetric_kpi_card("PPI++ Effective n", fmt_num(r$effective_n, 1L), paste0("vs. human-only n = ", bp$human_only_n), "#10b981"),
        llmmetric_kpi_card("Precision Gain", paste0(fmt_num(r$precision_gain, 2L), "x"), paste0("Total cost: $", fmt_num(r$total_cost, 0L)), "#38bdf8")
      )
    })

    output$budget_plot <- shiny::renderPlot({
      apply_shiny_plot_theme(autoplot(budget_res()), dark = is_dark())
    })

    output$budget_table <- shiny::renderTable({
      pf <- budget_res()$pareto_frontier
      if (nrow(pf) == 0L) {
        return(tibble::tibble(Status = "No feasible allocations within the configured budget."))
      }
      tibble::tibble(
        Prompts = pf$n_prompts,
        Models = pf$n_models,
        `Human n` = pf$n_human,
        `LLM Cost ($)` = round(pf$llm_cost, 2L),
        `Total Cost ($)` = round(pf$total_cost, 2L),
        `G (Erho^2)` = round(pf$g_coef, 3L),
        `Projected R^2` = round(pf$r2_projected, 3L),
        `Effective n` = round(pf$effective_n, 1L),
        `Gain` = paste0(fmt_num(pf$precision_gain, 2L), "x")
      )
    }, striped = TRUE, hover = TRUE, width = "100%")
  }
}

#' Launch the Interactive llmmetric Psychometric AI & PPI++ Studio
#'
#' Launches [llmmetric_app()] in a browser (or returns the `"shiny.appobj"`
#' directly without blocking when `launch = FALSE`). Requires optional suggested
#' packages `shiny` and `bslib`.
#'
#' @param launch.browser Logical; open the studio in a web browser when
#'   `launch = TRUE`. Defaults to `interactive()`.
#' @param port Optional integer port number passed to [shiny::runApp()].
#' @param launch Logical; if `TRUE` (default), launches the Shiny server via
#'   [shiny::runApp()]. If `FALSE`, returns the `"shiny.appobj"` cleanly
#'   without starting a blocking event loop.
#' @param ... Additional arguments passed to [shiny::runApp()] when
#'   `launch = TRUE`.
#'
#' @return When `launch = FALSE`, returns a `"shiny.appobj"`. When
#'   `launch = TRUE`, runs the Shiny application via [shiny::runApp()].
#' @export
#'
#' @examples
#' if (requireNamespace("shiny", quietly = TRUE) &&
#'     requireNamespace("bslib", quietly = TRUE)) {
#'   app <- run_llmmetric_app(launch = FALSE)
#'   inherits(app, "shiny.appobj")
#' }
run_llmmetric_app <- function(launch.browser = interactive(),
                              port = NULL,
                              launch = TRUE,
                              ...) {
  assert_flag(launch.browser, "launch.browser")
  assert_flag(launch, "launch")
  assert_scalar_numeric(port, "port", min = 1, max = 65535, allow_null = TRUE)
  rlang::check_installed(c("shiny", "bslib"))

  app <- llmmetric_app()
  if (isFALSE(launch)) {
    return(app)
  }
  shiny::runApp(
    appDir = app,
    port = if (is.null(port)) getOption("shiny.port") else as.integer(port),
    launch.browser = launch.browser,
    ...
  )
}
