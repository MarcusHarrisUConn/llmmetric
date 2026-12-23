#' Joint Cost-Reliability Budget Optimizer for LLM Coding and PPI++ Validation
#'
#' Computes the joint Pareto frontier across multi-facet LLM coding allocations
#' `(n_prompts, n_models)` and human validation sample size `n_human` under a
#' fixed research grant budget (`total_budget`). Couples Generalizability Theory
#' D-study reliability projections (`Erho^2`) with Prediction-Powered Inference
#' (PPI++) asymptotic variance to find the allocation that maximizes effective
#' downstream sample size (minimizes relative variance) while respecting cost
#' and reliability constraints.
#'
#' For each candidate design `(n_prompts, n_models)`, the projected LLM
#' reliability \eqn{G(n_p, n_m)} scales baseline human-LLM predictive accuracy
#' via Spearman-Brown disattenuation
#' \eqn{R^2(n_p, n_m) = \min(0.9999,\; r^2_{\mathrm{llm}} \cdot G(n_p, n_m) / G_{\mathrm{obs}})}.
#' Spending `n_total_units * n_prompts * n_models * cost_per_llm_call` on LLM
#' coding leaves `n_human = floor((total_budget - llm_cost) / cost_per_human_label)`
#' human validation annotations (capped at `n_total_units`), yielding PPI++
#' relative variance
#' \eqn{V_{\mathrm{PPI++}} = \frac{1}{n_h}\left(1 - R^2(n_p, n_m)\frac{M - n_h}{M}\right)}
#' and effective sample size \eqn{n_{\mathrm{eff}} = 1 / V_{\mathrm{PPI++}}}.
#'
#' @param g_study An `"llm_g_study"` object returned by [g_study()].
#' @param total_budget Positive total grant budget (same currency unit as
#'   `cost_per_llm_call` and `cost_per_human_label`).
#' @param cost_per_llm_call Non-negative cost per single LLM API/inference call
#'   (one unit scored by one prompt and one model).
#' @param cost_per_human_label Positive cost per human gold-standard annotation.
#' @param n_total_units Positive integer total number of corpus units `M` to
#'   score with the LLM.
#' @param r2_llm Baseline squared human-LLM correlation \eqn{R^2 \in (0, 1)}
#'   at the observed G-study design. Default `0.65`.
#' @param min_human Minimum acceptable human validation sample size. Default
#'   `30L`.
#' @param max_prompts Maximum number of prompts to evaluate (`1:max_prompts`).
#'   Default `5L`.
#' @param max_models Maximum number of models to evaluate (`1:max_models`).
#'   Default `3L`.
#' @param target_g Minimum target Generalizability coefficient \eqn{E\rho^2}
#'   in `(0, 1)`. Default `0.80`.
#'
#' @return An S3 object of class `"llm_budget_plan"` containing:
#'   - `grid`: tibble of all evaluated `(n_prompts, n_models, n_human)` designs
#'     with costs, projected `g_coef`, `phi_coef`, `r2_projected`,
#'     `relative_var`, `relative_se`, `effective_n`, `precision_gain`,
#'     `meets_target_g`, `feasible`, and `pareto_optimal`.
#'   - `pareto_frontier`: subset of feasible Pareto-optimal allocations
#'     (non-dominated in `(g_coef, effective_n)`).
#'   - `recommended`: 1-row tibble of the recommended optimal allocation (or
#'     empty tibble if no allocation is feasible within `total_budget`).
#'   - `human_only_n`: number of human labels affordable if 100% of
#'     `total_budget` were spent on human labeling alone.
#'   - `params`: list of input budget and design parameters.
#' @export
#'
#' @examples
#' data(ema_coded)
#' g <- g_study(ema_coded, score_col = "llm_score", facets = c("prompt", "model"))
#' plan <- optimize_coding_budget(
#'   g,
#'   total_budget = 2500,
#'   cost_per_llm_call = 0.02,
#'   cost_per_human_label = 5,
#'   n_total_units = 2000,
#'   r2_llm = 0.72,
#'   target_g = 0.85
#' )
#' plan
optimize_coding_budget <- function(g_study,
                                   total_budget,
                                   cost_per_llm_call,
                                   cost_per_human_label,
                                   n_total_units,
                                   r2_llm = 0.65,
                                   min_human = 30L,
                                   max_prompts = 5L,
                                   max_models = 3L,
                                   target_g = 0.80) {
  if (!inherits(g_study, "llm_g_study")) {
    cli::cli_abort("{.arg g_study} must be an {.cls llm_g_study} object returned by {.fn g_study}.")
  }
  assert_scalar_numeric(total_budget, "total_budget", min = 1e-6)
  assert_scalar_numeric(cost_per_llm_call, "cost_per_llm_call", min = 0)
  assert_scalar_numeric(cost_per_human_label, "cost_per_human_label", min = 1e-9)
  assert_scalar_numeric(n_total_units, "n_total_units", min = 2)
  n_total_units <- as.integer(round(n_total_units))
  assert_scalar_numeric(r2_llm, "r2_llm", min = 1e-6, max = 1 - 1e-6)
  assert_scalar_numeric(min_human, "min_human", min = 2)
  min_human <- as.integer(round(min_human))
  assert_scalar_numeric(max_prompts, "max_prompts", min = 1, max = 100)
  max_prompts <- as.integer(round(max_prompts))
  assert_scalar_numeric(max_models, "max_models", min = 1, max = 50)
  max_models <- as.integer(round(max_models))
  assert_scalar_numeric(target_g, "target_g", min = 1e-6, max = 1 - 1e-6)

  facets <- g_study$facets
  prompt_facet <- if ("prompt" %in% facets) {
    "prompt"
  } else if ("prompt_id" %in% facets) {
    "prompt_id"
  } else {
    facets[1L]
  }
  remaining_facets <- setdiff(facets, prompt_facet)
  model_facet <- if ("model" %in% remaining_facets) {
    "model"
  } else if (length(remaining_facets) >= 1L) {
    remaining_facets[1L]
  } else {
    NULL
  }

  p_seq <- seq_len(max_prompts)
  m_seq <- if (!is.null(model_facet)) seq_len(max_models) else 1L

  grid_df <- expand.grid(
    n_prompts = p_seq,
    n_models = m_seq,
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )

  n_designs <- nrow(grid_df)
  vc_tbl <- g_study$variance_components
  g_obs <- if (is.finite(g_study$g_coef) && g_study$g_coef > 1e-6) g_study$g_coef else 1
  n_rep <- as.integer(g_study$n_replicates %||% 1L)

  min_human_eff <- min(min_human, n_total_units)
  human_only_n <- min(n_total_units, as.integer(floor(total_budget / cost_per_human_label)))

  g_vec <- numeric(n_designs)
  phi_vec <- numeric(n_designs)
  r2_vec <- numeric(n_designs)
  calls_unit_vec <- integer(n_designs)
  total_calls_vec <- numeric(n_designs)
  llm_cost_vec <- numeric(n_designs)
  n_human_vec <- integer(n_designs)
  n_unlab_vec <- integer(n_designs)
  human_cost_vec <- numeric(n_designs)
  total_cost_vec <- numeric(n_designs)
  rel_var_vec <- numeric(n_designs)
  rel_se_vec <- numeric(n_designs)
  eff_n_vec <- numeric(n_designs)
  gain_vec <- numeric(n_designs)
  feasible_vec <- logical(n_designs)

  for (i in seq_len(n_designs)) {
    np <- grid_df$n_prompts[i]
    nm <- grid_df$n_models[i]

    nf <- as.numeric(g_study$n_facets)
    names(nf) <- facets
    nf[[prompt_facet]] <- np
    if (!is.null(model_facet)) {
      nf[[model_facet]] <- nm
    }

    rel <- compute_g_reliability(vc_tbl, n_facets = nf, n_replicates = n_rep)
    g_i <- rel$g_coef
    phi_i <- rel$phi_coef
    g_vec[i] <- g_i
    phi_vec[i] <- phi_i

    # Reliability-coupled squared human-LLM correlation via attenuation scaling
    r2_i <- if (is.finite(g_i) && g_i > 0) {
      min(0.9999, max(0, r2_llm * (g_i / g_obs)))
    } else {
      0
    }
    r2_vec[i] <- r2_i

    # Fixed extra facets (if > 2 facets exist in g_study) also contribute to LLM calls
    extra_facets <- setdiff(facets, c(prompt_facet, model_facet))
    extra_mult <- if (length(extra_facets) > 0L) prod(as.numeric(nf[extra_facets])) else 1
    calls_u <- as.integer(round(np * nm * extra_mult * n_rep))
    tot_calls <- as.numeric(n_total_units) * calls_u
    c_llm <- tot_calls * cost_per_llm_call

    calls_unit_vec[i] <- calls_u
    total_calls_vec[i] <- tot_calls
    llm_cost_vec[i] <- c_llm

    rem_budget <- total_budget - c_llm
    if (rem_budget >= 0) {
      nh <- min(n_total_units, as.integer(floor(rem_budget / cost_per_human_label)))
    } else {
      nh <- 0L
    }
    nu <- max(n_total_units - nh, 0L)
    c_hum <- nh * cost_per_human_label
    c_tot <- c_llm + c_hum
    is_feas <- (rem_budget >= -1e-9) && (nh >= min_human_eff)

    n_human_vec[i] <- nh
    n_unlab_vec[i] <- nu
    human_cost_vec[i] <- c_hum
    total_cost_vec[i] <- c_tot
    feasible_vec[i] <- is_feas

    if (is_feas && nh > 0L) {
      unlab_share <- nu / n_total_units
      v_rel <- (1 / nh) * max(1 - r2_i * unlab_share, 1 / n_total_units)
      eff_n <- min(1 / v_rel, as.numeric(n_total_units))
      v_rel <- 1 / eff_n
      rel_var_vec[i] <- v_rel
      rel_se_vec[i] <- sqrt(v_rel)
      eff_n_vec[i] <- eff_n
      gain_vec[i] <- if (human_only_n > 0L) eff_n / human_only_n else NA_real_
    } else {
      rel_var_vec[i] <- NA_real_
      rel_se_vec[i] <- NA_real_
      eff_n_vec[i] <- NA_real_
      gain_vec[i] <- NA_real_
    }
  }

  meets_g <- !is.na(g_vec) & (g_vec >= target_g)

  res_tbl <- tibble::tibble(
    n_prompts = as.integer(grid_df$n_prompts),
    n_models = as.integer(grid_df$n_models),
    calls_per_unit = calls_unit_vec,
    total_llm_calls = total_calls_vec,
    n_human = n_human_vec,
    n_unlabeled = n_unlab_vec,
    llm_cost = llm_cost_vec,
    human_cost = human_cost_vec,
    total_cost = total_cost_vec,
    g_coef = g_vec,
    phi_coef = phi_vec,
    r2_projected = r2_vec,
    relative_var = rel_var_vec,
    relative_se = rel_se_vec,
    effective_n = eff_n_vec,
    precision_gain = gain_vec,
    meets_target_g = meets_g,
    feasible = feasible_vec,
    pareto_optimal = FALSE
  )

  # Identify Pareto frontier among feasible allocations in (g_coef [max], effective_n [max])
  feas_idx <- which(res_tbl$feasible & is.finite(res_tbl$effective_n))
  if (length(feas_idx) > 0L) {
    pareto_flags <- vapply(feas_idx, function(i) {
      gi <- res_tbl$g_coef[i]
      ei <- res_tbl$effective_n[i]
      dominated <- any(vapply(feas_idx, function(j) {
        if (i == j) return(FALSE)
        gj <- res_tbl$g_coef[j]
        ej <- res_tbl$effective_n[j]
        if (is.na(gi) || is.na(gj)) {
          return(ej > ei + 1e-9)
        }
        (gj >= gi - 1e-9 && ej >= ei - 1e-9) && (gj > gi + 1e-9 || ej > ei + 1e-9)
      }, logical(1L)))
      !dominated
    }, logical(1L))
    res_tbl$pareto_optimal[feas_idx] <- pareto_flags
  }

  pareto_tbl <- res_tbl[res_tbl$pareto_optimal, , drop = FALSE]
  if (nrow(pareto_tbl) > 0L) {
    pareto_tbl <- pareto_tbl[order(-pareto_tbl$effective_n, pareto_tbl$total_cost), , drop = FALSE]
  }

  # Select recommended allocation: maximize effective_n among feasible designs meeting target_g
  cand_target <- res_tbl[res_tbl$feasible & res_tbl$meets_target_g, , drop = FALSE]
  if (nrow(cand_target) > 0L) {
    ord <- order(-cand_target$effective_n, cand_target$total_cost, cand_target$calls_per_unit)
    rec_tbl <- cand_target[ord[1L], , drop = FALSE]
  } else if (length(feas_idx) > 0L) {
    cand_feas <- res_tbl[feas_idx, , drop = FALSE]
    ord <- order(-cand_feas$effective_n, cand_feas$total_cost)
    rec_tbl <- cand_feas[ord[1L], , drop = FALSE]
    cli::cli_warn(
      "No feasible allocation achieved target_g >= {fmt_num(target_g, 2L)} within budget {total_budget}; returning highest-precision feasible allocation (G = {fmt_num(rec_tbl$g_coef)})."
    )
  } else {
    rec_tbl <- res_tbl[0L, , drop = FALSE]
    cli::cli_warn(
      "Budget ({total_budget}) cannot fund LLM coding plus min_human = {min_human_eff} human labels; increase total_budget or reduce corpus size."
    )
  }

  structure(
    list(
      grid = res_tbl,
      pareto_frontier = pareto_tbl,
      recommended = rec_tbl,
      human_only_n = human_only_n,
      facets = facets,
      prompt_facet = prompt_facet,
      model_facet = model_facet,
      params = list(
        total_budget = total_budget,
        cost_per_llm_call = cost_per_llm_call,
        cost_per_human_label = cost_per_human_label,
        n_total_units = n_total_units,
        r2_llm = r2_llm,
        min_human = min_human_eff,
        max_prompts = max_prompts,
        max_models = max_models,
        target_g = target_g
      )
    ),
    class = "llm_budget_plan"
  )
}

#' @export
print.llm_budget_plan <- function(x, ...) {
  p <- x$params
  cli::cli_h3("Joint Cost-Reliability Coding Budget Plan")
  cli::cli_text(
    "Budget: {fmt_num(p$total_budget, 2L)} | Corpus M = {p$n_total_units} | LLM call = {fmt_num(p$cost_per_llm_call, 4L)} | Human label = {fmt_num(p$cost_per_human_label, 2L)}"
  )
  cli::cli_text(
    "Human-only baseline: n = {x$human_only_n} | Target G >= {fmt_num(p$target_g, 2L)} | Feasible designs: {sum(x$grid$feasible)}/{nrow(x$grid)}"
  )
  if (nrow(x$recommended) > 0L) {
    r <- x$recommended[1L, , drop = FALSE]
    cli::cli_text(
      "Recommended: {r$n_prompts} prompt(s) x {r$n_models} model(s), n_human = {r$n_human} (LLM cost {fmt_num(r$llm_cost, 2L)} + human cost {fmt_num(r$human_cost, 2L)} = {fmt_num(r$total_cost, 2L)})"
    )
    cli::cli_text(
      "Projected: G = {fmt_num(r$g_coef)} | R^2 = {fmt_num(r$r2_projected)} | Effective n = {fmt_num(r$effective_n, 1L)} ({fmt_num(r$precision_gain, 2L)}x human-only precision)"
    )
    if (nrow(x$pareto_frontier) > 0L) {
      cli::cli_text("Pareto-optimal allocations:")
      show_cols <- c("n_prompts", "n_models", "n_human", "total_cost", "g_coef", "r2_projected", "effective_n", "meets_target_g")
      print(x$pareto_frontier[, show_cols, drop = FALSE], n = min(nrow(x$pareto_frontier), 8L))
    }
  } else {
    cli::cli_alert_warning("No feasible design found within the specified grant budget.")
  }
  invisible(x)
}

#' Plot Joint Cost-Reliability Budget Pareto Frontier
#'
#' Visualizes candidate LLM-coding and human-validation allocations across
#' projected Generalizability (\eqn{E\rho^2}) and PPI++ effective sample size
#' (`effective_n`), highlighting the Pareto frontier, target reliability
#' threshold, human-only baseline, and optimal recommended allocation.
#'
#' @param object An `"llm_budget_plan"` object returned by
#'   [optimize_coding_budget()].
#' @param ... Unused; included for S3 consistency.
#'
#' @return A `ggplot2::ggplot` object.
#' @export
#'
#' @examples
#' data(ema_coded)
#' g <- g_study(ema_coded, score_col = "llm_score", facets = c("prompt", "model"))
#' plan <- optimize_coding_budget(
#'   g, total_budget = 2500, cost_per_llm_call = 0.02,
#'   cost_per_human_label = 5, n_total_units = 2000
#' )
#' autoplot(plan)
autoplot.llm_budget_plan <- function(object, ...) {
  pal <- llmmetric_colors()
  feas <- object$grid[object$grid$feasible & is.finite(object$grid$effective_n), , drop = FALSE]

  if (nrow(feas) == 0L) {
    return(
      ggplot2::ggplot() +
        ggplot2::annotate(
          "text", x = 0.5, y = 0.5,
          label = "No feasible allocations within budget.\nIncrease total_budget or lower min_human.",
          size = 4.2, color = unname(pal["orange"])
        ) +
        ggplot2::labs(title = "Joint Cost-Reliability Budget Pareto Frontier", x = NULL, y = NULL) +
        ggplot2::theme_void()
    )
  }

  feas$models_f <- factor(
    paste0(feas$n_models, if (max(feas$n_models) == 1L) " model" else " model(s)"),
    levels = paste0(sort(unique(feas$n_models)), if (max(feas$n_models) == 1L) " model" else " model(s)")
  )
  feas$label_pt <- paste0(feas$n_prompts, "p x ", feas$n_models, "m")

  pf <- object$pareto_frontier
  pf <- pf[order(pf$g_coef), , drop = FALSE]

  p <- ggplot2::ggplot(
    feas,
    ggplot2::aes(x = .data$g_coef, y = .data$effective_n, color = .data$models_f)
  ) +
    ggplot2::geom_vline(
      xintercept = object$params$target_g,
      linetype = "dashed",
      linewidth = 0.75,
      color = unname(pal["orange"])
    ) +
    ggplot2::geom_hline(
      yintercept = object$human_only_n,
      linetype = "dotted",
      linewidth = 0.8,
      color = unname(pal["slate"])
    )

  if (nrow(pf) >= 2L) {
    p <- p +
      ggplot2::geom_path(
        data = pf,
        ggplot2::aes(x = .data$g_coef, y = .data$effective_n),
        inherit.aes = FALSE,
        linewidth = 1.0,
        color = unname(pal["blue"]),
        alpha = 0.75
      )
  }

  p <- p +
    ggplot2::geom_point(ggplot2::aes(size = .data$n_human), alpha = 0.85)

  if (nrow(object$recommended) > 0L) {
    rec <- object$recommended[1L, , drop = FALSE]
    rec$label_rec <- paste0(
      "Optimal: ", rec$n_prompts, "p x ", rec$n_models, "m\n(n_human=", rec$n_human, ")"
    )
    p <- p +
      ggplot2::geom_point(
        data = rec,
        ggplot2::aes(x = .data$g_coef, y = .data$effective_n),
        inherit.aes = FALSE,
        shape = 21,
        size = 5.5,
        stroke = 1.4,
        fill = unname(pal["amber"]),
        color = "#1F2937"
      ) +
      ggplot2::geom_text(
        data = rec,
        ggplot2::aes(x = .data$g_coef, y = .data$effective_n, label = .data$label_rec),
        inherit.aes = FALSE,
        vjust = -0.9,
        size = 3.1,
        fontface = "bold",
        color = unname(pal["blue"])
      )
  }

  p +
    ggplot2::scale_size_continuous(range = c(2.4, 6.0)) +
    ggplot2::labs(
      title = "Joint Cost-Reliability Budget Pareto Frontier",
      subtitle = paste0(
        "Budget = ", fmt_num(object$params$total_budget, 0L),
        " | M = ", object$params$n_total_units,
        " | Dotted: human-only n = ", object$human_only_n,
        " | Dashed: target G = ", fmt_num(object$params$target_g, 2L)
      ),
      x = "Projected Generalizability Coefficient (G / Erho^2)",
      y = "PPI++ Effective Sample Size (n_eff)",
      color = "LLM Models",
      size = "Human Labels"
    ) +
    theme_llmmetric()
}
