#' Subgroup Prediction-Powered Inference (PPI++) Mean Comparisons
#'
#' Estimates group-specific population means and formal pairwise
#' difference-in-means contrasts across demographic or experimental subgroups
#' using group-stratified Prediction-Powered Inference (`"ppi++"` or `"ppi"`).
#' Fitting separate rectifiers and optimal power-tuning weights
#' \eqn{\hat{\lambda}_g^*} within each subgroup explicitly accounts for
#' differential LLM bias, calibration attenuation, and heteroskedastic coding
#' error across groups (Differential Prompt Functioning), avoiding the bias of
#' naive LLM group comparisons while outperforming human-only subgroup means.
#'
#' @param data A `data.frame` (or `llm_coded_data`) containing `group_col`,
#'   `truth_col`, and `pred_col`. When `unlabeled = NULL`, rows with
#'   non-missing `truth_col` form the labeled validation set and rows with
#'   `is.na(truth_col)` form the unlabeled set.
#' @param group_col Name of the categorical/factor column defining subgroups.
#' @param truth_col Name of the numeric human gold-standard outcome column.
#'   Default `"human_score"`.
#' @param pred_col Name of the numeric LLM prediction column. Default
#'   `"llm_score"`.
#' @param unlabeled Optional separate `data.frame` of unlabeled observations
#'   containing `group_col` and `pred_col`.
#' @param method Estimation method: `"ppi++"` (default, group-specific optimal
#'   power-tuning) or `"ppi"` (fixed `lambda = 1` per group).
#' @param conf_level Confidence level in `(0.5, 1)` for group and contrast CIs.
#'   Default `0.95`.
#'
#' @return An S3 object of class `"llm_ppi_subgroup"` containing:
#'   - `group_estimates`: tidy tibble of group-specific PPI/PPI++ means, SEs,
#'     CIs, optimal `lambda`, `n_labeled`, and `n_unlabeled`.
#'   - `contrasts`: tidy tibble of pairwise group differences
#'     (`group_2 - group_1`) with SE, test statistic, `df`, `p_value`,
#'     Benjamini-Hochberg `p_adj`, and CIs.
#'   - `benchmarks`: group-level comparison of PPI/PPI++, human-only, and
#'     naive LLM estimates.
#'   - `contrast_benchmarks`: pairwise contrast comparison across PPI/PPI++,
#'     human-only, and naive LLM methods.
#'   - `omnibus_test`: list with inverse-variance weighted Wald chi-square test
#'     of equal group means (`statistic`, `df`, `p_value`).
#'   - `group_col`, `truth_col`, `pred_col`, `method`, `conf_level`, `groups`.
#' @export
#'
#' @examples
#' data(ema_coded)
#' agg <- aggregate_scores(ema_coded, score_col = "llm_score")
#' cmp <- ppi_compare_groups(
#'   agg,
#'   group_col = "group",
#'   truth_col = "human_score",
#'   pred_col = "llm_score"
#' )
#' cmp
ppi_compare_groups <- function(data,
                               group_col,
                               truth_col = "human_score",
                               pred_col = "llm_score",
                               unlabeled = NULL,
                               method = c("ppi++", "ppi"),
                               conf_level = 0.95) {
  df <- extract_data_frame(data, arg = "data")
  assert_scalar_character(group_col, "group_col")
  assert_scalar_character(truth_col, "truth_col")
  assert_scalar_character(pred_col, "pred_col")
  method <- match.arg(method)
  assert_scalar_numeric(conf_level, "conf_level", min = 0.5, max = 0.9999)

  assert_columns(df, c(group_col, truth_col, pred_col), arg = "data")
  if (!is.numeric(df[[truth_col]])) {
    cli::cli_abort("Column {.val {truth_col}} must be numeric.")
  }
  if (!is.numeric(df[[pred_col]])) {
    cli::cli_abort("Column {.val {pred_col}} must be numeric.")
  }
  assert_finite_values(df[[truth_col]], truth_col)
  assert_finite_values(df[[pred_col]], pred_col)

  if (is.null(unlabeled)) {
    lab_df <- df[!is.na(df[[truth_col]]) & !is.na(df[[pred_col]]) & !is.na(df[[group_col]]), , drop = FALSE]
    unlab_df <- df[is.na(df[[truth_col]]) & !is.na(df[[pred_col]]) & !is.na(df[[group_col]]), , drop = FALSE]
  } else {
    udf <- extract_data_frame(unlabeled, arg = "unlabeled")
    assert_columns(udf, c(group_col, pred_col), arg = "unlabeled")
    if (!is.numeric(udf[[pred_col]])) {
      cli::cli_abort("Column {.val {pred_col}} in {.arg unlabeled} must be numeric.")
    }
    assert_finite_values(udf[[pred_col]], pred_col)
    lab_df <- df[!is.na(df[[truth_col]]) & !is.na(df[[pred_col]]) & !is.na(df[[group_col]]), , drop = FALSE]
    unlab_df <- udf[!is.na(udf[[pred_col]]) & !is.na(udf[[group_col]]), , drop = FALSE]
  }

  raw_g <- df[[group_col]]
  grp_levels <- if (is.factor(raw_g)) {
    lv <- levels(raw_g)
    obs <- union(as.character(lab_df[[group_col]]), as.character(unlab_df[[group_col]]))
    lv[lv %in% obs]
  } else {
    sort(unique(c(as.character(lab_df[[group_col]]), as.character(unlab_df[[group_col]]))))
  }
  grp_levels <- grp_levels[!is.na(grp_levels) & nzchar(grp_levels)]

  if (length(grp_levels) < 2L) {
    cli::cli_abort(
      "Column {.val {group_col}} must contain at least 2 distinct non-missing groups (found {length(grp_levels)})."
    )
  }

  lam_arg <- if (identical(method, "ppi++")) "auto" else 1
  n_g <- length(grp_levels)

  group_rows <- vector("list", n_g)
  bench_rows <- vector("list", n_g)
  fit_list <- vector("list", n_g)
  names(fit_list) <- grp_levels

  for (i in seq_len(n_g)) {
    g_val <- grp_levels[i]
    l_g <- lab_df[as.character(lab_df[[group_col]]) == g_val, , drop = FALSE]
    u_g <- unlab_df[as.character(unlab_df[[group_col]]) == g_val, , drop = FALSE]

    if (nrow(l_g) < 2L || nrow(u_g) < 2L) {
      cli::cli_abort(
        "Group {.val {g_val}} requires at least 2 labeled and 2 unlabeled observations (found {nrow(l_g)} labeled, {nrow(u_g)} unlabeled)."
      )
    }

    fit_g <- suppressWarnings(
      ppi_mean(
        data = l_g,
        truth_col = truth_col,
        pred_col = pred_col,
        unlabeled = u_g,
        lambda = lam_arg,
        conf_level = conf_level
      )
    )
    fit_list[[i]] <- fit_g
    e_g <- fit_g$estimates[1L, , drop = FALSE]
    group_rows[[i]] <- tibble::tibble(
      group = g_val,
      method = method,
      estimate = e_g$estimate,
      std_error = e_g$std_error,
      conf_low = e_g$conf_low,
      conf_high = e_g$conf_high,
      lambda = as.numeric(fit_g$lambda),
      n_labeled = fit_g$n_labeled,
      n_unlabeled = fit_g$n_unlabeled,
      df = fit_g$df
    )

    b_g <- fit_g$benchmarks
    b_g$group <- g_val
    bench_rows[[i]] <- b_g[, c("group", "method", "estimate", "std_error", "conf_low", "conf_high", "p_value"), drop = FALSE]
  }

  group_tbl <- do.call(rbind, group_rows)
  bench_tbl <- do.call(rbind, bench_rows)

  # Helper for pairwise difference-in-means contrast across independent groups
  compute_contrast_row <- function(g1, g2, est1, se1, df1, est2, se2, df2, meth) {
    diff_est <- est2 - est1
    v1 <- se1^2
    v2 <- se2^2
    v_sum <- max(v1 + v2, 0)
    se_diff <- sqrt(v_sum)

    if (is.infinite(df1) && is.infinite(df2)) {
      df_c <- Inf
    } else {
      denom_ws <- (if (is.finite(df1) && df1 > 0) (v1^2) / df1 else 0) +
        (if (is.finite(df2) && df2 > 0) (v2^2) / df2 else 0)
      df_c <- if (denom_ws > 0 && v_sum > 0) max((v_sum^2) / denom_ws, 1) else 1
    }

    stat <- if (se_diff > 1e-12) diff_est / se_diff else NA_real_
    if (is.infinite(df_c)) {
      crit <- stats::qnorm(1 - (1 - conf_level) / 2)
      pval <- if (is.na(stat)) NA_real_ else 2 * stats::pnorm(-abs(stat))
    } else {
      crit <- stats::qt(1 - (1 - conf_level) / 2, df = df_c)
      pval <- if (is.na(stat)) NA_real_ else 2 * stats::pt(-abs(stat), df = df_c)
    }

    tibble::tibble(
      contrast = paste0(g2, " - ", g1),
      group_ref = g1,
      group_alt = g2,
      method = meth,
      estimate = diff_est,
      std_error = se_diff,
      statistic = stat,
      df = df_c,
      p_value = pval,
      conf_low = diff_est - crit * se_diff,
      conf_high = diff_est + crit * se_diff
    )
  }

  contrast_rows <- list()
  contrast_bench_rows <- list()

  for (i in seq_len(n_g - 1L)) {
    for (j in seq.int(i + 1L, n_g)) {
      g1 <- grp_levels[i]
      g2 <- grp_levels[j]

      # Primary PPI / PPI++ contrast
      r_ppi <- compute_contrast_row(
        g1, g2,
        group_tbl$estimate[i], group_tbl$std_error[i], group_tbl$df[i],
        group_tbl$estimate[j], group_tbl$std_error[j], group_tbl$df[j],
        meth = method
      )
      contrast_rows[[length(contrast_rows) + 1L]] <- r_ppi
      contrast_bench_rows[[length(contrast_bench_rows) + 1L]] <- r_ppi

      # Human-only benchmark contrast
      b1_h <- bench_tbl[bench_tbl$group == g1 & bench_tbl$method == "human_only", , drop = FALSE]
      b2_h <- bench_tbl[bench_tbl$group == g2 & bench_tbl$method == "human_only", , drop = FALSE]
      contrast_bench_rows[[length(contrast_bench_rows) + 1L]] <- compute_contrast_row(
        g1, g2,
        b1_h$estimate[1L], b1_h$std_error[1L], group_tbl$df[i],
        b2_h$estimate[1L], b2_h$std_error[1L], group_tbl$df[j],
        meth = "human_only"
      )

      # Naive LLM benchmark contrast
      b1_n <- bench_tbl[bench_tbl$group == g1 & bench_tbl$method == "naive_llm", , drop = FALSE]
      b2_n <- bench_tbl[bench_tbl$group == g2 & bench_tbl$method == "naive_llm", , drop = FALSE]
      contrast_bench_rows[[length(contrast_bench_rows) + 1L]] <- compute_contrast_row(
        g1, g2,
        b1_n$estimate[1L], b1_n$std_error[1L], Inf,
        b2_n$estimate[1L], b2_n$std_error[1L], Inf,
        meth = "naive_llm"
      )
    }
  }

  contrasts_tbl <- do.call(rbind, contrast_rows)
  contrasts_tbl$p_adj <- stats::p.adjust(contrasts_tbl$p_value, method = "BH")
  contrast_bench_tbl <- do.call(rbind, contrast_bench_rows)

  # Inverse-variance weighted omnibus Wald chi-square test of H0: mu_1 = ... = mu_G
  v_vec <- group_tbl$std_error^2
  if (all(is.finite(v_vec) & v_vec > 1e-12)) {
    w_vec <- 1 / v_vec
    mu_bar <- sum(w_vec * group_tbl$estimate) / sum(w_vec)
    q_stat <- sum(w_vec * (group_tbl$estimate - mu_bar)^2)
    omni_df <- n_g - 1L
    omni_p <- stats::pchisq(q_stat, df = omni_df, lower.tail = FALSE)
  } else {
    q_stat <- NA_real_
    omni_df <- n_g - 1L
    omni_p <- NA_real_
  }

  structure(
    list(
      group_estimates = group_tbl,
      contrasts = contrasts_tbl,
      benchmarks = bench_tbl,
      contrast_benchmarks = contrast_bench_tbl,
      omnibus_test = list(statistic = q_stat, df = omni_df, p_value = omni_p),
      group_fits = fit_list,
      group_col = group_col,
      truth_col = truth_col,
      pred_col = pred_col,
      method = method,
      conf_level = conf_level,
      groups = grp_levels
    ),
    class = "llm_ppi_subgroup"
  )
}

#' @export
print.llm_ppi_subgroup <- function(x, ...) {
  cli::cli_h3("Subgroup Prediction-Powered Inference ({x$method})")
  cli::cli_text(
    "Group column: {.val {x$group_col}} ({length(x$groups)} groups) | CI: {round(100 * x$conf_level)}% | Omnibus Wald chi2({x$omnibus_test$df}) = {fmt_num(x$omnibus_test$statistic, 2L)}, p = {fmt_pval(x$omnibus_test$p_value)}"
  )
  cli::cli_text("Group-specific PPI estimates:")
  print(x$group_estimates[, c("group", "estimate", "std_error", "conf_low", "conf_high", "lambda", "n_labeled", "n_unlabeled"), drop = FALSE], n = nrow(x$group_estimates))
  cli::cli_text("Pairwise group contrasts:")
  print(x$contrasts[, c("contrast", "estimate", "std_error", "statistic", "p_value", "conf_low", "conf_high"), drop = FALSE], n = nrow(x$contrasts))
  invisible(x)
}

#' Plot Subgroup PPI++ Means and Pairwise Contrasts
#'
#' Visualizes either subgroup mean estimates (`type = "groups"`) or pairwise
#' difference-in-means contrasts (`type = "contrasts"`) comparing Naive LLM,
#' Human-Only, and subgroup-stratified PPI / PPI++ confidence intervals.
#'
#' @param object An `"llm_ppi_subgroup"` object returned by
#'   [ppi_compare_groups()].
#' @param type Plot type: `"groups"` (default) or `"contrasts"`.
#' @param ... Unused; included for S3 consistency.
#'
#' @return A `ggplot2::ggplot` object.
#' @export
#'
#' @examples
#' data(ema_coded)
#' agg <- aggregate_scores(ema_coded, score_col = "llm_score")
#' cmp <- ppi_compare_groups(agg, group_col = "group")
#' autoplot(cmp, type = "groups")
#' autoplot(cmp, type = "contrasts")
autoplot.llm_ppi_subgroup <- function(object, type = c("groups", "contrasts"), ...) {
  type <- match.arg(type)
  pal <- llmmetric_colors()

  format_meth_label <- function(m) {
    ifelse(
      m == "naive_llm", "Naive LLM",
      ifelse(m == "human_only", "Human-Only", toupper(m))
    )
  }

  col_map <- c(
    "Naive LLM" = unname(pal["orange"]),
    "Human-Only" = unname(pal["slate"]),
    "PPI++" = unname(pal["blue"]),
    "PPI" = unname(pal["teal"])
  )

  if (identical(type, "groups")) {
    df <- object$benchmarks
    df$method_label <- factor(
      format_meth_label(df$method),
      levels = c("Naive LLM", "Human-Only", toupper(object$method))
    )
    df$group_f <- factor(df$group, levels = object$groups)

    return(
      ggplot2::ggplot(
        df,
        ggplot2::aes(
          x = .data$group_f,
          y = .data$estimate,
          color = .data$method_label
        )
      ) +
        ggplot2::geom_errorbar(
          ggplot2::aes(ymin = .data$conf_low, ymax = .data$conf_high),
          width = 0.2,
          linewidth = 0.85,
          position = ggplot2::position_dodge(width = 0.45)
        ) +
        ggplot2::geom_point(
          size = 3.2,
          position = ggplot2::position_dodge(width = 0.45)
        ) +
        ggplot2::scale_color_manual(values = col_map, drop = TRUE) +
        ggplot2::labs(
          title = paste0("Subgroup Means: ", toupper(object$method), " vs. Human-Only & Naive LLM"),
          subtitle = paste0(
            "Group-specific rectifiers account for differential LLM error | Omnibus p = ",
            fmt_pval(object$omnibus_test$p_value)
          ),
          x = object$group_col,
          y = paste0("Estimated Mean (", object$truth_col, ")"),
          color = "Estimator"
        ) +
        theme_llmmetric()
    )
  }

  # Contrast forest plot
  df <- object$contrast_benchmarks
  df$method_label <- factor(
    format_meth_label(df$method),
    levels = c("Naive LLM", "Human-Only", toupper(object$method))
  )
  df$contrast_f <- factor(df$contrast, levels = rev(unique(object$contrasts$contrast)))

  ggplot2::ggplot(
    df,
    ggplot2::aes(
      x = .data$estimate,
      y = .data$contrast_f,
      color = .data$method_label
    )
  ) +
    ggplot2::geom_vline(
      xintercept = 0,
      linetype = "dashed",
      linewidth = 0.75,
      color = "#6B7280"
    ) +
    ggplot2::geom_errorbar(
      ggplot2::aes(xmin = .data$conf_low, xmax = .data$conf_high),
      orientation = "y",
      width = 0.22,
      linewidth = 0.85,
      position = ggplot2::position_dodge(width = 0.48)
    ) +
    ggplot2::geom_point(
      size = 3.2,
      position = ggplot2::position_dodge(width = 0.48)
    ) +
    ggplot2::scale_color_manual(values = col_map, drop = TRUE) +
    ggplot2::labs(
      title = paste0("Subgroup Difference-in-Means Contrasts (", round(100 * object$conf_level), "% CI)"),
      subtitle = "Dashed line marks zero difference between subgroups",
      x = "Difference in Subgroup Means",
      y = NULL,
      color = "Estimator"
    ) +
    theme_llmmetric()
}
