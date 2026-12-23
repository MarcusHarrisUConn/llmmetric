#' Nominal, Ordinal, Interval, and Ratio Inter-Rater Reliability Suite
#'
#' Computes chance-corrected multi-rater inter-rater reliability metrics from
#' long-format rating tables with arbitrary missing ratings per item:
#' - **Krippendorff's alpha** across `"nominal"`, `"ordinal"`, `"interval"`,
#'   and `"ratio"` measurement levels via exact coincidence-matrix algebra
#'   (Krippendorff, 2011).
#' - **Gwet's AC1 / AC2** (AC1 for nominal scales; weighted AC2 for ordinal,
#'   interval, and ratio scales), which remains robust under the high-prevalence
#'   paradox where Cohen's and Fleiss's kappa collapse despite high observed
#'   agreement (Gwet, 2008).
#' - **Pairwise percent agreement** (exact and weighted) and **Fleiss's kappa**
#'   on complete/balanced rating subsets when available.
#' - Optional nonparametric item-cluster bootstrap standard errors and
#'   percentile confidence intervals (`n_boot > 0L`) evaluated safely with
#'   [withr::with_seed()] without mutating global RNG state.
#'
#' @param data A `data.frame` (or `llm_coded_data` object) in long format with
#'   one row per `(item, rater)` rating.
#' @param item_col Name of the column identifying rated items or units.
#' @param rater_col Name of the column identifying raters (e.g., human coders,
#'   prompts, or models).
#' @param score_col Name of the column containing assigned categories or
#'   numeric scores.
#' @param level Measurement level determining the disagreement metric and Gwet
#'   weighting scheme: `"nominal"` (default), `"ordinal"`, `"interval"`, or
#'   `"ratio"`.
#' @param n_boot Non-negative integer number of item-level bootstrap replicates
#'   for confidence intervals. Default `0L` (point estimates only).
#' @param conf_level Confidence level in `(0.5, 1)` for bootstrap confidence
#'   intervals. Default `0.95`.
#' @param seed Optional integer seed for reproducible bootstrap resampling
#'   (applied via [withr::with_seed()]).
#'
#' @return An S3 object of class `"llm_irr_agreement"` containing:
#'   - `metrics`: tidy [tibble::tibble()] of `metric`, `label`, `estimate`,
#'     `boot_se`, `conf_low`, and `conf_high`.
#'   - `krippendorff_alpha`, `gwet_ac`, `gwet_type`, `percent_agreement`,
#'     `weighted_agreement`, `fleiss_kappa`: scalar summary statistics.
#'   - `level`, `n_items`, `n_pairable_items`, `n_complete_items`, `n_raters`,
#'     `n_ratings`, `n_categories`, `missing_rate`, `n_boot`, `conf_level`.
#'   - `coincidence_matrix`: observed Krippendorff coincidence matrix.
#'   - `category_prevalence`: named numeric vector of marginal category shares.
#' @export
#'
#' @examples
#' ratings <- tibble::tibble(
#'   item = rep(paste0("doc_", 1:12), each = 3),
#'   rater = rep(c("r1", "r2", "r3"), times = 12),
#'   label = c(
#'     "pos", "pos", "pos",  "pos", "pos", "pos",
#'     "neg", "neg", "neg",  "pos", "pos", "neg",
#'     "neu", "neu", "neu",  "pos", "pos", "pos",
#'     "neg", "neg", "neu",  "pos", "pos", "pos",
#'     "pos", "pos", "pos",  "neu", "neu", "neu",
#'     "neg", "neg", "neg",  "pos", "pos", "pos"
#'   )
#' )
#' res <- irr_agreement(ratings, "item", "rater", "label", level = "nominal")
#' res
irr_agreement <- function(data,
                          item_col,
                          rater_col,
                          score_col,
                          level = c("nominal", "ordinal", "interval", "ratio"),
                          n_boot = 0L,
                          conf_level = 0.95,
                          seed = NULL) {
  df <- extract_data_frame(data, arg = "data")
  assert_scalar_character(item_col, "item_col")
  assert_scalar_character(rater_col, "rater_col")
  assert_scalar_character(score_col, "score_col")
  assert_columns(df, c(item_col, rater_col, score_col), arg = "data")
  level <- match.arg(level)
  assert_scalar_numeric(n_boot, "n_boot", min = 0, max = 50000)
  n_boot <- as.integer(round(n_boot))
  assert_scalar_numeric(conf_level, "conf_level", min = 0.5, max = 0.9999)
  assert_scalar_numeric(seed, "seed", allow_null = TRUE)

  if (identical(item_col, rater_col)) {
    cli::cli_abort("{.arg item_col} and {.arg rater_col} must refer to distinct columns.")
  }

  raw_item <- as.character(df[[item_col]])
  raw_rater <- as.character(df[[rater_col]])
  raw_score <- df[[score_col]]

  keep <- !is.na(raw_item) & nzchar(raw_item) &
    !is.na(raw_rater) & nzchar(raw_rater) &
    !is.na(raw_score)
  if (sum(keep) < 4L) {
    cli::cli_abort("At least 4 non-missing ratings are required for {.fn irr_agreement}.")
  }

  raw_item <- raw_item[keep]
  raw_rater <- raw_rater[keep]
  raw_score <- raw_score[keep]

  if (level %in% c("interval", "ratio")) {
    if (!is.numeric(raw_score)) {
      cli::cli_abort(
        "Column {.val {score_col}} must be numeric when {.code level = \"{level}\"}."
      )
    }
    assert_finite_values(raw_score, score_col)
    if (identical(level, "ratio") && any(raw_score < 0)) {
      cli::cli_abort(
        "Column {.val {score_col}} must contain non-negative values (>= 0) when {.code level = \"ratio\"}."
      )
    }
  }

  # Deduplicate repeated (item, rater) pairs cleanly
  pair_key <- paste(raw_item, raw_rater, sep = "\r")
  if (any(duplicated(pair_key))) {
    cli::cli_warn(
      "Duplicate (item, rater) entries detected in {.fn irr_agreement}; retaining the first observation per pair."
    )
    first_idx <- !duplicated(pair_key)
    raw_item <- raw_item[first_idx]
    raw_rater <- raw_rater[first_idx]
    raw_score <- raw_score[first_idx]
  }

  u_items <- unique(raw_item)
  u_raters <- unique(raw_rater)
  if (length(u_raters) < 2L) {
    cli::cli_abort(
      "At least 2 distinct raters with non-missing ratings are required (found {length(u_raters)})."
    )
  }

  # Determine ordered category / value support
  if (level %in% c("interval", "ratio")) {
    num_vals <- sort(unique(as.numeric(raw_score)))
    cat_labels <- as.character(num_vals)
    score_idx <- match(as.numeric(raw_score), num_vals)
  } else if (is.factor(raw_score)) {
    cat_labels <- levels(raw_score)
    # Keep observed levels in declared factor order
    obs_chr <- unique(as.character(raw_score))
    cat_labels <- cat_labels[cat_labels %in% obs_chr]
    num_vals <- seq_along(cat_labels)
    score_idx <- match(as.character(raw_score), cat_labels)
  } else if (is.numeric(raw_score)) {
    assert_finite_values(raw_score, score_col)
    num_vals <- sort(unique(as.numeric(raw_score)))
    cat_labels <- as.character(num_vals)
    score_idx <- match(as.numeric(raw_score), num_vals)
  } else {
    cat_labels <- sort(unique(as.character(raw_score)))
    num_vals <- seq_along(cat_labels)
    score_idx <- match(as.character(raw_score), cat_labels)
  }

  n_items <- length(u_items)
  n_raters <- length(u_raters)
  q <- length(cat_labels)

  # Build item x category count matrix N_mat (n_items x q)
  item_idx <- match(raw_item, u_items)
  N_mat <- matrix(0, nrow = n_items, ncol = q, dimnames = list(u_items, cat_labels))
  for (i in seq_along(item_idx)) {
    N_mat[item_idx[i], score_idx[i]] <- N_mat[item_idx[i], score_idx[i]] + 1
  }

  m_u <- rowSums(N_mat)
  pairable <- m_u >= 2L
  n_pairable <- sum(pairable)
  if (n_pairable < 2L) {
    cli::cli_abort(
      "At least 2 items rated by >= 2 raters are required for {.fn irr_agreement} (found {n_pairable})."
    )
  }

  N_pair <- N_mat[pairable, , drop = FALSE]
  m_pair <- m_u[pairable]
  n_complete <- sum(m_u == n_raters)
  missing_rate <- 1 - length(raw_score) / (n_items * n_raters)

  # Precompute static level-specific Gwet weight matrix W (q x q) and interval/ratio D_mat
  gwet_W <- build_gwet_weight_matrix(level = level, num_vals = num_vals, q = q)
  static_D <- build_krip_distance_matrix(level = level, num_vals = num_vals, n_c = NULL, q = q)

  point <- compute_irr_agreement_core(
    N_pair = N_pair,
    level = level,
    num_vals = num_vals,
    gwet_W = gwet_W,
    static_D = static_D,
    n_raters = n_raters,
    return_matrices = TRUE
  )

  # Optional item-cluster bootstrap CIs using withr::with_seed (zero global RNG side effects)
  boot_se <- rep(NA_real_, 4L)
  ci_lo <- rep(NA_real_, 4L)
  ci_hi <- rep(NA_real_, 4L)

  if (n_boot > 0L) {
    run_boot <- function() {
      boot_mat <- matrix(NA_real_, nrow = n_boot, ncol = 4L)
      for (b in seq_len(n_boot)) {
        idx_b <- sample.int(n_pairable, size = n_pairable, replace = TRUE)
        N_b <- N_pair[idx_b, , drop = FALSE]
        res_b <- compute_irr_agreement_core(
          N_pair = N_b,
          level = level,
          num_vals = num_vals,
          gwet_W = gwet_W,
          static_D = static_D,
          n_raters = n_raters,
          return_matrices = FALSE
        )
        boot_mat[b, ] <- c(
          res_b$krippendorff_alpha,
          res_b$gwet_ac,
          res_b$percent_agreement,
          res_b$fleiss_kappa
        )
      }
      boot_mat
    }

    boot_mat <- if (!is.null(seed)) {
      withr::with_seed(as.integer(seed), run_boot())
    } else {
      run_boot()
    }

    alpha_tail <- (1 - conf_level) / 2
    for (j in seq_len(4L)) {
      vals_j <- boot_mat[, j]
      vals_j <- vals_j[is.finite(vals_j)]
      if (length(vals_j) >= 2L) {
        boot_se[j] <- stats::sd(vals_j)
        qs <- as.numeric(stats::quantile(vals_j, probs = c(alpha_tail, 1 - alpha_tail), names = FALSE))
        ci_lo[j] <- qs[1L]
        ci_hi[j] <- qs[2L]
      }
    }
  }

  gwet_type <- if (identical(level, "nominal")) "AC1" else "AC2"
  gwet_key <- if (identical(level, "nominal")) "gwet_ac1" else "gwet_ac2"
  gwet_label <- if (identical(level, "nominal")) "Gwet's AC1" else "Gwet's AC2"

  metrics_tbl <- tibble::tibble(
    metric = c("krippendorff_alpha", gwet_key, "percent_agreement", "fleiss_kappa"),
    label = c(
      paste0("Krippendorff's alpha (", level, ")"),
      gwet_label,
      "Percent agreement",
      "Fleiss's kappa"
    ),
    estimate = c(
      point$krippendorff_alpha,
      point$gwet_ac,
      point$percent_agreement,
      point$fleiss_kappa
    ),
    boot_se = boot_se,
    conf_low = ci_lo,
    conf_high = ci_hi
  )

  structure(
    list(
      metrics = metrics_tbl,
      krippendorff_alpha = point$krippendorff_alpha,
      gwet_ac = point$gwet_ac,
      gwet_type = gwet_type,
      percent_agreement = point$percent_agreement,
      weighted_agreement = point$weighted_agreement,
      fleiss_kappa = point$fleiss_kappa,
      level = level,
      n_items = n_items,
      n_pairable_items = n_pairable,
      n_complete_items = n_complete,
      n_raters = n_raters,
      n_ratings = length(raw_score),
      n_categories = q,
      missing_rate = missing_rate,
      n_boot = n_boot,
      conf_level = conf_level,
      coincidence_matrix = point$coincidence_matrix,
      category_prevalence = point$category_prevalence
    ),
    class = "llm_irr_agreement"
  )
}

#' Build Gwet agreement weight matrix W (q x q) for a given measurement level
#' @noRd
build_gwet_weight_matrix <- function(level, num_vals, q) {
  if (q <= 1L) {
    return(matrix(1, nrow = 1L, ncol = 1L))
  }
  if (identical(level, "nominal")) {
    return(diag(1, nrow = q, ncol = q))
  }
  if (identical(level, "ordinal")) {
    idx <- seq_len(q)
    diff_sq <- outer(idx, idx, "-")^2
    return(1 - diff_sq / ((q - 1)^2))
  }
  if (identical(level, "interval")) {
    rng <- max(num_vals) - min(num_vals)
    if (rng <= 1e-12) {
      return(matrix(1, nrow = q, ncol = q))
    }
    diff_sq <- outer(num_vals, num_vals, "-")^2
    return(1 - diff_sq / (rng^2))
  }
  # Ratio level: normalized ratio distance weights
  sum_mat <- outer(num_vals, num_vals, "+")
  diff_mat <- outer(num_vals, num_vals, "-")
  d_mat <- ifelse(sum_mat > 0, (diff_mat / sum_mat)^2, 0)
  diag(d_mat) <- 0
  d_max <- max(d_mat)
  if (d_max <= 1e-12) {
    return(matrix(1, nrow = q, ncol = q))
  }
  1 - d_mat / d_max
}

#' Build Krippendorff squared-difference matrix D (q x q)
#' @noRd
build_krip_distance_matrix <- function(level, num_vals, n_c = NULL, q = length(num_vals)) {
  if (q <= 1L) {
    return(matrix(0, nrow = 1L, ncol = 1L))
  }
  if (identical(level, "nominal")) {
    D <- matrix(1, nrow = q, ncol = q)
    diag(D) <- 0
    return(D)
  }
  if (identical(level, "interval")) {
    D <- outer(num_vals, num_vals, "-")^2
    diag(D) <- 0
    return(D)
  }
  if (identical(level, "ratio")) {
    sum_mat <- outer(num_vals, num_vals, "+")
    diff_mat <- outer(num_vals, num_vals, "-")
    D <- ifelse(sum_mat > 0, (diff_mat / sum_mat)^2, 0)
    diag(D) <- 0
    return(D)
  }
  # Ordinal distance depends on marginal counts n_c (computed dynamically per sample)
  if (is.null(n_c)) {
    return(NULL)
  }
  csum <- c(0, cumsum(n_c))
  D <- matrix(0, nrow = q, ncol = q)
  for (c_i in seq_len(q - 1L)) {
    for (k_i in seq.int(c_i + 1L, q)) {
      g_sum <- (csum[k_i + 1L] - csum[c_i]) - 0.5 * (n_c[c_i] + n_c[k_i])
      d_val <- g_sum^2
      D[c_i, k_i] <- d_val
      D[k_i, c_i] <- d_val
    }
  }
  D
}

#' Core vectorized calculation of Krippendorff's alpha, Gwet's AC1/AC2, % agree, and Fleiss's kappa
#' @noRd
compute_irr_agreement_core <- function(N_pair,
                                       level,
                                       num_vals,
                                       gwet_W,
                                       static_D,
                                       n_raters,
                                       return_matrices = FALSE) {
  n_p <- nrow(N_pair)
  q <- ncol(N_pair)
  m_u <- rowSums(N_pair)

  # 1. Exact pairwise percent agreement
  p_raw_u <- rowSums(N_pair * (N_pair - 1)) / (m_u * (m_u - 1))
  pct_agree <- mean(p_raw_u)

  # 2. Gwet's AC1 / AC2 (weighted observed agreement & chance agreement)
  N_star <- N_pair %*% gwet_W
  p_w_u <- rowSums(N_pair * (N_star - 1)) / (m_u * (m_u - 1))
  p_a <- mean(p_w_u)

  # Unit-averaged category prevalences (Gwet 2014 missing-data estimator)
  pi_c <- colMeans(sweep(N_pair, 1L, m_u, "/"))
  if (q <= 1L) {
    p_e_gwet <- 0
    gwet_ac <- 1
  } else {
    T_w <- sum(gwet_W)
    p_e_gwet <- (T_w / (q * (q - 1))) * sum(pi_c * (1 - pi_c))
    gwet_ac <- if (1 - p_e_gwet > 1e-12) (p_a - p_e_gwet) / (1 - p_e_gwet) else NA_real_
  }

  # 3. Exact Krippendorff's alpha via coincidence matrix O
  # O = sum_u [ (N_u' N_u - diag(N_u)) / (m_u - 1) ]
  w_u <- 1 / (m_u - 1)
  NW <- sweep(N_pair, 1L, sqrt(w_u), "*")
  O <- crossprod(NW) - diag(colSums(sweep(N_pair, 1L, w_u, "*")), nrow = q, ncol = q)
  n_c <- rowSums(O)
  n_tot <- sum(n_c)

  if (q <= 1L || n_tot <= 1) {
    krip_alpha <- NA_real_
  } else {
    E_mat <- (tcrossprod(n_c) - diag(n_c, nrow = q, ncol = q)) / (n_tot - 1)
    D_mat <- if (is.null(static_D)) {
      build_krip_distance_matrix(level = "ordinal", num_vals = num_vals, n_c = n_c, q = q)
    } else {
      static_D
    }
    d_o <- sum(O * D_mat)
    d_e <- sum(E_mat * D_mat)
    krip_alpha <- if (d_e > 1e-12) 1 - d_o / d_e else NA_real_
  }

  # 4. Fleiss's kappa on complete / balanced subsets where applicable
  fleiss_kappa <- NA_real_
  complete_mask <- m_u == n_raters
  if (sum(complete_mask) >= 2L) {
    N_fl <- N_pair[complete_mask, , drop = FALSE]
    m_fl <- m_u[complete_mask]
    p_fl_obs <- mean(rowSums(N_fl * (N_fl - 1)) / (m_fl * (m_fl - 1)))
    p_j <- colSums(N_fl) / sum(N_fl)
    p_fl_exp <- sum(p_j^2)
    if (1 - p_fl_exp > 1e-12) {
      fleiss_kappa <- (p_fl_obs - p_fl_exp) / (1 - p_fl_exp)
    }
  } else if (length(unique(m_u)) == 1L && n_p >= 2L) {
    p_j <- colSums(N_pair) / sum(N_pair)
    p_fl_exp <- sum(p_j^2)
    if (1 - p_fl_exp > 1e-12) {
      fleiss_kappa <- (pct_agree - p_fl_exp) / (1 - p_fl_exp)
    }
  }

  out <- list(
    krippendorff_alpha = as.numeric(krip_alpha),
    gwet_ac = as.numeric(gwet_ac),
    percent_agreement = as.numeric(pct_agree),
    weighted_agreement = as.numeric(p_a),
    fleiss_kappa = as.numeric(fleiss_kappa)
  )
  if (isTRUE(return_matrices)) {
    dimnames(O) <- list(colnames(N_pair), colnames(N_pair))
    names(pi_c) <- colnames(N_pair)
    out$coincidence_matrix <- O
    out$category_prevalence <- pi_c
  }
  out
}

#' @export
print.llm_irr_agreement <- function(x, ...) {
  cli::cli_h3("Inter-Rater Reliability Agreement ({x$level})")
  cli::cli_text(
    "Items: {x$n_pairable_items}/{x$n_items} pairable ({x$n_complete_items} complete) | Raters: {x$n_raters} | Categories: {x$n_categories} | Missingness: {fmt_num(100 * x$missing_rate, 1L)}%"
  )
  cli::cli_text(
    "Krippendorff's alpha = {fmt_num(x$krippendorff_alpha)} | Gwet's {x$gwet_type} = {fmt_num(x$gwet_ac)} | Agreement = {fmt_num(x$percent_agreement)} | Fleiss's kappa = {fmt_num(x$fleiss_kappa)}"
  )
  if (x$n_boot > 0L) {
    cli::cli_text(
      "Bootstrap CIs: {round(100 * x$conf_level)}% percentile intervals ({x$n_boot} item-cluster replicates)"
    )
  }
  print(x$metrics, n = nrow(x$metrics))
  invisible(x)
}

#' Plot Inter-Rater Reliability Agreement Summary
#'
#' Visualizes Krippendorff's alpha, Gwet's AC1/AC2, percent agreement, and
#' Fleiss's kappa with reference reliability thresholds (`0.67` tentative and
#' `0.80` good) and optional bootstrap confidence intervals.
#'
#' @param object An `"llm_irr_agreement"` object returned by [irr_agreement()].
#' @param ... Unused; included for S3 consistency.
#'
#' @return A `ggplot2::ggplot` object.
#' @export
#'
#' @examples
#' ratings <- tibble::tibble(
#'   item = rep(paste0("d", 1:10), each = 3),
#'   rater = rep(c("r1", "r2", "r3"), times = 10),
#'   label = rep(c("a", "b", "a", "a", "b"), each = 6)
#' )
#' res <- irr_agreement(ratings, "item", "rater", "label")
#' autoplot(res)
autoplot.llm_irr_agreement <- function(object, ...) {
  pal <- llmmetric_colors()
  df <- object$metrics
  df <- df[!is.na(df$estimate), , drop = FALSE]
  df$label_f <- factor(df$label, levels = rev(df$label))
  df$val_txt <- fmt_num(df$estimate, 3L)

  min_est <- if (any(is.finite(df$estimate))) min(df$estimate, na.rm = TRUE) - 0.08 else 0
  min_lo <- if (any(is.finite(df$conf_low))) min(df$conf_low, na.rm = TRUE) - 0.05 else 0
  max_est <- if (any(is.finite(df$estimate))) max(df$estimate, na.rm = TRUE) + 0.14 else 1.02
  x_min <- min(0, min_est, min_lo)
  x_max <- min(1.12, max(1.02, max_est))

  p <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = .data$estimate, y = .data$label_f)
  ) +
    ggplot2::geom_vline(
      xintercept = 0.67,
      linetype = "dotted",
      linewidth = 0.7,
      color = unname(pal["amber"])
    ) +
    ggplot2::geom_vline(
      xintercept = 0.80,
      linetype = "dashed",
      linewidth = 0.7,
      color = unname(pal["teal"])
    ) +
    ggplot2::geom_segment(
      ggplot2::aes(x = 0, xend = .data$estimate, y = .data$label_f, yend = .data$label_f),
      linewidth = 1.1,
      color = unname(pal["sky"]),
      alpha = 0.75
    )

  if (object$n_boot > 0L && any(!is.na(df$conf_low))) {
    ci_df <- df[!is.na(df$conf_low) & !is.na(df$conf_high), , drop = FALSE]
    p <- p +
      ggplot2::geom_errorbar(
        data = ci_df,
        ggplot2::aes(xmin = .data$conf_low, xmax = .data$conf_high, y = .data$label_f),
        inherit.aes = FALSE,
        orientation = "y",
        width = 0.22,
        linewidth = 0.85,
        color = unname(pal["blue"])
      )
  }

  lvl_title <- paste0(toupper(substr(object$level, 1L, 1L)), substring(object$level, 2L))
  p +
    ggplot2::geom_point(size = 3.6, color = unname(pal["blue"])) +
    ggplot2::geom_text(
      ggplot2::aes(label = .data$val_txt),
      nudge_y = 0.26,
      size = 3.2,
      fontface = "bold",
      color = unname(pal["slate"])
    ) +
    ggplot2::scale_x_continuous(limits = c(x_min, x_max)) +
    ggplot2::labs(
      title = paste0("Inter-Rater Agreement Summary (", lvl_title, " Scale)"),
      subtitle = paste0(
        object$n_pairable_items, " pairable items | ",
        object$n_raters, " raters | Dashed: 0.80 target, Dotted: 0.67 tentative"
      ),
      x = "Agreement / Reliability Coefficient",
      y = NULL
    ) +
    theme_llmmetric()
}
