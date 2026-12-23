test_that("irr_agreement computes exact Krippendorff alpha, Gwet AC1/AC2, agreement, and Fleiss kappa across all scales", {
  # 1. Classic nominal dataset with missing ratings (Krippendorff 2011 canonical example)
  # 12 units x 4 raters with arbitrary missing values
  krip_mat <- rbind(
    c(1, 1, NA, 1),
    c(2, 2, 3, 2),
    c(3, 3, 3, 3),
    c(3, 3, 3, 3),
    c(2, 2, 2, 2),
    c(1, 2, 3, 4),
    c(4, 4, 4, 4),
    c(1, 1, 2, 1),
    c(2, 2, 2, 2),
    c(NA, 5, 5, 5),
    c(NA, NA, 1, 1),
    c(NA, NA, NA, 3) # single rating -> excluded from pairable units
  )
  long_k <- tibble::tibble(
    item = rep(paste0("u", seq_len(nrow(krip_mat))), times = ncol(krip_mat)),
    rater = rep(paste0("r", seq_len(ncol(krip_mat))), each = nrow(krip_mat)),
    score = as.vector(krip_mat)
  )

  res_nom <- irr_agreement(long_k, "item", "rater", "score", level = "nominal")
  expect_s3_class(res_nom, "llm_irr_agreement")
  expect_equal(res_nom$n_pairable_items, 11L)
  expect_equal(res_nom$n_complete_items, 8L)
  expect_equal(res_nom$n_raters, 4L)
  expect_equal(res_nom$gwet_type, "AC1")
  # Exact textbook Krippendorff nominal alpha for this canonical table is 0.743421...
  expect_equal(res_nom$krippendorff_alpha, 0.74342105, tolerance = 1e-4)
  expect_true(res_nom$gwet_ac > 0.70 && res_nom$gwet_ac <= 1)
  expect_true(is.finite(res_nom$fleiss_kappa))
  expect_output(print(res_nom))

  # 2. Interval & ratio scales on the same canonical table
  res_int <- irr_agreement(long_k, "item", "rater", "score", level = "interval")
  # Textbook Krippendorff interval alpha for this canonical table is 0.84896...
  expect_equal(res_int$krippendorff_alpha, 0.84896, tolerance = 1e-3)
  expect_equal(res_int$gwet_type, "AC2")
  expect_true(res_int$gwet_ac > 0.85 && res_int$gwet_ac <= 1)

  res_ord <- irr_agreement(long_k, "item", "rater", "score", level = "ordinal")
  expect_equal(res_ord$gwet_type, "AC2")
  expect_true(res_ord$krippendorff_alpha > 0.75 && res_ord$krippendorff_alpha <= 1)

  res_rat <- irr_agreement(long_k, "item", "rater", "score", level = "ratio")
  expect_equal(res_rat$gwet_type, "AC2")
  expect_true(res_rat$krippendorff_alpha > 0.75 && res_rat$krippendorff_alpha <= 1)

  # 3. High-prevalence paradox: Gwet's AC1 stays high while kappa/alpha collapse
  n_items <- 100L
  r1 <- c(rep("neg", 94L), rep("pos", 6L))
  r2 <- c(rep("neg", 91L), rep("pos", 3L), rep("neg", 3L), rep("pos", 3L))
  paradox_df <- tibble::tibble(
    item = rep(paste0("i", seq_len(n_items)), 2L),
    rater = rep(c("h1", "h2"), each = n_items),
    label = c(r1, r2)
  )
  res_par <- irr_agreement(paradox_df, "item", "rater", "label", level = "nominal")
  expect_equal(res_par$percent_agreement, 0.94, tolerance = 1e-10)
  expect_lt(res_par$fleiss_kappa, 0.55)
  expect_gt(res_par$gwet_ac, 0.90)

  # 4. Bootstrap CIs with withr::with_seed preserve global .Random.seed
  set.seed(999)
  seed_before <- .Random.seed
  res_boot <- irr_agreement(
    long_k, "item", "rater", "score",
    level = "nominal", n_boot = 60L, conf_level = 0.90, seed = 42L
  )
  expect_identical(.Random.seed, seed_before)
  expect_true(all(is.finite(res_boot$metrics$boot_se)))
  expect_true(all(res_boot$metrics$conf_low <= res_boot$metrics$conf_high))

  # Reproducibility with same seed
  res_boot2 <- irr_agreement(
    long_k, "item", "rater", "score",
    level = "nominal", n_boot = 60L, conf_level = 0.90, seed = 42L
  )
  expect_equal(res_boot$metrics$conf_low, res_boot2$metrics$conf_low)
  expect_equal(res_boot$metrics$conf_high, res_boot2$metrics$conf_high)

  # Autoplot renders cleanly both with and without bootstrap CIs
  p1 <- autoplot(res_nom)
  p2 <- autoplot(res_boot)
  expect_s3_class(p1, "ggplot")
  expect_s3_class(p2, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p1))
  expect_no_error(ggplot2::ggplot_build(p2))
})

test_that("irr_agreement handles factor ordering, duplicates, constant ratings, and validation errors", {
  # Factor level preservation for ordinal scale
  fac_df <- tibble::tibble(
    item = rep(paste0("u", 1:10), each = 2),
    rater = rep(c("r1", "r2"), times = 10),
    grade = factor(
      c("low", "low", "low", "med", "med", "med", "med", "high", "high", "high",
        "low", "low", "med", "med", "high", "high", "low", "low", "high", "med"),
      levels = c("low", "med", "high"),
      ordered = TRUE
    )
  )
  res_f <- irr_agreement(fac_df, "item", "rater", "grade", level = "ordinal")
  expect_equal(colnames(res_f$coincidence_matrix), c("low", "med", "high"))
  expect_gt(res_f$krippendorff_alpha, 0.5)

  # Constant 1-category agreement: Gwet AC1 = 1, alpha = NA
  const_df <- tibble::tibble(
    item = rep(paste0("u", 1:6), each = 2),
    rater = rep(c("r1", "r2"), times = 6),
    score = rep("same", 12)
  )
  res_c <- irr_agreement(const_df, "item", "rater", "score", level = "nominal")
  expect_equal(res_c$gwet_ac, 1)
  expect_equal(res_c$percent_agreement, 1)
  expect_true(is.na(res_c$krippendorff_alpha))

  # Duplicate (item, rater) emits warning and succeeds
  dup_df <- rbind(fac_df, fac_df[1L, ])
  expect_warning(
    irr_agreement(dup_df, "item", "rater", "grade", level = "nominal"),
    "Duplicate"
  )

  # Validation errors
  expect_error(irr_agreement(fac_df, "item", "item", "grade"), "distinct columns")
  expect_error(irr_agreement(fac_df, "item", "rater", "grade", level = "interval"), "must be numeric")
  neg_df <- tibble::tibble(
    item = rep(paste0("u", 1:4), each = 2),
    rater = rep(c("r1", "r2"), times = 4),
    score = c(-1, 1, 2, 2, 3, 3, 4, 4)
  )
  expect_error(irr_agreement(neg_df, "item", "rater", "score", level = "ratio"), "non-negative")
  one_rater <- fac_df[fac_df$rater == "r1", ]
  expect_error(irr_agreement(one_rater, "item", "rater", "grade"), "At least 2 distinct raters")
  no_overlap <- tibble::tibble(
    item = paste0("u", 1:6),
    rater = rep(c("r1", "r2"), each = 3),
    score = c("a", "b", "a", "b", "a", "b")
  )
  expect_error(irr_agreement(no_overlap, "item", "rater", "score"), "rated by >= 2 raters")
})

test_that("optimize_coding_budget computes valid Pareto frontier, recommendations, and autoplot", {
  data(ema_coded)
  g <- g_study(ema_coded, score_col = "llm_score", facets = c("prompt", "model"))

  plan <- optimize_coding_budget(
    g,
    total_budget = 3000,
    cost_per_llm_call = 0.02,
    cost_per_human_label = 5,
    n_total_units = 2000,
    r2_llm = 0.72,
    min_human = 30L,
    max_prompts = 5L,
    max_models = 3L,
    target_g = 0.85
  )

  expect_s3_class(plan, "llm_budget_plan")
  expect_equal(nrow(plan$grid), 15L)
  expect_equal(plan$human_only_n, 600L)
  expect_equal(nrow(plan$recommended), 1L)
  expect_true(plan$recommended$feasible)
  expect_true(plan$recommended$meets_target_g)
  expect_lte(plan$recommended$total_cost, 3000 + 1e-6)
  expect_gt(plan$recommended$effective_n, plan$human_only_n)
  expect_gt(plan$recommended$precision_gain, 1)
  expect_gt(nrow(plan$pareto_frontier), 0L)

  # Verify no feasible point dominates any Pareto frontier point
  feas <- plan$grid[plan$grid$feasible, , drop = FALSE]
  for (i in seq_len(nrow(plan$pareto_frontier))) {
    pf_i <- plan$pareto_frontier[i, ]
    dom <- any(
      (feas$g_coef >= pf_i$g_coef - 1e-9 & feas$effective_n >= pf_i$effective_n - 1e-9) &
        (feas$g_coef > pf_i$g_coef + 1e-9 | feas$effective_n > pf_i$effective_n + 1e-9)
    )
    expect_false(dom)
  }

  expect_output(print(plan))
  p <- autoplot(plan)
  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p))

  # Single-facet G-study works seamlessly
  g1 <- g_study(ema_coded, score_col = "llm_score", facets = "prompt")
  plan1 <- optimize_coding_budget(
    g1, total_budget = 2000, cost_per_llm_call = 0.01,
    cost_per_human_label = 5, n_total_units = 1000, target_g = 0.80
  )
  expect_equal(unique(plan1$grid$n_models), 1L)
  expect_equal(nrow(plan1$recommended), 1L)

  # Unattainable target_g warns and falls back to best feasible allocation
  expect_warning(
    plan_hi <- optimize_coding_budget(
      g, total_budget = 2500, cost_per_llm_call = 0.02,
      cost_per_human_label = 5, n_total_units = 1000, target_g = 0.9999
    ),
    "No feasible allocation achieved target_g"
  )
  expect_equal(nrow(plan_hi$recommended), 1L)

  # Budget too small for min_human + 1x1 LLM warns and returns empty recommendation
  expect_warning(
    plan_tiny <- optimize_coding_budget(
      g, total_budget = 50, cost_per_llm_call = 0.50,
      cost_per_human_label = 5, n_total_units = 500, min_human = 30L
    ),
    "cannot fund LLM coding"
  )
  expect_equal(nrow(plan_tiny$recommended), 0L)
  expect_no_error(capture.output(suppressMessages(print(plan_tiny))))
  expect_s3_class(autoplot(plan_tiny), "ggplot")

  # Validation error on non-g_study input
  expect_error(optimize_coding_budget(list(), 1000, 0.01, 5, 500), "llm_g_study")
})

test_that("ppi_compare_groups recovers true subgroup differences under strong DPF and supports multi-group contrasts", {
  # Strong differential LLM bias across groups (true difference = 0.50; naive LLM sees +1.70!)
  set.seed(707)
  n_per_g <- 600L
  n_lab_g <- 100L
  y_a <- rnorm(n_per_g, mean = 3.0, sd = 1.0)
  y_b <- rnorm(n_per_g, mean = 3.5, sd = 1.0)
  # Group B has +1.2 uniform DPF bias in LLM scores!
  f_a <- y_a + rnorm(n_per_g, sd = 0.45)
  f_b <- y_b + 1.20 + rnorm(n_per_g, sd = 0.45)

  df <- tibble::tibble(
    group = factor(c(rep("control", n_per_g), rep("treatment", n_per_g)), levels = c("control", "treatment")),
    human_score = c(y_a[seq_len(n_lab_g)], rep(NA_real_, n_per_g - n_lab_g),
                    y_b[seq_len(n_lab_g)], rep(NA_real_, n_per_g - n_lab_g)),
    llm_score = c(f_a, f_b)
  )

  cmp <- ppi_compare_groups(df, group_col = "group", method = "ppi++", conf_level = 0.95)
  expect_s3_class(cmp, "llm_ppi_subgroup")
  expect_equal(nrow(cmp$group_estimates), 2L)
  expect_equal(nrow(cmp$contrasts), 1L)
  expect_equal(cmp$contrasts$contrast[1L], "treatment - control")

  # True contrast = 0.50 must fall inside PPI++ 95% CI, while naive LLM is severely biased (> 1.4)
  expect_true(cmp$contrasts$conf_low[1L] <= 0.50 && cmp$contrasts$conf_high[1L] >= 0.50)
  naive_c <- cmp$contrast_benchmarks[cmp$contrast_benchmarks$method == "naive_llm", ]
  expect_gt(naive_c$estimate[1L], 1.45)

  # PPI++ SE should be strictly tighter than human-only SE
  hum_c <- cmp$contrast_benchmarks[cmp$contrast_benchmarks$method == "human_only", ]
  expect_lt(cmp$contrasts$std_error[1L], hum_c$std_error[1L])

  # Standard PPI (lambda = 1) and separate unlabeled data frame
  lab_only <- df[!is.na(df$human_score), ]
  unlab_only <- df[is.na(df$human_score), c("group", "llm_score")]
  cmp_ppi <- ppi_compare_groups(lab_only, group_col = "group", unlabeled = unlab_only, method = "ppi")
  expect_true(all(cmp_ppi$group_estimates$lambda == 1))

  # 3-group comparison produces 3 pairwise contrasts with BH-adjusted p-values and 2-df omnibus test
  y_c <- rnorm(n_per_g, mean = 4.2, sd = 1.0)
  f_c <- y_c - 0.8 + rnorm(n_per_g, sd = 0.45)
  df3 <- rbind(
    df,
    tibble::tibble(
      group = factor(rep("group_c", n_per_g)),
      human_score = c(y_c[seq_len(n_lab_g)], rep(NA_real_, n_per_g - n_lab_g)),
      llm_score = f_c
    )
  )
  cmp3 <- ppi_compare_groups(df3, group_col = "group")
  expect_equal(nrow(cmp3$contrasts), 3L)
  expect_equal(cmp3$omnibus_test$df, 2L)
  expect_lt(cmp3$omnibus_test$p_value, 0.001)
  expect_true(all(cmp3$contrasts$p_adj >= cmp3$contrasts$p_value - 1e-12))

  expect_output(print(cmp3))
  p_grp <- autoplot(cmp3, type = "groups")
  p_con <- autoplot(cmp3, type = "contrasts")
  expect_s3_class(p_grp, "ggplot")
  expect_s3_class(p_con, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p_grp))
  expect_no_error(ggplot2::ggplot_build(p_con))

  # Small-sample group triggers finite Welch-Satterthwaite df cleanly
  df_small <- df[c(1:10, 101:150, 601:610, 701:750), ]
  cmp_sm <- ppi_compare_groups(df_small, group_col = "group")
  expect_true(is.finite(cmp_sm$contrasts$df[1L]))

  # Validation errors
  df_one_g <- df[df$group == "control", ]
  expect_error(ppi_compare_groups(df_one_g, group_col = "group"), "at least 2 distinct")
  df_too_few <- df[c(1, 101:110, 601:610, 701:710), ]
  expect_error(ppi_compare_groups(df_too_few, group_col = "group"), "at least 2 labeled")
})

test_that("llmmetric_app and run_llmmetric_app construct Shiny studio cleanly without blocking", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")

  app1 <- llmmetric_app()
  expect_s3_class(app1, "shiny.appobj")

  app2 <- run_llmmetric_app(launch = FALSE)
  expect_s3_class(app2, "shiny.appobj")

  # Custom data parameter works
  data(ema_coded)
  app3 <- llmmetric_app(data = ema_coded)
  expect_s3_class(app3, "shiny.appobj")

  # Invalid flags/ports rejected cleanly
  expect_error(run_llmmetric_app(launch = "no"), "TRUE or FALSE")
  expect_error(run_llmmetric_app(port = 99999L, launch = FALSE), "between 1 and 65535")

  # Adaptive Light/Dark plot helper works cleanly in both modes
  g <- g_study(ema_coded, score_col = "llm_score", facets = c("prompt", "model"))
  p_light <- llmmetric:::apply_shiny_plot_theme(autoplot(g), dark = FALSE)
  p_dark <- llmmetric:::apply_shiny_plot_theme(autoplot(g), dark = TRUE)
  expect_s3_class(p_light, "ggplot")
  expect_s3_class(p_dark, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p_light))
  expect_no_error(ggplot2::ggplot_build(p_dark))

  # Exercise Shiny server reactives across all 4 tabs using shiny::testServer
  shiny::testServer(llmmetric:::llmmetric_shiny_server(ema_coded), {
    session$setInputs(
      color_mode = "light",
      g_facets = c("prompt", "model"),
      d_target = 0.85,
      irr_level = "interval",
      irr_rater = "prompt",
      ppi_method = "ppi++",
      ppi_model_type = "lm_full",
      val_frac = 0.42,
      ppi_conf = 0.95,
      dpf_plot_type = "curves",
      sub_method = "ppi++",
      sub_plot_type = "groups",
      sub_conf = 0.95,
      b_total = 3000,
      b_llm_cost = 0.02,
      b_hum_cost = 5,
      b_units = 2000,
      b_r2 = 0.72,
      b_target_g = 0.85,
      b_max_p = 5,
      b_max_m = 3
    )

    expect_s3_class(g_res(), "llm_g_study")
    expect_s3_class(d_res(), "llm_d_study")
    expect_s3_class(irr_res(), "llm_irr_agreement")
    expect_s3_class(ppi_fit(), "llm_ppi")
    expect_s3_class(dpf_res(), "llm_dpf")
    expect_s3_class(sub_ppi_res(), "llm_ppi_subgroup")
    expect_s3_class(budget_res(), "llm_budget_plan")

    # Verify HTML/table outputs render cleanly
    expect_true(nzchar(output$tab1_kpis$html))
    expect_true(nzchar(output$tab2_kpis$html))
    expect_true(nzchar(output$tab3_kpis$html))
    expect_true(nzchar(output$tab4_kpis$html))
    expect_true(nzchar(output$g_table))
    expect_true(nzchar(output$irr_table))
    expect_true(nzchar(output$ppi_apa_table))
    expect_true(nzchar(output$dpf_table))
    expect_true(nzchar(output$sub_contrast_table))
    expect_true(nzchar(output$budget_table))

    # Exercise alternate branches (dark mode, ordinal/ratio IRR, calibrated/mean PPI, reset)
    session$setInputs(color_mode = "dark", irr_level = "ordinal", ppi_method = "calibrated", val_frac = 0.25)
    expect_true(is_dark())
    expect_equal(irr_res()$level, "ordinal")
    expect_s3_class(ppi_fit(), "llm_ppi_calibrated")

    session$setInputs(irr_level = "ratio", ppi_model_type = "mean", ppi_method = "ppi")
    expect_equal(irr_res()$level, "ratio")
    expect_s3_class(ppi_fit(), "llm_ppi_mean")

    # Infeasible budget KPI branch
    session$setInputs(b_total = 10, b_llm_cost = 1.0)
    expect_true(nzchar(output$tab4_kpis$html))
    expect_true(nzchar(output$budget_table))
  })
})
