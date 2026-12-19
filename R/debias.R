#' Merge MPD flows with origin-marginal benchmark for coverage-bias measurement
#'
#' The benchmark is ECEPOV "Total Commuters by Origin" — a flow marginal, not a
#' population count. `measure_bias()` requires the column to be named
#' `population`, so we satisfy that contract while keeping the math honest:
#' the resulting `coverage_score = U_i / P_i` is a **flow coverage ratio**
#' (MPD outflows / Census commuter outflow benchmark), not the canonical
#' population coverage score (which is computed separately in
#' `merge_population_coverage()`).
merge_datasets <- function(mpd_clean, benchmark_clean) {
  bench_df <- benchmark_clean |>
    dplyr::select(origin, target)

  user_df <- mpd_clean |>
    dplyr::group_by(origin) |>
    dplyr::summarise(user_count = sum(flow, na.rm = TRUE), .groups = "drop")

  coverage_df <- bench_df |>
    dplyr::inner_join(user_df, by = "origin") |>
    dplyr::mutate(
      mpd_source = "MITMS",
      population = target
    ) |>
    dplyr::select(-target)

  list(
    mpd = mpd_clean,
    benchmark = benchmark_clean,
    coverage = coverage_df
  )
}

#' Measure coverage bias via debiasR
#'
#' Wraps `debiasR::measure_bias()`. Returns canonical columns
#' `coverage_score = U_i/P_i` and `coverage_bias = 1 - U_i/P_i`. On
#' `merge_datasets()` output these are the flow-to-benchmark ratio (MPD outflow /
#' Census commuters), not phone coverage: anything weighted by them is
#' benchmark-informed, not a coverage correction.
measure_coverage_bias <- function(merged_dataset_or_df) {
  coverage_df <- if (is.data.frame(merged_dataset_or_df)) merged_dataset_or_df else merged_dataset_or_df$coverage
  debiasR::measure_bias(coverage_df)
}

#' Measure coverage bias for every destination-purpose filter combination
measure_activity_combo_coverage <- function(mpd_raw, benchmark_clean) {
  purposes <- c("work_or_study", "infrequent_activity", "frequent_activity")
  purpose_sets <- unlist(
    lapply(
      seq_along(purposes),
      \(set_size) combn(purposes, set_size, simplify = FALSE)
    ),
    recursive = FALSE
  )

  benchmark <- benchmark_clean |>
    dplyr::transmute(origin = as.character(origin), population = target)

  dplyr::bind_rows(lapply(purpose_sets, function(purpose_set) {
    activity_flows <- mpd_raw |>
      dplyr::filter(
        activity_origin == "home",
        activity_destination %in% purpose_set
      ) |>
      dplyr::transmute(
        origin = as.character(id_origin),
        flow = as.numeric(flow)
      ) |>
      dplyr::summarise(
        user_count = sum(flow, na.rm = TRUE),
        .by = origin
      )

    benchmark |>
      dplyr::inner_join(activity_flows, by = "origin") |>
      dplyr::mutate(mpd_source = "MITMS") |>
      debiasR::measure_bias() |>
      dplyr::mutate(
        filter_id = paste(purpose_set, collapse = "+"),
        filter_label = paste(
          tools::toTitleCase(gsub("_", " ", purpose_set)),
          collapse = " + "
        ),
        filter_size = length(purpose_set)
      )
  }))
}

#' Summarize destination-purpose filter coverage across municipalities and days
summarize_activity_combo_coverage <- function(activity_combo_coverage_combined) {
  activity_combo_coverage_combined |>
    dplyr::summarise(
      median_coverage = stats::median(coverage_score, na.rm = TRUE),
      mean_coverage = mean(coverage_score, na.rm = TRUE),
      municipalities = dplyr::n_distinct(origin),
      days = dplyr::n_distinct(day),
      observations = dplyr::n(),
      .by = c(filter_id, filter_label, filter_size)
    ) |>
    dplyr::mutate(
      representation = dplyr::case_when(
        median_coverage > 1 ~ "Overrepresented",
        median_coverage < 1 ~ "Underrepresented",
        TRUE ~ "Matches benchmark"
      )
    ) |>
    dplyr::arrange(filter_size, filter_label)
}

#' Merge and compute the MITMA/census resident ratio (debiasR Vignette v04)
#'
#' MITMA resident counts are population-expanded estimates, so this ratio
#' compares two population estimates; it is not the share of residents observed.
merge_population_coverage <- function(mitms_pop_raw, census_population) {
  coverage_df <- census_population |>
    dplyr::inner_join(mitms_pop_raw, by = "origin") |>
    dplyr::rename(user_count = mitms_resident_count) |>
    dplyr::mutate(mpd_source = "MITMS")

  debiasR::measure_bias(coverage_df)
}

#' Standardized user-count residuals (origin-marginal, debiasR canonical name)
measure_user_count_residuals <- function(merged_dataset_or_df) {
  coverage_df <- if (is.data.frame(merged_dataset_or_df)) merged_dataset_or_df else merged_dataset_or_df$coverage
  res <- debiasR::validate_bias_residual_structure(
    coverage_df = coverage_df,
    coverage_area_col = "origin",
    population_col = "population",
    user_count_col = "user_count"
  )
  res$area_level
}

#' Selection-rate adjustment calibrated on origin margins (no pseudo-OD)
#'
#' The benchmark has origin totals only. Passing it to `adjust_selection_rate()`
#' as a diagonal pseudo-OD table (destination = origin) is wrong: the function
#' joins MPD and benchmark on (origin, destination) before aggregating, so only
#' intrazonal MPD flows were scored against whole-origin totals, which inflated
#' the calibrated flows. Here r_t is calibrated directly on origin totals:
#'
#'   r* = argmin_r sum_i | sum_j F_ij w_i(r) - T_i |,  w_i(r) = 1 / (I_i p_i + (1 - I_i) r)
#'
#' and then passed to debiasR as `r_global`. Because 1 / w_i(r) is linear in r,
#' two debiasR runs (r = 1, r = 2) recover I_i p_i and 1 - I_i exactly, using
#' debiasR's own covariate normalisation; the final run is checked against them.
#'
#' Caveat: with `coverage_df = daily_coverage_bias`, p_i = MPD outflow / Census
#' commuter outflow, i.e. it is derived from the same benchmark the result is
#' validated against. For I_i = 1 the weight reproduces the benchmark exactly.
#' This is a benchmark-informed, in-sample calibration, not a coverage correction.
#' With `coverage_df = daily_pop_coverage` (the pipeline default), p_i = MITMA
#' residents / Census residents, which does not use the benchmark; r_t is still
#' fitted to the benchmark.
#'
#' @param r_grid Candidate r values. Default: 4,001 log-spaced values from
#'   min(p) / 10 to max(p) * 10. The fit stops if r* lies on a grid edge.
adjust_origin_flows_selection_rate <- function(mpd_od_df, coverage_df, covariates_df,
                                               covariate_col, benchmark_clean,
                                               r_grid = NULL) {
  run <- function(r) {
    debiasR::adjust_selection_rate(
      mpd_od_df = mpd_od_df,
      coverage_df = coverage_df,
      covariates_df = covariates_df,
      covariate_col = covariate_col,
      weight_by = "origin",
      r_global = r,
      clip_min = 0,
      clip_max = Inf
    )
  }

  # Per-origin coefficients of 1 / w_i(r) = a_i + b_i r, a_i = I_i p_i, b_i = 1 - I_i
  at_1 <- run(1)
  at_2 <- run(2)
  origin_terms <- tibble::tibble(
    origin = as.character(at_1$origin),
    flow = at_1$flow,
    a = 2 / at_1$weight_origin - 1 / at_2$weight_origin,
    b = 1 / at_2$weight_origin - 1 / at_1$weight_origin
  ) |>
    dplyr::filter(is.finite(a), is.finite(b)) |>
    dplyr::summarise(flow = sum(flow), a = dplyr::first(a), b = dplyr::first(b), .by = origin) |>
    dplyr::inner_join(
      benchmark_clean |> dplyr::transmute(origin = as.character(origin), target = as.numeric(target)),
      by = "origin"
    )
  if (nrow(origin_terms) == 0) stop("No benchmark origin has usable selection weights.")

  if (is.null(r_grid)) {
    pen <- coverage_df$user_count / coverage_df$population
    pen <- pen[is.finite(pen) & pen > 0]
    r_grid <- exp(seq(log(min(pen) / 10), log(max(pen) * 10), length.out = 4001))
  }
  loss <- vapply(
    r_grid,
    function(r) sum(abs(origin_terms$flow / (origin_terms$a + origin_terms$b * r) - origin_terms$target)),
    numeric(1)
  )
  best <- which.min(loss)
  if (best %in% c(1L, length(r_grid))) {
    stop("Selection rate r* = ", signif(r_grid[best], 4), " lies on the edge of r_grid [",
         signif(min(r_grid), 4), ", ", signif(max(r_grid), 4), "] for ", covariate_col, ".")
  }

  out <- run(r_grid[best])
  achieved <- out |>
    dplyr::filter(is.finite(weight_origin)) |>
    dplyr::summarise(flow_adj = sum(flow_adj), .by = origin) |>
    dplyr::inner_join(origin_terms, by = "origin")
  predicted <- achieved$flow / (achieved$a + achieved$b * r_grid[best])
  if (max(abs(achieved$flow_adj / predicted - 1)) > 1e-8) {
    stop("Selection-rate calibration does not reproduce debiasR's weights for ", covariate_col, ".")
  }

  attr(out, "r_global") <- r_grid[best]
  attr(out, "r_calibration") <- tibble::tibble(r = r_grid, loss = loss)
  attr(out, "n_origins_scored") <- nrow(origin_terms)
  out
}

#' Calibrated r_t per covariate, from `adjust_origin_flows_selection_rate()` results
selection_rate_summary <- function(fits) {
  dplyr::bind_rows(lapply(names(fits), function(covariate) {
    tibble::tibble(
      covariate = covariate,
      r_global = attr(fits[[covariate]], "r_global"),
      n_origins_scored = attr(fits[[covariate]], "n_origins_scored")
    )
  }))
}

#' Raking-ratio adjustment against origin-marginal targets
#'
#' Canonical debiasR method for marginal-origin-only benchmarks
#' (`adjust_raking_ratio()` accepts `origin_targets` directly; no OD benchmark
#' required). Returns an OD-level adjusted-flow table.
adjust_origin_flows_raking <- function(mpd_od_df, benchmark_clean, tol = 1e-4) {
  origin_targets <- benchmark_clean |>
    dplyr::transmute(
      origin = as.character(origin),
      target = as.numeric(target)
    )
  # Targets on origins without MPD rows cannot be met; keep them out of the fit
  # and count them, instead of letting them be dropped silently.
  n_absent <- sum(!origin_targets$origin %in% mpd_od_df$origin)
  origin_targets <- dplyr::filter(origin_targets, origin %in% mpd_od_df$origin)

  res <- debiasR::adjust_raking_ratio(
    mpd_od_df = mpd_od_df,
    origin_targets = origin_targets,
    max_iter = 200,
    tol = 1e-6,
    clip_min = 0,
    clip_max = Inf
  )

  # debiasR's convergence flag is not enough on its own (zero rows, absent
  # targets): compute the achieved margins and fail if any target is missed.
  margin_check <- origin_targets |>
    dplyr::left_join(
      res |> dplyr::summarise(achieved = sum(flow_adj, na.rm = TRUE), .by = origin),
      by = "origin"
    ) |>
    dplyr::mutate(achieved = dplyr::coalesce(achieved, 0), rel_gap = achieved / target - 1)
  max_gap <- max(abs(margin_check$rel_gap[margin_check$target > 0]))
  if (!isTRUE(attr(res, "ipf_converged")) || max_gap > tol) {
    stop("Raking missed its origin targets: ipf_converged = ", attr(res, "ipf_converged"),
         ", max |achieved / target - 1| = ", signif(max_gap, 3))
  }
  attr(res, "margin_check") <- margin_check
  attr(res, "n_targets_without_mpd") <- n_absent
  res
}

#' Inverse-penetration adjustment using the MITMA/census resident ratio at origins
#'
#' "Penetration" here is MITMA's estimated residents / census population. MITMA
#' publishes population-expanded estimates, not raw phone counts, so this ratio
#' is not the share of residents observed by the operator: the result is a
#' population-ratio rescaling of already-expanded flows, not a coverage
#' correction. Origins without a resident ratio get `flow_adj = NA`.
adjust_origin_flows_inverse_penetration <- function(mpd_od_df, pop_coverage_df) {
  cov_df <- pop_coverage_df |>
    dplyr::select(origin, population, user_count) |>
    dplyr::mutate(
      origin = as.character(origin),
      mpd_source = "MITMS"
    )
  debiasR::adjust_inverse_penetration(
    mpd_od_df = mpd_od_df,
    coverage_df = cov_df,
    weight_by = "origin"
  )
}

#' Sum flows to origin margins per day
#'
#' The benchmark is one day of commuters, so margins must never be summed across
#' the days of a combined (multi-day) table. Also counts missing flows.
origin_day_margins <- function(df, flow_col = "flow_adj") {
  df |>
    dplyr::summarise(
      n_na = sum(is.na(.data[[flow_col]])),  # before flow_adj is overwritten
      flow_adj = sum(.data[[flow_col]], na.rm = TRUE),
      .by = c(day, origin)
    ) |>
    dplyr::mutate(origin = as.character(origin))
}

#' Validate adjusted flows against the origin-marginal benchmark
#'
#' Aggregates adjusted OD flows to origin margins per day and compares every
#' (day, benchmark origin) pair with the one-day benchmark. Origins with no
#' adjusted flow count as 0 (counted in `n_origin_days_missing`), zeros are kept
#' (`drop_zeros = FALSE`), so all methods are scored on the same pairs. The
#' (day, origin) key is encoded as a diagonal table only because the debiasR
#' validator expects OD columns. Metrics are origin-margin fit, not OD-cell fit.
validate_origin_margin <- function(adj_df, benchmark_clean, method_name,
                                   flow_col_adj = "flow_adj") {
  adj_origin <- origin_day_margins(adj_df, flow_col_adj)
  scored <- tidyr::expand_grid(
    day = unique(adj_df$day),
    benchmark_clean |> dplyr::transmute(origin = as.character(origin), flow = as.numeric(target))
  ) |>
    dplyr::left_join(adj_origin, by = c("day", "origin")) |>
    dplyr::mutate(key = paste(day, origin, sep = "|"))

  res <- debiasR::validate_flow_overall(
    adj_df = scored |> dplyr::transmute(origin = key, destination = key, flow_adj = dplyr::coalesce(flow_adj, 0)),
    benchmark_od_df = scored |> dplyr::transmute(origin = key, destination = key, flow),
    method_name = method_name,
    drop_zeros = FALSE
  )
  res$n_origin_days_missing <- sum(is.na(scored$flow_adj))
  res$n_na_flow_adj_rows <- sum(adj_origin$n_na)
  res
}

#' Bias coefficient diagnostic for the multilevel (reduced-form) fit
#'
#' The counterfactual sets `bias_e_origin` to 0, far outside its observed range,
#' so the level of `flow_adj` is an extrapolation. Report the coefficient, its
#' standard error and the observed range instead of a level comparison. Here
#' `bias_e_origin = 1 - MPD outflow / Census commuters` is benchmark-derived.
summarise_multilevel_bias <- function(ml_fit) {
  fit <- attr(ml_fit, "model")
  est <- stats::coef(summary(fit))["bias_e_origin", ]
  bias <- range(ml_fit$bias_e_origin, na.rm = TRUE)
  tibble::tibble(
    bias_coef = unname(est[1]),
    bias_coef_se = unname(est[2]),
    bias_e_origin_min = bias[1],
    bias_e_origin_max = bias[2],
    counterfactual_multiplier_min = min(exp(-est[1] * bias)),
    counterfactual_multiplier_max = max(exp(-est[1] * bias)),
    total_flow_adj_over_mpd = sum(ml_fit$flow_adj, na.rm = TRUE) / sum(ml_fit$flow, na.rm = TRUE)
  )
}
