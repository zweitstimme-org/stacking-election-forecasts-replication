# Combination schemes and evaluation designs for the US application.
#
# Used by 03_post_estimation.R (via R/us_post_estimation.R), 05_robustness_L.R,
# 04b_performance_subsets.R, 04e_jackknife_leavek.R and 04g_alpha_sensitivity.R.
#
# Schemes (all produce one weight vector on the simplex per fit):
#   stacking          log-score stacking (Yao et al. 2018), fit with the fully
#                     converged optimiser stacking_weights_opt() (../R/stacking_optim.R;
#                     KKT-checked, invariant to column order). Used everywhere.
#   pseudobma         loo::pseudobma_weights(BB = FALSE)
#   pseudobma_bb      loo::pseudobma_weights(BB = TRUE)   (Bayesian bootstrap)
#   wisdom_of_crowds  EBMA with wisdom-of-crowds c (default 0.05, Montgomery et
#                     al. 2015; env EBMA_WOC_CONST, see resolve_ebma_woc_const())
#   equal             1 / K (untrained benchmark)
#   bayes_stacking    posterior mean of the stacking weights under a
#                     Dirichlet(alpha = 1) prior (R/bayesian_stacking.R)
#   best_so_far       all weight on the model with the highest summed LFO lpd
#                     on the calibration elections (single-model selection);
#                     only meaningful in the expanding window.
#
# Designs (both score the same eval_years):
#   pooled     weights fit once on all eval_years, scored on the same years
#              (in-sample description; stacking is an upper bound there).
#   expanding  for each eval year e, weights fit only on complete LFO holdouts
#              before e (>= 4), then applied to e (out of sample at both stages).
#
# Every combined forecast is the mixture sum_k w_k p_k(y) of the component LFO
# predictives: lpd = log_sum_exp(log w_k + lpd_k); point forecast = exact
# mixture mean sum_k w_k E_k[y].

US_METHODS_POOLED <- c(
  "bayes_stacking", "stacking", "wisdom_of_crowds", "pseudobma",
  "pseudobma_bb", "equal"
)
US_METHODS_EXPANDING <- c(US_METHODS_POOLED, "best_so_far")

US_BS_ALPHA <- 1
US_BS_N     <- 2e5
US_BS_SEED  <- 20261210L
US_MIN_CALIB <- 4L

us_method_display <- function(method) {
  dplyr::case_when(
    method == "bayes_stacking"    ~ "Bayesian stacking",
    method == "stacking"          ~ "Stacking",
    method == "pseudobma"         ~ "Pseudo-BMA",
    method == "pseudobma_bb"      ~ "Pseudo-BMA+",
    method == "wisdom_of_crowds"  ~ "EBMA (wisdom of crowds)",
    method == "equal"             ~ "Equal weights",
    method == "best_so_far"       ~ "Best model so far",
    TRUE                          ~ as.character(method)
  )
}

us_model_short <- function(x) {
  key <- c(algara = "M1", lockerbie = "M2", tien = "M3", saeki = "M4",
           fair = "M5", abramowitz = "M6", erikson_wlezien = "M7",
           hibbs = "M8", campbell = "M9")
  out <- unname(key[as.character(x)])
  ifelse(is.na(out), as.character(x), out)
}

us_model_label <- function(x) {
  key <- c(
    algara = "M1 (Algara et al. 2025)", lockerbie = "M2 (Lockerbie 2025)",
    tien = "M3 (Tien & Lewis-Beck 2025)", saeki = "M4 (Saeki 2025)",
    fair = "M5 (Fair 2022)", abramowitz = "M6 (Abramowitz 2008)",
    erikson_wlezien = "M7 (Erikson & Wlezien 2008)", hibbs = "M8 (Hibbs 2000)",
    campbell = "M9 (Campbell 2008)")
  out <- unname(key[as.character(x)])
  ifelse(is.na(out), as.character(x), out)
}

US_MODEL_ORDER <- c("algara", "lockerbie", "tien", "saeki", "fair",
                    "abramowitz", "erikson_wlezien", "hibbs", "campbell")

uc_log_sum_exp <- function(x) {
  x <- x[is.finite(x)]
  if (!length(x)) return(-Inf)
  m <- max(x)
  m + log(sum(exp(x - m)))
}

uc_safe <- function(expr_fun, K) {
  w <- tryCatch(as.numeric(suppressMessages(suppressWarnings(expr_fun()))),
                error = function(e) NULL)
  if (is.null(w) || length(w) != K || any(!is.finite(w)) || sum(w) <= 0) {
    w <- rep(1 / K, K)
  }
  w / sum(w)
}

#' Source the repo-root shared helpers (bayesian_stacking.R, expanding_window.R).
us_source_shared <- function(repo_root = normalizePath(getwd())) {
  shared <- normalizePath(file.path(repo_root, "..", "R"), mustWork = TRUE)
  source(file.path(shared, "bayesian_stacking.R"), local = parent.frame())
  source(file.path(shared, "stacking_optim.R"), local = parent.frame())
  source(file.path(shared, "expanding_window.R"), local = parent.frame())
  ebma <- file.path(repo_root, "R", "us_ebma_woc.R")
  source(ebma, local = parent.frame())
  invisible(TRUE)
}

#' Load the LFO panel of one L_min as year x model matrices.
#'
#' keep_years: holdouts with finite lpd and full draws for every model.
#' eval_years: keep_years with >= 4 earlier complete holdouts (scored years).
us_load_panel <- function(L_min, ndraws = 2000L, repo_root = normalizePath(getwd()),
                          keep_draws = FALSE) {
  out_dir <- file.path(repo_root, "output", "mdl_est")
  draws <- readRDS(file.path(out_dir, paste0("us_brms_lfo_draws_common_Lmin_", L_min, "_S", ndraws, ".rds")))
  lpd_long <- readr::read_csv(
    file.path(out_dir, paste0("us_brms_lfo_lpd_common_Lmin_", L_min, ".csv")),
    show_col_types = FALSE) |>
    dplyr::filter(is.finite(lpd)) |>
    dplyr::mutate(year = as.integer(year))
  models <- intersect(US_MODEL_ORDER, names(draws))
  years <- sort(unique(lpd_long$year))
  mk <- function(col) {
    m <- matrix(NA_real_, length(years), length(models),
                dimnames = list(as.character(years), models))
    idx <- cbind(match(lpd_long$year, years), match(lpd_long$model, models))
    ok <- !is.na(idx[, 2])
    m[idx[ok, , drop = FALSE]] <- lpd_long[[col]][ok]
    m
  }
  lpd  <- mk("lpd")
  mean_m <- matrix(NA_real_, length(years), length(models),
                   dimnames = list(as.character(years), models))
  for (m in models) for (yy in years) {
    dd <- draws[[m]][[as.character(yy)]]
    if (!is.null(dd) && length(dd) == ndraws && !anyNA(dd)) mean_m[as.character(yy), m] <- mean(dd)
  }
  obs <- lpd_long |> dplyr::distinct(year, observed)
  obs <- stats::setNames(obs$observed[match(years, obs$year)], years)
  complete <- stats::complete.cases(lpd) & stats::complete.cases(mean_m)
  keep_years <- years[complete]
  eval_years <- keep_years[vapply(keep_years, function(yy) sum(keep_years < yy) >= US_MIN_CALIB, logical(1))]
  list(
    L_min = L_min, models = models, years = years,
    keep_years = keep_years, eval_years = eval_years,
    lpd = lpd, mean = mean_m, obs = obs,
    draws = if (keep_draws) draws else NULL
  )
}

#' Fit the requested schemes on the calibration years `fit_years`.
#' @return methods x models weight matrix; attribute `ess` (Bayesian stacking).
us_fit_weights <- function(P, fit_years, methods, models = P$models,
                           bs_alpha = US_BS_ALPHA, bs_n = US_BS_N,
                           bs_seed = US_BS_SEED, pbb_seed = 123L,
                           ebma_const = resolve_ebma_woc_const()) {
  K  <- length(models)
  fy <- as.character(fit_years)
  lp <- P$lpd[fy, models, drop = FALSE]
  W  <- matrix(NA_real_, length(methods), K, dimnames = list(methods, models))
  ess <- NA_real_
  if (K == 1L) {
    W[] <- 1
    attr(W, "ess") <- ess
    return(W)
  }
  for (meth in methods) {
    W[meth, ] <- switch(
      meth,
      stacking = {
        w <- stacking_weights_opt(lp)
        if (!isTRUE(attr(w, "converged")))
          warning(sprintf("stacking optimiser: KKT violation %.2e", attr(w, "kkt_violation")))
        as.numeric(w)
      },
      pseudobma = uc_safe(function() loo::pseudobma_weights(lp, BB = FALSE), K),
      pseudobma_bb = {
        set.seed(pbb_seed)
        uc_safe(function() loo::pseudobma_weights(lp, BB = TRUE), K)
      },
      wisdom_of_crowds = {
        pred_cal <- P$mean[fy, models, drop = FALSE]
        cst <- ebma_const
        if (identical(cst, "loo_tune"))   # EBMA_WOC_CONST=loo_tune: tune c on calibration years
          cst <- tune_ebma_woc_const(pred_cal, as.numeric(P$obs[fy]), models)
        eb <- tryCatch(
          fit_ebma_woc_holdout(
            pred_cal = pred_cal, outcome_cal = as.numeric(P$obs[fy]),
            pred_test = pred_cal[1, , drop = FALSE], model_names = models,
            const = cst),
          error = function(e) NULL)
        if (is.null(eb)) rep(1 / K, K) else {
          w <- as.numeric(eb$weights[models])
          w / sum(w)
        }
      },
      equal = rep(1 / K, K),
      bayes_stacking = {
        bs <- bayes_stacking_weights(lp, alpha = bs_alpha, n = bs_n, seed = bs_seed)
        ess <- bs$ess
        as.numeric(bs$weights)
      },
      best_so_far = {
        tot <- colSums(lp)
        as.numeric(seq_len(K) == which.max(tot))
      },
      stop("Unknown method: ", meth)
    )
  }
  attr(W, "ess") <- ess
  W
}

#' Score a weight matrix on one election.
us_score_year <- function(P, W, year, models = colnames(W)) {
  yy <- as.character(year)
  lpds  <- P$lpd[yy, models]
  means <- P$mean[yy, models]
  rows <- lapply(rownames(W), function(meth) {
    w <- W[meth, models]
    tibble::tibble(
      year = as.integer(year), method = meth,
      lpd = uc_log_sum_exp(log(w) + lpds),
      pred_mean = sum(w * means),
      observed = as.numeric(P$obs[yy])
    )
  })
  dplyr::bind_rows(rows)
}

#' Run the pooled and/or expanding-window designs for one model set.
#'
#' @return list(scores, weights, ess, summary)
us_run_designs <- function(P, models = P$models,
                           designs = c("pooled", "expanding"),
                           methods_pooled = US_METHODS_POOLED,
                           methods_expanding = US_METHODS_EXPANDING,
                           bs_alpha = US_BS_ALPHA, bs_n = US_BS_N,
                           bs_seed = US_BS_SEED, ebma_const = resolve_ebma_woc_const(),
                           pooled_pbb_seed = 123L) {
  scores <- list(); weights <- list(); ess <- list()
  if ("pooled" %in% designs) {
    W <- us_fit_weights(P, P$eval_years, methods_pooled, models,
                        bs_alpha = bs_alpha, bs_n = bs_n, bs_seed = bs_seed,
                        pbb_seed = pooled_pbb_seed, ebma_const = ebma_const)
    for (yy in P$eval_years) {
      scores[[length(scores) + 1L]] <- dplyr::mutate(us_score_year(P, W, yy, models), design = "pooled")
    }
    weights[[length(weights) + 1L]] <- tibble::tibble(
      design = "pooled", year = NA_integer_, n_calib = length(P$eval_years),
      method = rep(rownames(W), times = ncol(W)),
      model = rep(colnames(W), each = nrow(W)), weight = as.numeric(W))
    ess[[length(ess) + 1L]] <- tibble::tibble(design = "pooled", year = NA_integer_, ess = attr(W, "ess"))
  }
  if ("expanding" %in% designs) {
    # Expanding window via the shared helper: units = all complete holdouts;
    # the first scored unit has >= 4 earlier holdouts, i.e. exactly eval_years.
    ew <- expanding_window(
      units = P$keep_years,
      fit_fun = function(train) {
        # Pseudo-BMA+ bootstrap seed keyed to the fold (uses no test-year data);
        # kept as 1000 + test year so existing PBMA+ numbers are reproduced.
        yy <- P$keep_years[P$keep_years > max(train)][1]
        W <- us_fit_weights(P, train, methods_expanding, models,
                            bs_alpha = bs_alpha, bs_n = bs_n, bs_seed = bs_seed,
                            pbb_seed = 1000L + yy, ebma_const = ebma_const)
        w <- as.numeric(t(W))
        names(w) <- paste(rep(rownames(W), each = ncol(W)), colnames(W), sep = "__")
        attr(w, "ess") <- attr(W, "ess")
        c(w, ess = attr(W, "ess"))
      },
      score_fun = function(w, test) {
        ess_val <- w[["ess"]]
        w <- w[names(w) != "ess"]
        W <- matrix(w, nrow = length(methods_expanding), byrow = TRUE,
                    dimnames = list(methods_expanding, models))
        sc <- us_score_year(P, W, test, models)
        sc$ess <- ess_val
        sc
      },
      min_train = US_MIN_CALIB
    )
    stopifnot(identical(sort(unique(ew$unit)), sort(P$eval_years)))
    sc <- ew |>
      dplyr::transmute(design = "expanding", year, method, lpd, pred_mean, observed)
    scores[[length(scores) + 1L]] <- sc
    wcols <- grep("^w_", names(ew), value = TRUE)
    wl <- ew |>
      dplyr::distinct(unit, n_train, ess, dplyr::across(dplyr::all_of(wcols))) |>
      tidyr::pivot_longer(dplyr::all_of(wcols), names_to = "key", values_to = "weight") |>
      dplyr::filter(key != "w_ess") |>
      dplyr::mutate(key = sub("^w_", "", key),
                    method = sub("__.*$", "", key), model = sub("^.*__", "", key))
    weights[[length(weights) + 1L]] <- wl |>
      dplyr::transmute(design = "expanding", year = as.integer(unit), n_calib = n_train,
                       method, model, weight)
    ess[[length(ess) + 1L]] <- ew |>
      dplyr::distinct(unit, ess) |>
      dplyr::transmute(design = "expanding", year = as.integer(unit), ess)
  }
  scores <- dplyr::bind_rows(scores) |> dplyr::relocate(design)
  list(
    scores  = scores,
    weights = dplyr::bind_rows(weights),
    ess     = dplyr::bind_rows(ess),
    summary = us_summarise_scores(scores)
  )
}

us_summarise_scores <- function(scores) {
  scores |>
    dplyr::group_by(design, method) |>
    dplyr::summarise(
      n_years  = dplyr::n(),
      elpd_lfo = sum(lpd),
      rmse     = sqrt(mean((pred_mean - observed)^2)),
      .groups  = "drop"
    )
}

#' Individual-model RMSE / elpd on the eval years (same for both designs).
us_individual_eval <- function(P, models = P$models) {
  ey <- as.character(P$eval_years)
  tibble::tibble(
    model    = models,
    n_years  = length(ey),
    elpd_lfo = colSums(P$lpd[ey, models, drop = FALSE]),
    rmse     = sqrt(colMeans((P$mean[ey, models, drop = FALSE] - P$obs[ey])^2))
  )
}
