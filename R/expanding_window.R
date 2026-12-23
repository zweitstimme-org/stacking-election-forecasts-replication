# Generic expanding-window evaluation of a combination scheme.
#
# For each scored unit (election) e, the combiner is fit ONLY on units before e
# (at least `min_train` of them) and then applied to e. Units are assumed to be
# sorted in time. This makes the weights out of sample, just like the
# component LFO forecasts.

#' @param units      vector of unit ids (e.g. election years), sorted in time.
#' @param fit_fun    function(train_units) -> named weight vector (sums to 1).
#' @param score_fun  function(weights, test_unit) -> named list / one-row
#'                   data.frame of scores (e.g. lpd, error).
#' @param min_train  minimum number of earlier units used to fit the weights.
#' @return data.frame: one row per scored unit with scores and weights (w_*).
expanding_window <- function(units, fit_fun, score_fun, min_train = 4L) {
  units <- sort(units)
  out <- list()
  for (i in seq_along(units)) {
    if (i - 1L < min_train) next
    train <- units[seq_len(i - 1L)]
    w <- fit_fun(train)
    sc <- as.data.frame(score_fun(w, units[i]))
    wdf <- as.data.frame(as.list(stats::setNames(w, paste0("w_", names(w)))))
    out[[length(out) + 1L]] <- cbind(unit = units[i], n_train = length(train), sc, wdf)
  }
  do.call(rbind, out)
}
