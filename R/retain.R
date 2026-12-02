retain_models <- function(scores, q, quantile_type, tol) {
  finite <- scores[is.finite(scores)]
  if (length(finite) == 0L) {
    return(list(threshold = NA_real_, selected = integer(0)))
  }
  threshold <- stats::quantile(finite, probs = q, type = quantile_type,
                               names = FALSE)
  selected <- which(is.finite(scores) & scores <= threshold + tol)
  list(threshold = threshold, selected = selected)
}
