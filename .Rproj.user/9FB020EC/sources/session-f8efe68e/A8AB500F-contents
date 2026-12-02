print.spider <- function(x, ...) {
  mt <- x$meta
  cat("SPIDER model search\n")
  cat(sprintf("  family = %s, criterion = %s, q = %g, m = %d, p_max = %d\n",
              mt$family, mt$criterion_label, mt$q, mt$m, mt$p_max))
  cat(sprintf("  screening pool (%d): %s\n", length(x$id_screening),
              paste(mt$predictor_names[x$id_screening], collapse = ", ")))
  cat(sprintf("  completed depth: %d (%s)\n", mt$completed_depth, mt$stop_reason))
  for (d in seq_len(mt$completed_depth)) {
    best <- x$selected_group[[d]][which.min(x$criteria[[d]][x$selected_group[[d]]])]
    cat(sprintf("  d = %d: %4d distinct, %4d evaluated, %4d retained; best = {%s} %.2f\n",
                d, mt$n_candidates[d], nrow(x$group[[d]]),
                length(x$selected_group[[d]]),
                paste(mt$predictor_names[x$group[[d]][best, ]], collapse = ", "),
                x$criteria[[d]][best]))
  }
  if (nrow(mt$warnings) > 0L) {
    cat(sprintf("  %d candidate fit(s) produced warnings or errors; see $meta$warnings\n",
                nrow(mt$warnings)))
  }
  invisible(x)
}
