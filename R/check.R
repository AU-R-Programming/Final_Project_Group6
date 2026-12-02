check_spider <- function(x) {
  tol <- x$meta$tolerance
  ok  <- TRUE
  fail <- function(d, msg) {
    message(sprintf("  d = %d: %s", d, msg)); ok <<- FALSE
  }

  for (d in seq_len(x$meta$completed_depth)) {
    G <- x$group[[d]]; cr <- x$criteria[[d]]; sel <- x$selected_group[[d]]
    if (!is.integer(G))                      fail(d, "group is not integer")
    if (ncol(G) != d)                        fail(d, "1: wrong number of columns")
    if (length(cr) != nrow(G))               fail(d, "2: criteria not aligned")
    if (d > 1 && any(apply(G, 1, function(r) any(diff(r) <= 0))))
      fail(d, "3: a row is not strictly increasing")
    if (anyDuplicated(G) > 0)                fail(d, "4: duplicate subsets")
    if (any(sel < 1 | sel > nrow(G)))        fail(d, "5: selected index out of range")
    if (length(sel) && any(cr[sel] > x$thresholds[d] + tol))
      fail(d, "6: selected score above threshold")
    if (d > 1) {
      parents <- x$group[[d - 1]][x$selected_group[[d - 1]], , drop = FALSE]
      pkeys   <- apply(parents, 1, paste, collapse = ",")
      has_parent <- apply(G, 1, function(r) {
        any(vapply(seq_along(r), function(k) paste(r[-k], collapse = ","),
                   character(1)) %in% pkeys)
      })
      if (!all(has_parent))                  fail(d, "7: a model has no retained parent")
    }
  }
  if (ok) message("All invariants hold for ", x$meta$completed_depth,
                  " completed dimension(s).")
  invisible(ok)
}
