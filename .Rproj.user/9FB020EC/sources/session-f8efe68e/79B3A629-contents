score_subset <- function(S, y, X, family, criterion) {
  fam <- switch(family, gaussian = stats::gaussian(),
                binomial = stats::binomial())
  issue <- NA_character_

  fit <- withCallingHandlers(
    tryCatch(stats::glm(y ~ X[, S, drop = FALSE], family = fam),
             error = function(e) {
               issue <<- paste("fit error:", conditionMessage(e))
               NULL
             }),
    warning = function(w) {
      issue <<- paste("fit warning:", conditionMessage(w))
      invokeRestart("muffleWarning")
    })

  if (is.null(fit)) return(list(score = NA_real_, issue = issue))
  if (anyNA(stats::coef(fit))) {
    return(list(score = NA_real_, issue = "rank-deficient fit"))
  }

  score <- tryCatch(criterion(fit), error = function(e) {
    issue <<- paste("criterion error:", conditionMessage(e))
    NA_real_
  })
  if (!is.numeric(score) || length(score) != 1L || !is.finite(score)) {
    if (is.na(issue)) issue <- "nonfinite or non-scalar criterion value"
    return(list(score = NA_real_, issue = issue))
  }
  list(score = as.numeric(score), issue = issue)
}

score_group <- function(G, d, y, X, family, criterion) {
  res <- lapply(seq_len(nrow(G)), function(r) {
    score_subset(G[r, ], y, X, family, criterion)
  })
  scores <- vapply(res, function(z) z$score, numeric(1))
  issues <- vapply(res, function(z) z$issue, character(1))
  bad <- which(!is.na(issues))
  log <- data.frame(dimension = rep(d, length(bad)), row = bad,
                    subset = vapply(bad, function(r) paste(G[r, ], collapse = ","),
                                    character(1)),
                    message = issues[bad], stringsAsFactors = FALSE)
  list(scores = scores, log = log)
}
