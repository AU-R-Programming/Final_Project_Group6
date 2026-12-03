# =============================================================================
# SPIDER: baseline algorithm
# Dimension-by-dimension model search, following the SPIDER Algorithm
# Specification (Sections 1-6). Base R only; no package dependencies.
# =============================================================================


# -----------------------------------------------------------------------------
# SECTION 1. Input validation
# -----------------------------------------------------------------------------
encode_predictors <- function(X) {
  # Matrices hold one type only; turn non-numeric ones into data frames so
  # every column goes through the same per-column rules below.
  if (is.matrix(X) && !is.numeric(X)) {
    X <- as.data.frame(X, stringsAsFactors = FALSE)
  }
  if (is.matrix(X)) X <- as.data.frame(X)
  if (!is.data.frame(X) || ncol(X) < 1L) {
    stop("`X` must be a matrix or data frame with at least one column.",
         call. = FALSE)
  }

  # Unnamed predictors get names X1..Xp (positions remain the identifiers)
  nm <- names(X)
  if (is.null(nm) || any(is.na(nm) | nm == "")) {
    names(X) <- paste0("X", seq_len(ncol(X)))
  }

  type <- vapply(X, function(col) {
    if (is.logical(col))                         "logical"
    else if (is.character(col) || is.factor(col)) "categorical"
    else if (is.numeric(col))                    "numeric"
    else                                         "unsupported"
  }, character(1))

  if (any(type == "unsupported")) {
    stop("Unsupported column type(s) in `X`: ",
         paste(names(X)[type == "unsupported"], collapse = ", "),
         ". Columns must be numeric, logical, character or factor.",
         call. = FALSE)
  }

  # Logical: FALSE -> 0, TRUE -> 1 (NA stays NA for the missing-value policy)
  logical_cols <- names(X)[type == "logical"]
  for (j in logical_cols) X[[j]] <- as.numeric(X[[j]])
  if (length(logical_cols) > 0L) {
    message("Converted logical column(s) to 0/1 (FALSE = 0, TRUE = 1): ",
            paste(logical_cols, collapse = ", "))
  }

  # Character / factor: factor -> integer codes; keep the code-to-value key
  categorical_cols <- names(X)[type == "categorical"]
  encodings <- list()
  for (j in categorical_cols) {
    f <- if (is.factor(X[[j]])) droplevels(X[[j]]) else factor(X[[j]])
    encodings[[j]] <- data.frame(code = seq_along(levels(f)),
                                 value = levels(f),
                                 stringsAsFactors = FALSE)
    X[[j]] <- as.numeric(f)               # NA stays NA
  }
  if (length(categorical_cols) > 0L) {
    message("Encoded character/factor column(s) as integer codes: ",
            paste(categorical_cols, collapse = ", "),
            ". See $meta$encodings for the code-to-value key.")
  }

  conversions <- data.frame(predictor = names(X), original_type = type,
                            row.names = NULL, stringsAsFactors = FALSE)

  X <- as.matrix(X)
  storage.mode(X) <- "double"
  list(X = X, encodings = encodings, conversions = conversions)
}

validate_spider_inputs <- function(y, X, p_max, q, m, family, criterion,
                                   na_action) {
  # X: numeric, logical, character and factor columns are all accepted
  enc <- encode_predictors(X)
  X <- enc$X
  p <- ncol(X)

  # y: one value per row of X
  if (is.factor(y)) y <- as.integer(y == levels(y)[2])
  if (is.logical(y)) y <- as.integer(y)
  if (!is.numeric(y) || !is.null(dim(y)) && NCOL(y) != 1L) {
    stop("`y` must be a numeric vector.", call. = FALSE)
  }
  y <- as.vector(y)
  if (length(y) != nrow(X)) {
    stop(sprintf("`y` has length %d but `X` has %d rows.",
                 length(y), nrow(X)), call. = FALSE)
  }

  # Missing-value policy: "fail" (default) or "complete_cases"
  incomplete <- is.na(y) | rowSums(is.na(X)) > 0
  n_dropped <- 0L
  if (any(incomplete)) {
    if (na_action == "fail") {
      stop(sprintf(paste0("%d row(s) contain missing values. Remove them ",
                          "or set na_action = \"complete_cases\"."),
                   sum(incomplete)), call. = FALSE)
    }
    n_dropped <- sum(incomplete)
    y <- y[!incomplete]
    X <- X[!incomplete, , drop = FALSE]
  }
  if (nrow(X) < 2L) stop("Fewer than 2 complete rows remain.", call. = FALSE)
  if (any(!is.finite(X)) || any(!is.finite(y))) {
    stop("`y` and `X` must not contain Inf or NaN.", call. = FALSE)
  }
  if (family == "binomial" && !all(y %in% c(0, 1))) {
    stop("For family = \"binomial\", `y` must be coded 0/1.", call. = FALSE)
  }

  # Tuning parameters
  is_whole <- function(x) {
    is.numeric(x) && length(x) == 1L && is.finite(x) && x == round(x)
  }
  if (!is_whole(p_max) || p_max < 1 || p_max > p) {
    stop(sprintf("`p_max` must be a whole number from 1 to p = %d.", p),
         call. = FALSE)
  }
  if (!is.numeric(q) || length(q) != 1L || !is.finite(q) || q <= 0 || q > 1) {
    stop("`q` must be a single number with 0 < q <= 1.", call. = FALSE)
  }
  if (!is_whole(m) || m < 1) {
    stop("`m` must be a positive whole number.", call. = FALSE)
  }
  if (!is.function(criterion)) {
    stop("`criterion` must be a function of a fitted model.", call. = FALSE)
  }

  list(y = y, X = X, n = nrow(X), p = p, p_max = as.integer(p_max),
       q = q, m = as.integer(m), n_dropped = n_dropped,
       encodings = enc$encodings, conversions = enc$conversions)
}


# -----------------------------------------------------------------------------
# SECTION 2. Fit and score one model; score a whole candidate matrix
# -----------------------------------------------------------------------------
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


# -----------------------------------------------------------------------------
# SECTION 3. Threshold and retention
# -----------------------------------------------------------------------------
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


# -----------------------------------------------------------------------------
# SECTION 4. Grow children, canonicalize, deduplicate
# -----------------------------------------------------------------------------
grow_children <- function(parents, id_screening) {
  d_new <- ncol(parents) + 1L

  pieces <- lapply(seq_len(nrow(parents)), function(i) {
    parent  <- parents[i, ]
    addable <- setdiff(id_screening, parent)
    if (length(addable) == 0L) return(NULL)
    cbind(matrix(parent, nrow = length(addable), ncol = length(parent),
                 byrow = TRUE),
          addable)
  })
  pieces <- pieces[!vapply(pieces, is.null, logical(1))]
  if (length(pieces) == 0L) {
    return(matrix(integer(0), nrow = 0, ncol = d_new))
  }

  children <- do.call(rbind, pieces)
  children <- t(apply(children, 1, sort))           # canonical: sort each row
  children <- unique(children)                      # remove duplicate subsets
  children <- children[do.call(order, as.data.frame(children)), , drop = FALSE]
  storage.mode(children) <- "integer"
  dimnames(children) <- NULL
  children
}


# -----------------------------------------------------------------------------
# SECTION 5. Cap at m candidates
# -----------------------------------------------------------------------------
cap_candidates <- function(children, m) {
  if (nrow(children) <= m) return(children)
  keep <- sort(sample.int(nrow(children), size = m, replace = FALSE))
  children[keep, , drop = FALSE]
}


# -----------------------------------------------------------------------------
# SECTION 6. Main function
# -----------------------------------------------------------------------------
spider <- function(y, X, p_max, q = 0.5, m = 100,
                   family = c("gaussian", "binomial"),
                   criterion = stats::AIC, criterion_label = NULL,
                   seed = NULL, quantile_type = 1L,
                   na_action = c("fail", "complete_cases"),
                   tol = sqrt(.Machine$double.eps)) {
  call      <- match.call()
  family    <- match.arg(family)
  na_action <- match.arg(na_action)
  if (is.null(criterion_label)) {
    criterion_label <- paste(deparse(substitute(criterion)), collapse = "")
  }

  v <- validate_spider_inputs(y, X, p_max, q, m, family, criterion, na_action)
  y <- v$y; X <- v$X; p <- v$p; p_max <- v$p_max; q <- v$q; m <- v$m

  # Seed rule: set the seed once at the start; restore the caller's RNG after
  if (!is.null(seed)) {
    old_seed <- if (exists(".Random.seed", envir = globalenv())) {
      get(".Random.seed", envir = globalenv())
    } else NULL
    on.exit({
      if (is.null(old_seed)) {
        rm(".Random.seed", envir = globalenv())
      } else {
        assign(".Random.seed", old_seed, envir = globalenv())
      }
    }, add = TRUE)
    set.seed(seed)
  }

  group          <- vector("list", p_max)
  criteria       <- vector("list", p_max)
  selected_group <- vector("list", p_max)
  thresholds     <- rep(NA_real_, p_max)
  n_candidates   <- rep(NA_integer_, p_max)
  fit_log        <- data.frame(dimension = integer(0), row = integer(0),
                               subset = character(0), message = character(0),
                               stringsAsFactors = FALSE)
  stop_reason    <- "reached p_max"
  completed      <- 0L

  # ---- Dimension 1: screening ----------------------------------------------
  G1 <- matrix(seq_len(p), nrow = p, ncol = 1)
  s1 <- score_group(G1, 1L, y, X, family, criterion)
  r1 <- retain_models(s1$scores, q, quantile_type, tol)

  group[[1]]          <- G1
  criteria[[1]]       <- s1$scores
  selected_group[[1]] <- r1$selected
  thresholds[1]       <- r1$threshold
  n_candidates[1]     <- p
  fit_log             <- rbind(fit_log, s1$log)
  id_screening        <- sort(G1[r1$selected, 1])
  completed           <- 1L

  if (length(r1$selected) == 0L) stop_reason <- "no singleton had a finite score"

  # ---- Dimensions 2..p_max -------------------------------------------------
  if (p_max >= 2L && completed == 1L && length(r1$selected) > 0L) {
    for (d in 2:p_max) {
      parents  <- group[[d - 1]][selected_group[[d - 1]], , drop = FALSE]
      children <- grow_children(parents, id_screening)

      if (nrow(children) == 0L) {
        stop_reason <- sprintf("no eligible child models at dimension %d", d)
        break
      }
      n_candidates[d] <- nrow(children)
      Gd <- cap_candidates(children, m)

      sd <- score_group(Gd, d, y, X, family, criterion)
      rd <- retain_models(sd$scores, q, quantile_type, tol)

      group[[d]]          <- Gd
      criteria[[d]]       <- sd$scores
      selected_group[[d]] <- rd$selected
      thresholds[d]       <- rd$threshold
      fit_log             <- rbind(fit_log, sd$log)
      completed           <- d

      if (length(rd$selected) == 0L) {
        stop_reason <- sprintf("no model retained at dimension %d", d)
        break
      }
    }
  }

  # ---- Assemble the "spider" object ----------------------------------------
  structure(
    list(
      group          = group,
      criteria       = criteria,
      selected_group = selected_group,
      id_screening   = as.integer(id_screening),
      thresholds     = thresholds,
      model_weights  = NULL,
      meta = list(
        call            = call,
        n               = v$n,
        p               = p,
        predictor_names = colnames(X),
        p_max           = p_max,
        q               = q,
        m               = m,
        family          = family,
        criterion_label = criterion_label,
        quantile_type   = quantile_type,
        tolerance       = tol,
        seed            = seed,
        seed_rule       = paste("set.seed(seed) once before the search;",
                                "sample.int() without replacement whenever",
                                "N_d > m; caller's RNG state restored on exit"),
        na_action       = na_action,
        n_dropped       = v$n_dropped,
        encodings       = v$encodings,
        conversions     = v$conversions,
        n_candidates    = n_candidates,
        completed_depth = completed,
        stop_reason     = stop_reason,
        warnings        = fit_log
      )
    ),
    class = "spider"
  )
}


# -----------------------------------------------------------------------------
# SECTION 7. Print method
# -----------------------------------------------------------------------------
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


# -----------------------------------------------------------------------------
# SECTION 8. Invariant checker (Specification Section 6)
# -----------------------------------------------------------------------------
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
