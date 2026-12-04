# =============================================================================
# SPIDER: baseline algorithm
# Dimension-by-dimension model search, following the SPIDER Algorithm
# Specification (Sections 1-6). Base R only; no package dependencies.
# =============================================================================


# -----------------------------------------------------------------------------
# SECTION 1. Input validation and predictor encoding
# -----------------------------------------------------------------------------

#' Classify and convert the columns of X
#'
#' Step 1a of validation, run before the missing-value policy. Numeric columns
#' are kept; logical columns become 0/1; character columns become numeric if
#' every value is a number, otherwise a factor; factors are kept for
#' `model.matrix()`; any other type is removed and recorded.
#'
#' @param X A data frame or matrix of predictors.
#' @return A list: `X` (data frame of numeric and factor columns), `type`
#'   (original type of each kept column), `original_position` (each kept
#'   column's position in the input) and `removed` (data frame of removed
#'   columns and why).
#' @keywords internal
#' @noRd
classify_predictors <- function(X) {
  if (is.matrix(X)) {
    X <- as.data.frame(X, stringsAsFactors = FALSE)
  }
  if (!is.data.frame(X) || ncol(X) < 1L) {
    stop("`X` must be a matrix or data frame with at least one column.",
         call. = FALSE)
  }

  # Unnamed predictors get names X1..Xp (positions remain the identifiers)
  nm <- names(X)
  if (is.null(nm) || any(is.na(nm) | nm == "")) {
    names(X) <- paste0("X", seq_len(ncol(X)))
  }
  if (anyDuplicated(names(X))) {
    stop("Column names of `X` must be unique.", call. = FALSE)
  }

  original_position <- seq_len(ncol(X))
  type <- character(ncol(X))
  na_strings <- c("", "NA", "NaN", "N/A", "na", "n/a", "NULL", "null", ".")

  for (j in seq_len(ncol(X))) {
    col <- X[[j]]
    if (is.logical(col)) {
      X[[j]] <- as.numeric(col)                          # FALSE = 0, TRUE = 1
      type[j] <- "logical"
    } else if (is.factor(col)) {
      type[j] <- "categorical"
    } else if (is.character(col)) {
      vals <- trimws(col)
      vals[vals %in% na_strings] <- NA
      num <- suppressWarnings(as.numeric(vals))
      if (!any(!is.na(vals) & is.na(num))) {
        X[[j]] <- num                                    # numbers stored as text
        type[j] <- "numeric (stored as text)"
      } else {
        X[[j]] <- factor(vals)                           # genuine categories
        type[j] <- "categorical"
      }
    } else if (is.numeric(col)) {
      type[j] <- "numeric"
    } else {
      type[j] <- paste0("unsupported (", class(col)[1], ")")
    }
  }

  unsupported <- startsWith(type, "unsupported")
  removed <- data.frame(predictor = names(X)[unsupported],
                        original_position = original_position[unsupported],
                        reason = type[unsupported],
                        stringsAsFactors = FALSE)
  X <- X[, !unsupported, drop = FALSE]

  if (any(type == "logical")) {
    message("Converted logical column(s) to 0/1 (FALSE = 0, TRUE = 1): ",
            paste(names(X)[type[!unsupported] == "logical"], collapse = ", "))
  }
  if (any(type == "numeric (stored as text)")) {
    message("Converted numbers stored as text to numeric: ",
            paste(names(X)[type[!unsupported] == "numeric (stored as text)"],
                  collapse = ", "))
  }

  list(X = X, type = type[!unsupported],
       original_position = original_position[!unsupported],
       removed = removed)
}

#' Build the numeric design matrix
#'
#' Step 1b of validation, run after the missing-value policy. Each original
#' variable is one SPIDER predictor. A factor with k levels becomes k - 1
#' treatment-coded dummy columns (via `model.matrix()`) that always enter a
#' model together. Single-level factors are removed.
#'
#' @param X Data frame returned by `classify_predictors()`, rows already
#'   filtered for missing values.
#' @param type,original_position,removed Matching components from
#'   `classify_predictors()`.
#' @return A list: `X` (numeric design matrix, no intercept), `var_cols`
#'   (list mapping each predictor to its design-matrix columns), `encodings`
#'   (level-to-column key for each categorical predictor), `variable_info`
#'   and `removed`.
#' @keywords internal
#' @noRd
build_design <- function(X, type, original_position, removed) {
  is_cat <- vapply(X, is.factor, logical(1))

  # Levels can disappear after rows with NA are dropped
  for (j in which(is_cat)) X[[j]] <- droplevels(X[[j]])

  # A single-level factor carries no information (and model.matrix rejects it)
  n_lev <- vapply(X, function(col) if (is.factor(col)) nlevels(col) else NA_integer_,
                  integer(1))
  single <- is_cat & n_lev < 2L
  if (any(single)) {
    removed <- rbind(removed, data.frame(
      predictor = names(X)[single], original_position = original_position[single],
      reason = "categorical with fewer than 2 levels", stringsAsFactors = FALSE))
    X <- X[, !single, drop = FALSE]
    type <- type[!single]; original_position <- original_position[!single]
    is_cat <- is_cat[!single]
  }
  if (nrow(removed) > 0L) {
    message("Removed ", nrow(removed), " column(s) from `X`: ",
            paste(sprintf("%s (%s)", removed$predictor, removed$reason),
                  collapse = ", "), ". See $meta$removed_predictors.")
  }
  if (ncol(X) == 0L) {
    stop("`X` has no usable predictor columns.", call. = FALSE)
  }

  # Treatment (dummy) coding; drop the intercept because glm() adds its own
  mm <- stats::model.matrix(~ ., data = X)
  assign <- attr(mm, "assign")
  keep <- assign != 0L
  mm <- mm[, keep, drop = FALSE]
  assign <- assign[keep]
  colnames(mm) <- gsub("`", "", colnames(mm))
  attributes(mm)[c("assign", "contrasts")] <- NULL
  rownames(mm) <- NULL

  # var_cols[[k]] = design-matrix columns belonging to predictor k
  var_cols <- lapply(seq_len(ncol(X)), function(k) which(assign == k))
  names(var_cols) <- names(X)

  # Code-to-level key for every categorical predictor
  encodings <- lapply(names(X)[is_cat], function(v) {
    lev <- levels(X[[v]])
    data.frame(level = lev,
               column = c("(reference)", colnames(mm)[var_cols[[v]]]),
               stringsAsFactors = FALSE)
  })
  names(encodings) <- names(X)[is_cat]
  if (length(encodings) > 0L) {
    message("Dummy-coded categorical predictor(s): ",
            paste(sprintf("%s (%d levels, reference = \"%s\")", names(encodings),
                          vapply(encodings, nrow, integer(1)),
                          vapply(encodings, function(e) e$level[1], character(1))),
                  collapse = ", "),
            ". See $meta$encodings.")
  }

  variable_info <- data.frame(
    predictor = names(X), original_position = original_position, type = type,
    n_columns = lengths(var_cols), row.names = NULL, stringsAsFactors = FALSE)

  list(X = mm, var_cols = var_cols, encodings = encodings,
       variable_info = variable_info, removed = removed)
}

#' Validate and prepare SPIDER inputs
#'
#' Checks every argument of [spider()], applies the missing-value policy and
#' encodes the predictors. Called once at the start of [spider()].
#'
#' @inheritParams spider
#' @return A list with the cleaned `y`, the design matrix `X`, `var_cols`,
#'   `n`, `p` (number of predictors), the checked tuning parameters and the
#'   encoding records stored later in `meta`.
#' @keywords internal
#' @noRd
validate_spider_inputs <- function(y, X, p_max, q, m, family, criterion,
                                   na_action) {
  cls <- classify_predictors(X)
  Xdf <- cls$X

  # y: one value per row of X
  if (is.factor(y)) y <- as.integer(y == levels(y)[2])
  if (is.logical(y)) y <- as.integer(y)
  if (!is.numeric(y) || !is.null(dim(y)) && NCOL(y) != 1L) {
    stop("`y` must be a numeric vector.", call. = FALSE)
  }
  y <- as.vector(y)
  if (length(y) != nrow(Xdf)) {
    stop(sprintf("`y` has length %d but `X` has %d rows.",
                 length(y), nrow(Xdf)), call. = FALSE)
  }

  # Missing-value policy: applied BEFORE model.matrix(), which would otherwise
  # drop incomplete rows silently and misalign y and X
  incomplete <- is.na(y) | (if (ncol(Xdf)) rowSums(is.na(Xdf)) > 0 else FALSE)
  n_dropped <- 0L
  if (any(incomplete)) {
    if (na_action == "fail") {
      stop(sprintf(paste0("%d row(s) contain missing values. Remove them ",
                          "or set na_action = \"complete_cases\"."),
                   sum(incomplete)), call. = FALSE)
    }
    n_dropped <- sum(incomplete)
    y <- y[!incomplete]
    Xdf <- Xdf[!incomplete, , drop = FALSE]
  }
  if (length(y) < 2L) stop("Fewer than 2 complete rows remain.", call. = FALSE)

  des <- build_design(Xdf, cls$type, cls$original_position, cls$removed)
  X <- des$X
  p <- length(des$var_cols)                     # number of PREDICTORS (variables)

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

  list(y = y, X = X, var_cols = des$var_cols, n = length(y), p = p,
       p_max = as.integer(p_max), q = q, m = as.integer(m),
       n_dropped = n_dropped, encodings = des$encodings,
       variable_info = des$variable_info, removed_predictors = des$removed)
}


# -----------------------------------------------------------------------------
# SECTION 2. Fit and score one model; score a whole candidate matrix
# -----------------------------------------------------------------------------
#' Fit and score one candidate model
#'
#' Fits `y` on the design-matrix columns of the predictors in `S` and applies
#' `criterion`. Never throws: a fit error, a warning, a rank-deficient fit or
#' a nonfinite score returns `NA` with a message, so one bad candidate cannot
#' stop the search.
#'
#' @param S Integer vector of predictor positions (one model).
#' @param y Numeric response.
#' @param X Numeric design matrix.
#' @param var_cols List mapping each predictor to its columns of `X`; a
#'   factor's dummy columns always enter together.
#' @param family `"gaussian"` or `"binomial"`.
#' @param criterion Function of a fitted model returning one number.
#' @return A list: `score` (numeric or `NA`) and `issue` (character or `NA`).
#' @keywords internal
#' @noRd
score_subset <- function(S, y, X, var_cols, family, criterion) {
  fam <- switch(family, gaussian = stats::gaussian(),
                binomial = stats::binomial())
  cols <- unlist(var_cols[S], use.names = FALSE)
  issue <- NA_character_

  fit <- withCallingHandlers(
    tryCatch(stats::glm(y ~ X[, cols, drop = FALSE], family = fam),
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

#' Score every model in a candidate matrix
#'
#' @param G Integer matrix, one model (sorted predictor positions) per row.
#' @param d Dimension of the models in `G`, recorded in the log.
#' @inheritParams score_subset
#' @return A list: `scores` (aligned with the rows of `G`) and `log` (data
#'   frame of models whose fit or score produced a problem).
#' @keywords internal
#' @noRd
score_group <- function(G, d, y, X, var_cols, family, criterion) {
  res <- lapply(seq_len(nrow(G)), function(r) {
    score_subset(G[r, ], y, X, var_cols, family, criterion)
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
#' Compute a dimension's threshold and retained rows
#'
#' The threshold is the empirical q-quantile of the finite scores; rows at or
#' below it (within `tol`) are retained. `NA` scores are never retained.
#'
#' @param scores Numeric vector of criterion values for one dimension.
#' @param q Retention fraction.
#' @param quantile_type Passed to `stats::quantile()` as `type`.
#' @param tol Numerical tolerance for the comparison with the threshold.
#' @return A list: `threshold` and `selected` (row indices).
#' @keywords internal
#' @noRd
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
#' Grow candidate models one predictor larger
#'
#' Adds each screened predictor not already in a parent to that parent, sorts
#' each new model, removes duplicate models and orders the result
#' lexicographically, so the candidate list is canonical before sampling.
#'
#' @param parents Integer matrix of retained models at dimension d - 1.
#' @param id_screening Integer vector of screened predictor positions.
#' @return Integer matrix of distinct children with d columns (0 rows if no
#'   child is possible).
#' @keywords internal
#' @noRd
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
#' Cap the number of candidates at m
#'
#' Returns all rows when there are at most `m`; otherwise a sample of `m`
#' rows drawn without replacement, kept in their canonical order.
#'
#' @param children Integer matrix of distinct candidate models.
#' @param m Maximum number of candidates to evaluate.
#' @return Integer matrix with at most `m` rows.
#' @keywords internal
#' @noRd
cap_candidates <- function(children, m) {
  if (nrow(children) <= m) return(children)
  keep <- sort(sample.int(nrow(children), size = m, replace = FALSE))
  children[keep, , drop = FALSE]
}


# -----------------------------------------------------------------------------
# SECTION 6. Main function
# -----------------------------------------------------------------------------
#' SPIDER dimension-by-dimension model search
#'
#' Searches predictor subsets one dimension at a time. Every single-predictor
#' model is scored and the best fraction `q` are kept; their predictors form
#' the screening pool. At each later dimension, every retained model is grown
#' by one screened predictor, duplicate models are removed, at most `m`
#' candidates are scored, and the best fraction `q` are retained to grow the
#' next dimension.
#'
#' @param y Response vector. For `family = "binomial"`, coded 0/1 (a logical
#'   or two-level factor is converted).
#' @param X Data frame or matrix of predictors, one row per observation.
#'   Numeric columns are used as they are; logical columns become 0/1;
#'   character and factor columns are dummy-coded, with all of a variable's
#'   dummies entering and leaving a model together; other column types are
#'   removed with a message. Pass a data frame rather than `as.matrix()` of
#'   one, which would turn every column into text.
#' @param p_max Largest model dimension to search, between 1 and the number
#'   of usable predictors.
#' @param q Retention fraction, `0 < q <= 1`: the share of models kept at each
#'   dimension, and of predictors kept at screening.
#' @param m Maximum number of distinct candidate models scored at each
#'   dimension from 2 onward. When there are more, `m` are sampled.
#' @param family `"gaussian"` (default) or `"binomial"`.
#' @param criterion Function of a fitted `glm` returning one number, smaller
#'   is better. Defaults to [stats::AIC()]; [stats::BIC()] or a custom
#'   function also work.
#' @param criterion_label Text label for the criterion in printed output.
#'   Defaults to the expression passed as `criterion`.
#' @param seed Optional integer seed. When given, sampling is reproducible and
#'   the caller's random-number state is restored afterwards.
#' @param quantile_type Quantile algorithm for the retention threshold, passed
#'   to [stats::quantile()] as `type`. The default, 1, makes the threshold an
#'   observed score.
#' @param na_action `"fail"` (default) stops if any row has a missing value;
#'   `"complete_cases"` drops those rows and records how many.
#' @param tol Numerical tolerance when comparing a score with its threshold.
#'
#' @return An object of class `"spider"`, a list with:
#' \describe{
#'   \item{group}{List of length `p_max`; `group[[d]]` is an integer matrix
#'     of the models evaluated at dimension d, one model per row.}
#'   \item{criteria}{List of length `p_max`; `criteria[[d]]` holds the score
#'     of each row of `group[[d]]` (`NA` if the fit failed).}
#'   \item{selected_group}{List of length `p_max`; row indices of the models
#'     retained at each dimension.}
#'   \item{id_screening}{Positions of the predictors kept at screening.}
#'   \item{thresholds}{Retention threshold at each dimension.}
#'   \item{model_weights}{`NULL` (reserved for the weighted variant).}
#'   \item{meta}{Inputs, settings, encoding records, the seed rule, the
#'     completed depth, the stopping reason and a log of failed fits.}
#' }
#' Dimensions not reached are `NULL` in the lists.
#'
#' @seealso [extract_models()], [summary.spider()], [plot.spider()],
#'   [check_spider()]
#' @examples
#' fit <- spider(mtcars$mpg, mtcars[, -1], p_max = 3, q = 0.5, m = 20, seed = 1)
#' fit
#' summary(fit)
#'
#' # A factor predictor enters as one variable with grouped dummies
#' X <- mtcars[, c("wt", "hp", "cyl")]
#' X$cyl <- factor(X$cyl)
#' spider(mtcars$mpg, X, p_max = 2, q = 0.7)
#' @export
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
  y <- v$y; X <- v$X; var_cols <- v$var_cols
  p <- v$p; p_max <- v$p_max; q <- v$q; m <- v$m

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
  s1 <- score_group(G1, 1L, y, X, var_cols, family, criterion)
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

      sd <- score_group(Gd, d, y, X, var_cols, family, criterion)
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
        predictor_names = names(var_cols),
        design_columns  = colnames(X),
        var_cols        = var_cols,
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
        variable_info   = v$variable_info,
        encodings       = v$encodings,
        removed_predictors = v$removed_predictors,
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
#' Print a SPIDER search
#'
#' Shows the settings, the screening pool, the completed depth and, for each
#' dimension, the number of distinct, evaluated and retained models and the
#' best model.
#'
#' @param x A `"spider"` object from [spider()].
#' @param ... Unused.
#' @return `x`, invisibly.
#' @export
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
#' Check the structural invariants of a SPIDER result
#'
#' Tests, for every completed dimension: integer model matrices with the
#' right number of columns; scores aligned with models; strictly increasing
#' rows; no duplicate models; valid retained indices; retained scores at or
#' below the threshold; and a retained parent for every model beyond
#' dimension 1. Reproducibility with a fixed seed needs two runs and is not
#' checked here.
#'
#' @param x A `"spider"` object from [spider()].
#' @return `TRUE` if every invariant holds, `FALSE` otherwise (invisibly).
#'   Each failure is reported with [message()].
#' @examples
#' fit <- spider(mtcars$mpg, mtcars[, -1], p_max = 3, seed = 1)
#' check_spider(fit)
#' @export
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


# -----------------------------------------------------------------------------
# SECTION 9. extract_models(): one tidy row per evaluated model
# -----------------------------------------------------------------------------
#' Extract every evaluated model as a tidy table
#'
#' @param x A `"spider"` object.
#' @param selected_only If `TRUE`, return only the models retained at their
#'   dimension.
#' @return A data frame with one row per model: `dimension`, `row` (its row in
#'   `x$group[[dimension]]`), `key` (canonical model key: sorted predictor
#'   positions joined by "-"), `predictors` (names joined by " + "),
#'   `predictor_set` (list column of integer positions), `criterion`,
#'   `selected`, `rank` (within its dimension, 1 = best) and `delta`
#'   (criterion minus the best finite criterion over all dimensions).
#' @seealso [spider()], [summary.spider()]
#' @examples
#' fit <- spider(mtcars$mpg, mtcars[, -1], p_max = 3, seed = 1)
#' models <- extract_models(fit)
#' head(models[order(models$criterion), c("dimension", "predictors", "criterion")])
#'
#' # Models within 2 AIC units of the best
#' subset(models, delta <= 2, c(dimension, key, predictors, delta))
#' @export
extract_models <- function(x, selected_only = FALSE) {
  stopifnot(inherits(x, "spider"))
  nm <- x$meta$predictor_names
  dims <- seq_len(x$meta$completed_depth)

  out <- do.call(rbind, lapply(dims, function(d) {
    G <- x$group[[d]]
    rows <- seq_len(nrow(G))
    sets <- lapply(rows, function(r) as.integer(G[r, ]))
    cr <- x$criteria[[d]]
    data.frame(
      dimension     = d,
      row           = rows,
      key           = vapply(sets, paste, character(1), collapse = "-"),
      predictors    = vapply(sets, function(S) paste(nm[S], collapse = " + "),
                             character(1)),
      predictor_set = I(sets),
      criterion     = cr,
      selected      = rows %in% x$selected_group[[d]],
      rank          = rank(cr, na.last = "keep", ties.method = "min"),
      stringsAsFactors = FALSE
    )
  }))

  out$delta_aic <- out$criterion - min(out$criterion, na.rm = TRUE)
  if (selected_only) out <- out[out$selected, , drop = FALSE]
  out <- out[order(out$dimension, out$row), , drop = FALSE]
  rownames(out) <- NULL
  out
}


# -----------------------------------------------------------------------------
# SECTION 10. summary() method and its print method
# -----------------------------------------------------------------------------
#' Summarize a SPIDER search
#'
#' @param object A `"spider"` object.
#' @param delta Tolerance for counting near-optimal models: a model is counted
#'   when its criterion is within `delta` of the best over all dimensions.
#' @param top Number of best models to list.
#' @param ... Unused.
#' @return An object of class `"summary.spider"`.
#' @seealso [extract_models()]
#' @examples
#' fit <- spider(mtcars$mpg, mtcars[, -1], p_max = 3, seed = 1)
#' summary(fit, delta = 2, top = 3)
#' @export
summary.spider <- function(object, delta = 2, top = 5, ...) {
  mt <- object$meta
  tab <- extract_models(object)
  dims <- seq_len(mt$completed_depth)

  by_dim <- data.frame(
    dimension  = dims,
    candidates = mt$n_candidates[dims],
    evaluated  = vapply(dims, function(d) sum(tab$dimension == d), integer(1)),
    failed     = vapply(dims, function(d) sum(tab$dimension == d &
                                                !is.finite(tab$criterion)), integer(1)),
    retained   = vapply(dims, function(d) sum(tab$dimension == d & tab$selected),
                        integer(1)),
    threshold  = object$thresholds[dims],
    best       = vapply(dims, function(d) {
      v <- tab$criterion[tab$dimension == d]
      if (any(is.finite(v))) min(v, na.rm = TRUE) else NA_real_
    }, numeric(1)),
    best_model = vapply(dims, function(d) {
      s <- tab[tab$dimension == d & is.finite(tab$criterion), ]
      if (nrow(s)) s$predictors[which.min(s$criterion)] else NA_character_
    }, character(1)),
    stringsAsFactors = FALSE
  )

  fin <- tab[is.finite(tab$criterion), ]
  top_models <- utils::head(fin[order(fin$criterion),
                                c("dimension", "predictors", "criterion", "delta",
                                  "selected")], top)
  rownames(top_models) <- NULL

  structure(list(
    settings = mt[c("family", "criterion_label", "q", "m", "p_max",
                    "quantile_type", "seed", "n", "p")],
    stop_reason     = mt$stop_reason,
    completed_depth = mt$completed_depth,
    screening       = mt$predictor_names[object$id_screening],
    by_dimension    = by_dim,
    n_evaluated     = nrow(tab),
    n_retained      = sum(tab$selected),
    n_failed        = sum(!is.finite(tab$criterion)),
    delta           = delta,
    n_within_delta  = sum(fin$delta <= delta),
    top_models      = top_models,
    n_dropped       = mt$n_dropped,
    removed         = mt$removed_predictors,
    encodings       = names(mt$encodings)
  ), class = "summary.spider")
}

#' Print a SPIDER summary
#'
#' @param x A `"summary.spider"` object from [summary.spider()].
#' @param digits Decimal places for thresholds and criteria.
#' @param ... Unused.
#' @return `x`, invisibly.
#' @export
print.summary.spider <- function(x, digits = 2, ...) {
  s <- x$settings
  cat("SPIDER model search summary\n")
  cat(sprintf("  n = %d, p = %d predictors; family = %s, criterion = %s\n",
              s$n, s$p, s$family, s$criterion_label))
  cat(sprintf("  q = %g (quantile type %d), m = %d, p_max = %d, seed = %s\n",
              s$q, s$quantile_type, s$m, s$p_max,
              if (is.null(s$seed)) "none" else s$seed))
  cat(sprintf("  Completed depth %d: %s\n", x$completed_depth, x$stop_reason))
  if (x$n_dropped > 0) cat(sprintf("  %d incomplete row(s) dropped\n", x$n_dropped))
  if (nrow(x$removed) > 0) {
    cat("  Removed columns:", paste(x$removed$predictor, collapse = ", "), "\n")
  }
  if (length(x$encodings) > 0) {
    cat("  Dummy-coded predictors:", paste(x$encodings, collapse = ", "), "\n")
  }
  cat(sprintf("  Screening pool (%d): %s\n\n", length(x$screening),
              paste(x$screening, collapse = ", ")))

  bd <- x$by_dimension
  bd$threshold <- round(bd$threshold, digits)
  bd$best <- round(bd$best, digits)
  cat("Models by dimension:\n")
  print(bd, row.names = FALSE)

  cat(sprintf("\n%d models evaluated, %d retained, %d failed to fit.\n",
              x$n_evaluated, x$n_retained, x$n_failed))
  cat(sprintf("%d model(s) within %g of the best criterion.\n\n",
              x$n_within_delta, x$delta))
  cat("Best models overall:\n")
  tm <- x$top_models
  tm$criterion <- round(tm$criterion, digits)
  tm$delta <- round(tm$delta, digits)
  print(tm, row.names = FALSE)
  invisible(x)
}


# -----------------------------------------------------------------------------
# SECTION 11. plot() method
# -----------------------------------------------------------------------------
#' Plot a SPIDER search
#'
#' @param x A `"spider"` object.
#' @param type `"criteria"` (default): every evaluated model's criterion by
#'   dimension, retained models highlighted, with each dimension's threshold.
#'   `"counts"`: evaluated and retained models per dimension.
#'   `"web"`: a model web of retained models, linking each model to the
#'   retained models one predictor larger that contain it; for small searches.
#' @param max_nodes Largest number of models drawn by `type = "web"`.
#' @param labels For `type = "web"`, label nodes with predictor names
#'   (`TRUE`) or not. Defaults to `TRUE` when there are at most 25 nodes.
#' @param main Plot title; a default is chosen per type.
#' @param ... Passed to the underlying base graphics call.
#' @return `x`, invisibly.
#' @examples
#' fit <- spider(mtcars$mpg, mtcars[, -1], p_max = 4, q = 0.4, m = 20, seed = 1)
#' plot(fit)
#' plot(fit, type = "counts")
#' plot(fit, type = "web")
#' @export
plot.spider <- function(x, type = c("criteria", "counts", "web"),
                        max_nodes = 60, labels = NULL, main = NULL, ...) {
  type <- match.arg(type)
  tab  <- extract_models(x)
  dims <- seq_len(x$meta$completed_depth)

  # One accent for retained models, a quiet grey for the rest
  col_sel  <- "#257de0"
  col_rest <- "#9a9a9a"
  col_text <- "#191919"
  col_soft <- "#666666"
  col_grid <- "#e6e6e6"

  op <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(op))
  graphics::par(mar = c(4.5, 4.5, 3, 1), col.axis = col_soft, col.lab = col_soft,
                col.main = col_text, fg = col_soft, las = 1)

  if (type == "criteria") {
    fin <- tab[is.finite(tab$criterion), ]
    yl  <- range(fin$criterion)
    graphics::plot(NA, xlim = c(0.5, max(dims) + 0.5), ylim = yl, axes = FALSE,
                   xlab = "Model dimension d", ylab = x$meta$criterion_label,
                   main = if (is.null(main)) "Criterion by model dimension" else main, ...)
    graphics::abline(h = pretty(yl), col = col_grid)
    # Deterministic horizontal spread within each dimension (no RNG use)
    fin$xpos <- fin$dimension
    for (d in unique(fin$dimension)) {
      i <- which(fin$dimension == d)
      if (length(i) > 1) fin$xpos[i] <- d + seq(-0.2, 0.2, length.out = length(i))
    }
    ord <- order(fin$selected)                      # retained drawn on top
    graphics::points(fin$xpos[ord], fin$criterion[ord], pch = 16,
                     cex = 0.8, col = ifelse(fin$selected[ord], col_sel,
                                             grDevices::adjustcolor(col_rest, 0.6)))
    graphics::segments(dims - 0.32, x$thresholds[dims], dims + 0.32,
                       x$thresholds[dims], lwd = 2, col = col_text)
    best <- fin[which.min(fin$criterion), ]
    graphics::points(best$xpos, best$criterion, pch = 21, cex = 1.8,
                     lwd = 2, col = col_text)
    graphics::axis(1, at = dims, tick = FALSE)
    graphics::axis(2, at = pretty(yl), tick = FALSE)
    graphics::legend("topright", bty = "n", cex = 0.85, text.col = col_text,
                     pch = c(16, 16, NA, 21), lty = c(NA, NA, 1, NA),
                     lwd = c(NA, NA, 2, 2), pt.cex = c(1, 1, NA, 1.5),
                     col = c(col_sel, col_rest, col_text, col_text),
                     legend = c("retained", "evaluated, not retained",
                                "retention threshold", "best overall"))

  } else if (type == "counts") {
    ev  <- vapply(dims, function(d) sum(tab$dimension == d), integer(1))
    ret <- vapply(dims, function(d) sum(tab$dimension == d & tab$selected), integer(1))
    yl  <- c(0, max(ev) * 1.12)
    graphics::plot(NA, xlim = c(0.5, max(dims) + 0.5), ylim = yl, axes = FALSE,
                   xlab = "Model dimension d", ylab = "Number of models",
                   main = if (is.null(main)) "Models evaluated and retained" else main, ...)
    graphics::abline(h = pretty(yl), col = col_grid)
    w <- 0.34
    graphics::rect(dims - w, 0, dims - 0.02, ev, col = col_rest, border = NA)
    graphics::rect(dims + 0.02, 0, dims + w, ret, col = col_sel, border = NA)
    graphics::text(dims - w / 2 - 0.01, ev, ev, pos = 3, cex = 0.8, col = col_text)
    graphics::text(dims + w / 2 + 0.01, ret, ret, pos = 3, cex = 0.8, col = col_text)
    graphics::axis(1, at = dims, tick = FALSE)
    graphics::axis(2, at = pretty(yl), tick = FALSE)
    graphics::legend("topright", bty = "n", cex = 0.85, text.col = col_text,
                     fill = c(col_rest, col_sel), border = NA,
                     legend = c("evaluated", "retained"))

  } else {
    nodes <- tab[tab$selected & is.finite(tab$criterion), ]
    if (nrow(nodes) > max_nodes) {
      stop(sprintf(paste0("The model web has %d retained models, more than ",
                          "max_nodes = %d. Use a smaller search (lower q, m or ",
                          "p_max) or raise max_nodes."), nrow(nodes), max_nodes),
           call. = FALSE)
    }
    if (is.null(labels)) labels <- nrow(nodes) <= 25

    # Vertical position: rank by criterion within each dimension (best on top)
    nodes$ypos <- NA_real_
    for (d in unique(nodes$dimension)) {
      i <- which(nodes$dimension == d)
      k <- length(i)
      nodes$ypos[i[order(nodes$criterion[i])]] <- if (k == 1) 0.5 else
        seq(1, 0, length.out = k)
    }

    # Edges: parent at d-1 is contained in child at d
    edges <- do.call(rbind, lapply(which(nodes$dimension > 1), function(ci) {
      child <- nodes$predictor_set[[ci]]
      par_i <- which(nodes$dimension == nodes$dimension[ci] - 1)
      hits <- par_i[vapply(par_i, function(pi)
        all(nodes$predictor_set[[pi]] %in% child), logical(1))]
      if (length(hits)) cbind(from = hits, to = ci) else NULL
    }))

    graphics::plot(NA, xlim = c(0.6, max(nodes$dimension) + 0.4 + 0.5 * labels),
                   ylim = c(-0.08, 1.08), axes = FALSE, xlab = "Model dimension d",
                   ylab = "", main = if (is.null(main))
                     "Model web: retained models and their parents" else main, ...)
    if (!is.null(edges)) {
      graphics::segments(nodes$dimension[edges[, "from"]], nodes$ypos[edges[, "from"]],
                         nodes$dimension[edges[, "to"]], nodes$ypos[edges[, "to"]],
                         col = grDevices::adjustcolor(col_rest, 0.7), lwd = 1)
    }
    best <- which.min(nodes$criterion)
    graphics::points(nodes$dimension, nodes$ypos, pch = 21, cex = 1.6, lwd = 1.5,
                     col = "white", bg = col_sel)
    graphics::points(nodes$dimension[best], nodes$ypos[best], pch = 21, cex = 2.4,
                     lwd = 2, col = col_text)
    if (labels) {
      # White backing so edges passing behind a label do not cross its text
      cex_l <- 0.62
      gap <- graphics::strwidth("m", cex = cex_l)
      w <- graphics::strwidth(nodes$predictors, cex = cex_l)
      h <- graphics::strheight("Mg", cex = cex_l)
      x0 <- nodes$dimension + 1.4 * gap
      graphics::rect(x0 - 0.3 * gap, nodes$ypos - 0.75 * h, x0 + w + 0.3 * gap,
                     nodes$ypos + 0.75 * h, col = "white", border = NA, xpd = TRUE)
      graphics::text(x0, nodes$ypos, nodes$predictors, adj = c(0, 0.5),
                     cex = cex_l, col = col_text, xpd = TRUE)
    }
    graphics::axis(1, at = sort(unique(nodes$dimension)), tick = FALSE)
    graphics::mtext("Within each dimension, better criterion is higher; circled = best overall",
                    side = 3, line = 0.2, cex = 0.75, col = col_soft)
  }
  invisible(x)
}
