validate_spider_inputs <- function(y, X, p_max, q, m, family, criterion,
                                   na_action) {
  # X: accept a numeric matrix or a data frame of numeric columns
  if (is.data.frame(X)) {
    if (!all(vapply(X, is.numeric, logical(1)))) {
      stop("All columns of `X` must be numeric.", call. = FALSE)
    }
    X <- as.matrix(X)
  }
  if (!is.matrix(X) || !is.numeric(X) || ncol(X) < 1L) {
    stop("`X` must be a numeric matrix with at least one column.", call. = FALSE)
  }
  storage.mode(X) <- "double"
  p <- ncol(X)

  # Unnamed predictors get names X1..Xp (positions remain the identifiers)
  if (is.null(colnames(X)) || any(is.na(colnames(X)) | colnames(X) == "")) {
    colnames(X) <- paste0("X", seq_len(p))
  }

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
       q = q, m = as.integer(m), n_dropped = n_dropped)
}
