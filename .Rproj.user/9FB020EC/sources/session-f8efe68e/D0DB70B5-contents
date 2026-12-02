spider <- function(y,
                   X,
                   p_max,
                   q = 0.5,
                   m = 100,
                   family = c("gaussian", "binomial"),
                   criterion = stats::AIC,
                   criterion_label = NULL,
                   seed = NULL,
                   quantile_type = 1L,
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
        n_candidates    = n_candidates,
        completed_depth = completed,
        stop_reason     = stop_reason,
        warnings        = fit_log
      )
    ),
    class = "spider"
  )
}
