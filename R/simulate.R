#' Simulate correlated-block Gaussian data for SPIDER
#'
#' Latent-factor design. Each block k has one latent signal Z_k ~ N(0, 1).
#' The observed predictors in block k are noisy copies of Z_k:
#'
#'     X_j = sqrt(rho) * Z_k + sqrt(1 - rho) * E_j,   E_j ~ N(0, 1)
#'
#' so every X_j has variance 1, and any two predictors in the same block have
#' population correlation rho. Noise predictors are independent N(0, 1) and
#' unrelated to everything else. The response depends only on the latent
#' signals, never directly on an observed column:
#'
#'     y = beta_0 + sum_k beta_k * Z_k + eps,   eps ~ N(0, sigma^2)
#'
#' Because each Z_k is "spread across" several observed proxies, many
#' different subsets of X explain y about equally well: a built-in Rashomon
#' effect.
#'
#' @param n Number of observations (>= 200 recommended).
#' @param n_blocks Number of correlated blocks (latent signals).
#' @param block_size Observed predictors per block (one value, or one per block).
#' @param n_noise Number of pure-noise predictors.
#' @param rho Within-block correlation, 0 < rho < 1 (one value, or one per block).
#' @param beta Effect of each latent signal on y (length n_blocks).
#' @param beta0 Intercept.
#' @param sigma Residual standard deviation.
#' @param shuffle If TRUE, randomly permute the columns of X so block
#'   members are not adjacent (the true block membership is still returned).
#' @param seed Integer seed. The caller's RNG state is restored afterwards.
#' @return A list with y, X, the latent matrix Z, a `truth` data frame giving
#'   each predictor's block, and the settings used.
simulate_spider_data <- function(n = 250, n_blocks = 3, block_size = 4,
                                 n_noise = 6, rho = 0.85,
                                 beta = c(1.5, 1.0, 0.6), beta0 = 0,
                                 sigma = 1, shuffle = FALSE, seed = 2026) {
  block_size <- rep_len(block_size, n_blocks)
  rho        <- rep_len(rho, n_blocks)
  stopifnot(n >= 2, n_blocks >= 1, all(block_size >= 1), n_noise >= 0,
            all(rho > 0 & rho < 1), length(beta) == n_blocks, sigma > 0)

  # Reproducibility without disturbing the user's own random numbers
  old_seed <- if (exists(".Random.seed", envir = globalenv())) {
    get(".Random.seed", envir = globalenv())
  } else NULL
  on.exit({
    if (is.null(old_seed)) {
      if (exists(".Random.seed", envir = globalenv()))
        rm(".Random.seed", envir = globalenv())
    } else {
      assign(".Random.seed", old_seed, envir = globalenv())
    }
  })
  set.seed(seed)

  # 1. Latent signals: n x n_blocks, independent standard normals
  Z <- matrix(stats::rnorm(n * n_blocks), nrow = n, ncol = n_blocks)
  colnames(Z) <- paste0("Z", seq_len(n_blocks))

  # 2. Observed correlated blocks: noisy copies of each latent signal
  blocks <- lapply(seq_len(n_blocks), function(k) {
    E  <- matrix(stats::rnorm(n * block_size[k]), nrow = n)
    Xk <- sqrt(rho[k]) * Z[, k] + sqrt(1 - rho[k]) * E
    colnames(Xk) <- paste0("B", k, "_", seq_len(block_size[k]))
    Xk
  })

  # 3. Pure-noise predictors
  noise <- matrix(stats::rnorm(n * n_noise), nrow = n, ncol = n_noise)
  colnames(noise) <- if (n_noise > 0) paste0("N", seq_len(n_noise)) else NULL

  X <- cbind(do.call(cbind, blocks), noise)

  # 4. Response driven only by the latent signals
  y <- as.vector(beta0 + Z %*% beta + stats::rnorm(n, sd = sigma))

  # 5. Optional column shuffle
  if (shuffle) X <- X[, sample.int(ncol(X)), drop = FALSE]

  block_id <- sub("_.*$", "", colnames(X))
  truth <- data.frame(
    column    = seq_len(ncol(X)),
    predictor = colnames(X),
    block     = ifelse(grepl("^B", block_id), sub("^B", "", block_id), "noise"),
    stringsAsFactors = FALSE
  )

  # Population R^2: signal variance / total variance (Z's are independent, var 1)
  pop_r2 <- sum(beta^2) / (sum(beta^2) + sigma^2)

  list(y = y, X = X, Z = Z, truth = truth,
       settings = list(n = n, n_blocks = n_blocks, block_size = block_size,
                       n_noise = n_noise, rho = rho, beta = beta,
                       beta0 = beta0, sigma = sigma, shuffle = shuffle,
                       seed = seed, population_R2 = pop_r2))
}
