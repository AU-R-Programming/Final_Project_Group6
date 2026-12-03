# =============================================================================
# SPIDER simulation study
#
# Every setting below is fixed BEFORE any data are generated or any result is
# seen. Nothing in this file is changed after looking at the test-set results:
# the test set is generated once, used only in Section 6, and never used to
# choose q, m, p_max, the Delta-AIC tolerance, or the simulation parameters.
#
# Lives in inst/simulation/ so it never runs when the package is built or
# loaded. Run it from anywhere inside the package folder:
#     Rscript inst/simulation/simulation_study.R
# Outputs go to vignettes/results/ (CSV tables) and vignettes/figures/ (PNG),
# where the vignette reads them.
# =============================================================================

# Package root: the nearest folder at or above the working directory that
# holds a DESCRIPTION file (works from the root, from vignettes/, or deeper)
find_pkg_root <- function(path = getwd()) {
  path <- normalizePath(path)
  while (!file.exists(file.path(path, "DESCRIPTION"))) {
    parent <- dirname(path)
    if (parent == path) stop("Run this script from inside the package folder.")
    path <- parent
  }
  path
}
pkg_root <- find_pkg_root()

# Package code: spider(), check_spider(), simulate_spider_data()
if (requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(pkg_root, quiet = TRUE, export_all = TRUE)
} else {
  for (f in list.files(file.path(pkg_root, "R"), pattern = "[.][Rr]$",
                       full.names = TRUE)) source(f)
}

res_dir <- file.path(pkg_root, "vignettes", "results")
fig_dir <- file.path(pkg_root, "vignettes", "figures")
dir.create(res_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)


# -----------------------------------------------------------------------------
# 0. Pre-specified design (fixed before any data are generated)
# -----------------------------------------------------------------------------
## ---- design ----
design <- list(
  # Data-generating mechanism
  n_train    = 300,                # observations used by SPIDER
  n_test     = 2000,               # independent observations, evaluation only
  n_blocks   = 3,
  block_size = 4,                  # 3 x 4 = 12 correlated signal proxies
  n_noise    = 8,                  # 20 observed predictors in total
  rho        = 0.80,               # within-block correlation
  beta       = c(1.00, 0.75, 0.50),# strong, moderate, weak latent signal
  sigma      = 1,
  shuffle    = TRUE,               # block members are not adjacent columns

  # SPIDER settings: full 3 x 2 grid of q and m
  p_max      = 6,                  # twice the number of latent signals
  q_grid     = c(0.2, 0.4, 0.6),
  m_grid     = c(25, 200),

  # Rashomon subset: Burnham & Anderson's conventional "substantial support"
  delta_aic  = 2,

  # Replication
  n_reps     = 50,
  data_seeds = 1000 + 1:50,        # one dataset per replicate
  showcase   = 1                   # replicate shown in detail in the report
)
## ---- end-design ----
saveRDS(design, file.path(res_dir, "design.rds"))

configs <- expand.grid(q = design$q_grid, m = design$m_grid)
configs$label <- sprintf("q=%.1f, m=%d", configs$q, configs$m)


# -----------------------------------------------------------------------------
# 1. Data generation: train and test from the same mechanism
# -----------------------------------------------------------------------------
# One call generates n_train + n_test rows, then splits them, so both sets
# share the same column permutation and the same latent structure.
## ---- make-data ----
make_data <- function(seed) {
  sim <- simulate_spider_data(
    n = design$n_train + design$n_test, n_blocks = design$n_blocks,
    block_size = design$block_size, n_noise = design$n_noise,
    rho = design$rho, beta = design$beta, sigma = design$sigma,
    shuffle = design$shuffle, seed = seed)
  tr <- seq_len(design$n_train)
  list(train = list(y = sim$y[tr],  X = as.data.frame(sim$X[tr, ]),  Z = sim$Z[tr, ]),
       test  = list(y = sim$y[-tr], X = as.data.frame(sim$X[-tr, ]), Z = sim$Z[-tr, ]),
       truth = sim$truth, settings = sim$settings)
}


## ---- end-make-data ----
# -----------------------------------------------------------------------------
# 2. Helpers: flatten a spider object, Jaccard diversity, block recovery
# -----------------------------------------------------------------------------
## ---- helpers ----
# All evaluated models in one table: dimension, row, predictors, AIC, retained?
flatten_spider <- function(fit) {
  do.call(rbind, lapply(seq_len(fit$meta$completed_depth), function(d) {
    G <- fit$group[[d]]
    data.frame(d = d, row = seq_len(nrow(G)),
               subset = I(lapply(seq_len(nrow(G)), function(r) G[r, ])),
               aic = fit$criteria[[d]],
               retained = seq_len(nrow(G)) %in% fit$selected_group[[d]])
  }))
}

# Mean pairwise Jaccard DISTANCE (1 - |A n B| / |A u B|); 0 = identical models
jaccard_diversity <- function(subsets) {
  k <- length(subsets)
  if (k < 2L) return(NA_real_)
  pr <- utils::combn(k, 2)
  mean(apply(pr, 2, function(ij) {
    a <- subsets[[ij[1]]]; b <- subsets[[ij[2]]]
    1 - length(intersect(a, b)) / length(union(a, b))
  }))
}

# Map predictor positions to blocks ("1","2","3" or "noise")
block_of <- function(S, truth) truth$block[S]

block_summary <- function(subsets, truth) {
  blocks <- lapply(subsets, block_of, truth = truth)
  signal <- as.character(seq_len(design$n_blocks))
  covered <- vapply(blocks, function(b) sum(signal %in% b), numeric(1))
  signature <- vapply(blocks, function(b)
    paste(sort(unique(b[b != "noise"])), collapse = "+"), character(1))
  data.frame(
    n_models            = length(subsets),
    all_blocks          = mean(covered == design$n_blocks),
    mean_blocks         = mean(covered),
    any_noise           = mean(vapply(blocks, function(b) any(b == "noise"), logical(1))),
    redundant_proxy     = mean(vapply(blocks, function(b)
      any(duplicated(b[b != "noise"])), logical(1))),
    distinct_subsets    = length(unique(vapply(subsets, paste, character(1), collapse = ","))),
    distinct_signatures = length(unique(signature)))
}


## ---- end-helpers ----
# -----------------------------------------------------------------------------
# 3. One SPIDER run under one (q, m) configuration
# -----------------------------------------------------------------------------
## ---- run-config ----
run_config <- function(dat, q, m, spider_seed) {
  t <- system.time(
    fit <- suppressMessages(spider(dat$train$y, dat$train$X, p_max = design$p_max,
                                   q = q, m = m, seed = spider_seed))
  )[["elapsed"]]
  stopifnot(isTRUE(suppressMessages(check_spider(fit))))

  all_m <- flatten_spider(fit)
  ok    <- is.finite(all_m$aic)
  best  <- which.min(all_m$aic)

  # Rashomon subset: every EVALUATED model within delta_aic of the best one
  rash <- all_m[ok & all_m$aic <= all_m$aic[best] + design$delta_aic, ]
  ret  <- all_m[all_m$retained, ]

  list(fit = fit, all = all_m, rashomon = rash,
       summary = data.frame(
         q = q, m = m, seconds = t,
         evaluated = nrow(all_m), retained = nrow(ret),
         depth = fit$meta$completed_depth,
         screen_size = length(fit$id_screening),
         best_aic = all_m$aic[best],
         best_model = paste(colnames(dat$train$X)[all_m$subset[[best]]], collapse = " + "),
         best_size = all_m$d[best],
         jaccard_retained = jaccard_diversity(ret$subset),
         rashomon_n = nrow(rash),
         jaccard_rashomon = jaccard_diversity(rash$subset)))
}


## ---- end-run-config ----
# -----------------------------------------------------------------------------
# 4. Showcase dataset: detailed results under every configuration
# -----------------------------------------------------------------------------
dat <- make_data(design$data_seeds[design$showcase])
truth <- dat$truth

# Block structure actually present in the training data
cr <- cor(dat$train$X)
same <- outer(truth$block, truth$block, "==") & truth$block[row(cr)] != "noise"
diag(same) <- FALSE
diff_ <- !outer(truth$block, truth$block, "==")
block_cor <- data.frame(
  quantity = c("mean within-block correlation", "mean |correlation| otherwise",
               "population R^2 (latent signals)",
               "training R^2 of oracle lm(y ~ Z)"),
  value = c(mean(cr[same]), mean(abs(cr[diff_])),
            dat$settings$population_R2,
            summary(lm(dat$train$y ~ dat$train$Z))$r.squared))
write.csv(block_cor, file.path(res_dir, "showcase_data_checks.csv"), row.names = FALSE)
write.csv(truth, file.path(res_dir, "true_blocks.csv"), row.names = FALSE)

showcase <- lapply(seq_len(nrow(configs)), function(i) {
  run_config(dat, configs$q[i], configs$m[i], spider_seed = 1)
})
names(showcase) <- configs$label

show_summary <- do.call(rbind, lapply(showcase, `[[`, "summary"))
write.csv(show_summary, file.path(res_dir, "showcase_summary.csv"), row.names = FALSE)

# Model-size distribution: evaluated, retained and Rashomon models by d
size_dist <- do.call(rbind, lapply(names(showcase), function(lab) {
  r <- showcase[[lab]]
  d <- seq_len(design$p_max)
  data.frame(config = lab, d = d,
             evaluated = vapply(d, function(k) sum(r$all$d == k), integer(1)),
             retained  = vapply(d, function(k) sum(r$all$d == k & r$all$retained), integer(1)),
             rashomon  = vapply(d, function(k) sum(r$rashomon$d == k), integer(1)))
}))
write.csv(size_dist, file.path(res_dir, "showcase_size_distribution.csv"), row.names = FALSE)

# Screening pool composition: how many proxies of each block survive screening
screen_comp <- do.call(rbind, lapply(names(showcase), function(lab) {
  b <- truth$block[showcase[[lab]]$fit$id_screening]
  data.frame(config = lab, block1 = sum(b == "1"), block2 = sum(b == "2"),
             block3 = sum(b == "3"), noise = sum(b == "noise"))
}))
write.csv(screen_comp, file.path(res_dir, "showcase_screening_pool.csv"), row.names = FALSE)

# Block recovery inside each Rashomon subset
show_blocks <- do.call(rbind, lapply(names(showcase), function(lab) {
  cbind(config = lab, block_summary(showcase[[lab]]$rashomon$subset, truth))
}))
write.csv(show_blocks, file.path(res_dir, "showcase_block_recovery.csv"), row.names = FALSE)

# Rashomon models of the broadest configuration, labelled by block
broad <- configs$label[which.max(configs$q * configs$m)]
rb <- showcase[[broad]]$rashomon
rb <- rb[order(rb$aic), ]
rash_table <- data.frame(
  d = rb$d,
  predictors = vapply(rb$subset, function(S) paste(colnames(dat$train$X)[S], collapse = " + "), ""),
  blocks = vapply(rb$subset, function(S) paste(block_of(S, truth), collapse = " + "), ""),
  aic = round(rb$aic, 2), delta = round(rb$aic - min(rb$aic), 2))
write.csv(rash_table, file.path(res_dir, "showcase_rashomon_models_broad.csv"), row.names = FALSE)


# -----------------------------------------------------------------------------
# 5. Replication over n_reps independent datasets
# -----------------------------------------------------------------------------
rep_rows <- list()
for (r in seq_len(design$n_reps)) {
  dr <- make_data(design$data_seeds[r])
  for (i in seq_len(nrow(configs))) {
    res <- run_config(dr, configs$q[i], configs$m[i], spider_seed = r)
    bs  <- block_summary(res$rashomon$subset, dr$truth)
    best_S <- res$all$subset[[which.min(res$all$aic)]]
    best_blocks <- block_of(best_S, dr$truth)
    scr <- dr$truth$block[res$fit$id_screening]
    rep_rows[[length(rep_rows) + 1L]] <- cbind(
      rep = r, config = configs$label[i], res$summary[, c(
        "q", "m", "seconds", "evaluated", "retained", "best_aic", "best_size",
        "jaccard_retained", "rashomon_n", "jaccard_rashomon")],
      best_all_blocks = all(as.character(1:3) %in% best_blocks),
      best_any_noise  = any(best_blocks == "noise"),
      screen_blocks   = sum(as.character(1:3) %in% scr),
      screen_noise    = sum(scr == "noise"),
      bs[, c("all_blocks", "mean_blocks", "any_noise", "redundant_proxy",
             "distinct_subsets", "distinct_signatures")])
  }
  if (r %% 10 == 0) message("replicate ", r, " of ", design$n_reps)
}
reps <- do.call(rbind, rep_rows)
write.csv(reps, file.path(res_dir, "replicates_all.csv"), row.names = FALSE)

agg_cols <- c("seconds", "evaluated", "retained", "best_size", "jaccard_retained",
              "rashomon_n", "jaccard_rashomon", "best_all_blocks", "best_any_noise",
              "screen_blocks", "screen_noise", "all_blocks", "mean_blocks",
              "any_noise", "distinct_subsets", "distinct_signatures")
rep_summary <- do.call(rbind, lapply(configs$label, function(lab) {
  s <- reps[reps$config == lab, ]
  data.frame(config = lab, q = s$q[1], m = s$m[1],
             t(vapply(agg_cols, function(v) mean(s[[v]], na.rm = TRUE), numeric(1))),
             screen_all3 = mean(s$screen_blocks == 3), check.names = FALSE)
}))
write.csv(rep_summary, file.path(res_dir, "replicate_summary.csv"), row.names = FALSE)


# -----------------------------------------------------------------------------
# 6. Held-out evaluation (showcase dataset; run once, after all choices above)
# -----------------------------------------------------------------------------
## ---- test-mse ----
test_mse <- function(S, dat) {
  tr <- data.frame(y = dat$train$y, dat$train$X[, S, drop = FALSE])
  te <- dat$test$X[, S, drop = FALSE]
  fit <- lm(y ~ ., data = tr)
  mean((dat$test$y - predict(fit, newdata = te))^2)
}
## ---- end-test-mse ----
oracle_fit <- lm(y ~ ., data = data.frame(y = dat$train$y, dat$train$Z))
oracle_mse <- mean((dat$test$y - predict(oracle_fit, newdata = data.frame(dat$test$Z)))^2)
null_mse   <- mean((dat$test$y - mean(dat$train$y))^2)

test_rows <- do.call(rbind, lapply(names(showcase), function(lab) {
  rs <- showcase[[lab]]$rashomon
  mse <- vapply(rs$subset, test_mse, numeric(1), dat = dat)
  data.frame(config = lab, n_models = length(mse),
             min_mse = min(mse), median_mse = stats::median(mse), max_mse = max(mse))
}))
test_rows <- rbind(test_rows,
                   data.frame(config = c("oracle lm(y ~ Z)", "intercept only"), n_models = NA,
                              min_mse = c(oracle_mse, null_mse), median_mse = NA, max_mse = NA))
write.csv(test_rows, file.path(res_dir, "showcase_test_mse.csv"), row.names = FALSE)
broad_test <- vapply(rb$subset, test_mse, numeric(1), dat = dat)


# -----------------------------------------------------------------------------
# 7. Figures
# -----------------------------------------------------------------------------
col_block <- c("1" = "#257de0", "2" = "#f47230", "3" = "#00b894", noise = "#9a9a9a")
txt <- "#191919"; txt2 <- "#666666"; grid_col <- "#e6e6e6"

# Figure 1: correlation heatmap, columns ordered by true block
ord <- order(match(truth$block, c("1", "2", "3", "noise")), truth$predictor)
png(file.path(fig_dir, "fig1_correlation.png"), width = 1600, height = 1450, res = 200)
par(mar = c(6, 6, 3, 2), col.axis = txt2, col.main = txt, fg = txt2)
pal <- grDevices::colorRampPalette(c("#ec4647", "#f7f7f7", "#257de0"))(101)
image(seq_along(ord), seq_along(ord), cr[ord, ord][, rev(seq_along(ord))],
      col = pal, zlim = c(-1, 1), axes = FALSE, xlab = "", ylab = "",
      main = "Training-set correlations, ordered by true block")
axis(1, at = seq_along(ord), labels = truth$predictor[ord], las = 2, cex.axis = 0.7, tick = FALSE)
axis(2, at = seq_along(ord), labels = rev(truth$predictor[ord]), las = 1, cex.axis = 0.7, tick = FALSE)
bounds <- cumsum(table(factor(truth$block, c("1", "2", "3", "noise"))))
abline(v = bounds[1:3] + 0.5, h = length(ord) - bounds[1:3] + 0.5, col = "white", lwd = 3)
dev.off()

# Figure 2: Rashomon set size and block coverage across replicates
lab_ord <- configs$label[order(configs$m, configs$q)]
reps$config <- factor(reps$config, levels = lab_ord)
png(file.path(fig_dir, "fig2_replicates.png"), width = 2200, height = 1000, res = 200)
par(mfrow = c(1, 2), mar = c(7, 5, 3, 1), col.axis = txt2, col.main = txt,
    col.lab = txt2, fg = txt2, las = 1)
ymax <- max(reps$rashomon_n)
plot(NA, xlim = c(0.5, length(lab_ord) + 0.5), ylim = c(0, ymax), axes = FALSE,
     xlab = "", ylab = "Models with Delta AIC <= 2",
     main = "Size of the Rashomon subset (50 datasets)")
abline(h = pretty(c(0, ymax)), col = grid_col)
boxplot(rashomon_n ~ config, data = reps, col = "#257de0", border = txt2,
        add = TRUE, axes = FALSE, outline = FALSE, boxwex = 0.5)
stripchart(rashomon_n ~ config, data = reps, vertical = TRUE, add = TRUE,
           method = "jitter", pch = 16, cex = 0.4, col = "#19191966")
axis(2, at = pretty(c(0, ymax)), tick = FALSE)
axis(1, at = seq_along(lab_ord), labels = lab_ord, las = 2, tick = FALSE)
cov_mat <- sapply(lab_ord, function(l) rep_summary[rep_summary$config == l, "all_blocks"])
plot(NA, xlim = c(0.5, length(lab_ord) + 0.5), ylim = c(0, 1), axes = FALSE,
     xlab = "", ylab = "Share of Rashomon models",
     main = "Rashomon models covering all 3 blocks")
abline(h = seq(0, 1, 0.2), col = grid_col)
rect(seq_along(lab_ord) - 0.3, 0, seq_along(lab_ord) + 0.3, cov_mat,
     col = "#00b894", border = NA)
text(seq_along(lab_ord), cov_mat, sprintf("%.0f%%", 100 * cov_mat), pos = 3,
     cex = 0.8, col = txt, xpd = TRUE)
axis(2, at = seq(0, 1, 0.2), tick = FALSE)
axis(1, at = seq_along(lab_ord), labels = lab_ord, las = 2, tick = FALSE)
dev.off()

# Figure 3: test MSE of every Rashomon model, by configuration (showcase data)
test_pts <- do.call(rbind, lapply(names(showcase), function(lab) {
  rs <- showcase[[lab]]$rashomon
  data.frame(config = lab, mse = vapply(rs$subset, test_mse, numeric(1), dat = dat),
             cover3 = vapply(rs$subset, function(S)
               all(as.character(1:3) %in% block_of(S, truth)), logical(1)))
}))
test_pts$x <- match(test_pts$config, lab_ord)
set.seed(1)  # jitter only; does not affect any result
png(file.path(fig_dir, "fig3_test_mse.png"), width = 1800, height = 1100, res = 200)
par(mar = c(7, 5, 3, 9), col.axis = txt2, col.main = txt, col.lab = txt2,
    fg = txt2, las = 1, xpd = FALSE)
yl <- c(1, 3)
plot(NA, xlim = c(0.5, length(lab_ord) + 0.5), ylim = yl, axes = FALSE,
     xlab = "", ylab = "Test MSE (n = 2000)",
     main = "Held-out error of each Rashomon model")
abline(h = seq(1, 3, 0.25), col = grid_col)
segments(0.5, c(oracle_mse, null_mse), length(lab_ord) + 0.5, lty = 2, col = txt2)
points(test_pts$x + stats::runif(nrow(test_pts), -0.12, 0.12), test_pts$mse,
       pch = 21, cex = 1.1, lwd = 1.5, col = "white",
       bg = ifelse(test_pts$cover3, "#257de0", "#f47230"))
axis(2, at = seq(1, 3, 0.5), tick = FALSE)
axis(1, at = seq_along(lab_ord), labels = lab_ord, las = 2, tick = FALSE)
par(xpd = TRUE)
text(length(lab_ord) + 0.75, oracle_mse, "oracle y ~ Z", adj = 0, cex = 0.75, col = txt2)
text(length(lab_ord) + 0.75, null_mse, "intercept only", adj = 0, cex = 0.75, col = txt2)
legend(length(lab_ord) + 0.55, 2.2, bty = "n", pch = 21, pt.bg = c("#257de0", "#f47230"),
       col = "white", pt.cex = 1.1, cex = 0.75, text.col = txt,
       legend = c("covers all 3 blocks", "misses a block"))
dev.off()

message("Done. Tables in ", res_dir, ", figures in ", fig_dir, ".")
