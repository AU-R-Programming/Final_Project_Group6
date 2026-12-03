source("R/spider_baseline.R"); source("R/simulate.R")

sim <- simulate_spider_data()
cat("dim X:", dim(sim$X), " length y:", length(sim$y), "\n")
print(colnames(sim$X))
print(sim$X)

cat("\nReproducible:", identical(sim, simulate_spider_data()), "\n")
cat("Different seed differs:", !identical(sim$X, simulate_spider_data(seed = 1)$X), "\n")

cat("\nCorrelation matrix (rounded):\n")
print(round(cor(sim$X), 2))

within <- function(k) { R <- cor(sim$X[, sim$truth$block == k]); mean(R[upper.tri(R)]) }
cat("\nMean within-block correlation:", sapply(1:3, within), "\n")
blk <- sim$truth$block != "noise"
R <- cor(sim$X); same <- outer(sim$truth$block, sim$truth$block, "==")
cat("Mean |corr| between different blocks/noise:", mean(abs(R[!same])), "\n")

cat("\ncor(y, each predictor):\n"); print(round(cor(sim$y, sim$X)[1, ], 2))
cat("\nPopulation R2:", sim$settings$population_R2,
    "  Oracle R2 (y ~ Z):", summary(lm(sim$y ~ sim$Z))$r.squared, "\n")

cat("\n=== SPIDER on the simulation ===\n")
fit <- spider(sim$y, sim$X, p_max = 5, q = 0.3, m = 60, seed = 1)
print(fit); check_spider(fit)

cat("\nTop 10 retained models at d = 3:\n")
d <- 3; sel <- fit$selected_group[[d]]
o <- sel[order(fit$criteria[[d]][sel])][1:10]
data.frame(model = apply(fit$group[[d]][o, ], 1, function(r) paste(colnames(sim$X)[r], collapse = " + ")),
           AIC = round(fit$criteria[[d]][o], 2)) |> print(row.names = FALSE)
