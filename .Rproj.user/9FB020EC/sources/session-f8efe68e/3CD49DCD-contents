source("R/spider_baseline.R")

# mtcars
X <- as.matrix(mtcars[, names(mtcars) != "mpg"])
y <- mtcars$mpg


library(ISLR2)
data("College")

# College
response <- "Outstate"
X <- College[, names(College) != response]
y <- College[[response]]

cat("=== main run ===\n")
fit <- spider(y, X, p_max = 5, q = 0.5, m = 20, seed = 1)
print(fit)
check_spider(fit)

fit$group[[1]]
fit$criteria[[1]]
fit$selected_group[[1]]

fit$group[[2]]
fit$criteria[[2]]
fit$selected_group[[2]]

fit$group[[3]]
fit$criteria[[3]]
fit$selected_group[[3]]

fit$group[[4]]
fit$criteria[[4]]
fit$selected_group[[4]]

fit$group[[5]]
fit$criteria[[5]]
fit$selected_group[[5]]

cat("\n=== invariant 8: same seed reproduces ===\n")
fit2 <- spider(y, X, p_max = 5, q = 0.5, m = 20, seed = 1)
cat(identical(fit$group, fit2$group), identical(fit$criteria, fit2$criteria), "\n")
fit3 <- spider(y, X, p_max = 5, q = 0.5, m = 20, seed = 99)
cat("different seed differs:", !identical(fit$group, fit3$group), "\n")

cat("\n=== q = 1, huge m (no sampling) ===\n")
print(spider(y, X, p_max = 3, q = 1, m = 1e6))

cat("\n=== one retained singleton -> no eligible children ===\n")
f1 <- spider(y, X, p_max = 3, q = 0.05, m = 10)
print(f1); check_spider(f1)

cat("\n=== ties at threshold ===\n")
Xt <- cbind(a = X[, "wt"], b = X[, "wt"] * 2, c = X[, "hp"], d = X[, "qsec"])
ft <- spider(y, Xt, p_max = 1, q = 0.25)
cat("scores:", round(ft$criteria[[1]], 4), " retained:", ft$selected_group[[1]], "\n")

cat("\n=== failing candidate (collinear) ===\n")
Xc <- cbind(X[, c("wt", "hp", "cyl")], wt2 = X[, "wt"] * 3)
fc <- spider(y, Xc, p_max = 3, q = 1, m = 50)
print(fc); print(fc$meta$warnings); check_spider(fc)

cat("\n=== binomial ===\n")
fb <- spider(mtcars$am, X[, c("wt", "hp", "disp", "qsec", "drat")], p_max = 3,
             q = 0.5, family = "binomial", criterion = BIC, seed = 2)
print(fb); check_spider(fb)

cat("\n=== unnamed columns ===\n")
print(spider(y, unname(X), p_max = 2, q = 0.3)$id_screening)

cat("\n=== errors ===\n")
try(spider(y, X, p_max = 11)); try(spider(y, X, 3, q = 0)); try(spider(y, X, 3, m = 0))
yna <- y; yna[2] <- NA; try(spider(yna, X, 3))
cat("complete_cases dropped:", spider(yna, X, 2, na_action = "complete_cases")$meta$n_dropped, "\n")
