source("R/spider_baseline.R")

df <- mtcars[, c("wt", "hp", "qsec")]
df$cyl    <- factor(mtcars$cyl)                              # 3 levels
df$manual <- mtcars$am == 1                                  # logical
df$engine <- ifelse(mtcars$vs == 1, "straight", "V")         # character, 2 levels
df$gearsT <- as.character(mtcars$gear)                       # numbers stored as text
df$when   <- as.Date("2020-01-01") + 1:32                    # unsupported
df$const  <- factor(rep("a", 32))                            # single level
y <- mtcars$mpg

cat("=== run ===\n")
fit <- spider(y, df, p_max = 4, q = 0.6, m = 30, seed = 1)
print(fit); check_spider(fit)

cat("\n$meta$variable_info:\n");       print(fit$meta$variable_info)
cat("\n$meta$encodings:\n");           print(fit$meta$encodings)
cat("\n$meta$removed_predictors:\n");  print(fit$meta$removed_predictors)
cat("\n$meta$design_columns:", fit$meta$design_columns, "\n")
cat("\n$meta$var_cols$cyl:", fit$meta$var_cols$cyl, "\n")

cat("\n=== grouped scoring matches a hand-fitted glm with the factor ===\n")
k_wt <- which(fit$meta$predictor_names == "wt")
k_cyl <- which(fit$meta$predictor_names == "cyl")
S <- sort(c(k_wt, k_cyl))
row <- which(apply(fit$group[[2]], 1, function(r) all(r == S)))
cat("SPIDER score {wt, cyl}:", fit$criteria[[2]][row],
    "  AIC(glm(mpg ~ wt + factor(cyl))):", AIC(glm(mpg ~ wt + factor(cyl), data = mtcars)), "\n")
cat("cyl singleton:", fit$criteria[[1]][k_cyl], " vs ", AIC(glm(mpg ~ factor(cyl), data = mtcars)), "\n")

cat("\n=== dimension counts variables: every d-model has d predictors ===\n")
cat(sapply(seq_len(fit$meta$completed_depth), function(d) ncol(fit$group[[d]])), "\n")

cat("\n=== NA in a factor + complete_cases drops a level cleanly ===\n")
d2 <- df[, c("wt", "hp", "cyl")]; d2$cyl <- as.character(d2$cyl)
d2$cyl[d2$cyl == "6"] <- NA        # removes every 6-cylinder row
f2 <- spider(y, d2, p_max = 2, na_action = "complete_cases")
print(f2$meta$encodings); cat("dropped:", f2$meta$n_dropped, "\n")

cat("\n=== numeric-only input unchanged ===\n")
f3 <- spider(y, mtcars[, -1], p_max = 3, q = 0.5, m = 20, seed = 1)
print(f3); check_spider(f3)
