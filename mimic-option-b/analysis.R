source("extract.R")        # builds `dat`
library(data.table)
library(xgboost)
set.seed(2026)

# small helpers the vignette uses (not in ricu-helpers.R)
pct <- function(v) sprintf("%.1f%%", 100 * v)
clip01 <- function(p, eps = 0.01) pmin(pmax(p, eps), 1 - eps)
report_estimate <- function(est, ci) cat(pct(est), "[", pct(ci[1]), ",", pct(ci[2]), "]\n")

X <- "X_bmi"; Y <- "Y_death"
Z <- c("Z_age", "Z_sex", "Z_charlson")   # adjustment set from the DAG (not SOFA: mediator)
x <- dat[[X]]; y <- dat[[Y]]

# 1. TV: raw difference in death rates
cat("TV: ", pct(mean(y[x == 1]) - mean(y[x == 0])), "\n")

# 2. GLM outcome regression
fit <- glm(reformulate(c(X, Z), response = Y), data = dat, family = binomial())
p1 <- predict(fit, newdata = copy(dat)[, (X) := 1], type = "response")
p0 <- predict(fit, newdata = copy(dat)[, (X) := 0], type = "response")
cat("GLM ATE: ", pct(mean(p1 - p0)), "\n")

# 3. DML (cross-fitted AIPW), copied from the vignette
cv_xgb <- function(df, y, weights = NULL, ...) {
  dtrain <- xgb.DMatrix(data = as.matrix(df), label = y, weight = weights)
  params <- list(objective = "binary:logistic", eval_metric = "logloss")
  cv <- xgb.cv(params = params, data = dtrain, nrounds = 1000, nfold = 5,
               early_stopping_rounds = 10, verbose = FALSE, ...)
  best <- cv$best_iteration
  if (is.null(best)) best <- cv$early_stop$best_iteration
  if (is.null(best)) best <- cv$niter
  xgb.train(params = params, data = dtrain, nrounds = best, verbose = FALSE, ...)
}
pred_xgb <- function(mod, df_test, do_x = NULL, X = "X") {
  if (!is.null(do_x)) df_test[[X]] <- do_x
  predict(mod, as.matrix(df_test))
}
cf_aipw <- function(d, X, Y, Z, K = 5) {
  n <- nrow(d); fld <- sample(rep(seq_len(K), length.out = n)); sc <- rep(NA_real_, n)
  for (k in seq_len(K)) {
    tst <- fld == k; trn <- !tst
    x_trn <- d[[X]][trn]; y_trn <- d[[Y]][trn]; z_trn <- d[trn, ..Z]
    pi_tst <- clip01(pred_xgb(cv_xgb(z_trn, x_trn), d[tst, ..Z]))
    mod_mu <- cv_xgb(data.table(x = x_trn, z_trn), y_trn)
    xz_tst <- data.table(x = d[[X]][tst], d[tst, ..Z])
    mu1 <- pred_xgb(mod_mu, xz_tst, do_x = 1, X = "x")
    mu0 <- pred_xgb(mod_mu, xz_tst, do_x = 0, X = "x")
    xt <- d[[X]][tst]; yt <- d[[Y]][tst]
    sc[tst] <- (mu1 - mu0) + xt * (yt - mu1) / pi_tst - (1 - xt) * (yt - mu0) / (1 - pi_tst)
  }
  list(ate = mean(sc), sd = sqrt(var(sc) / n), sc = sc)
}
dml <- cf_aipw(dat, X, Y, Z, K = 5)
cat("DML ATE: "); report_estimate(dml$ate, dml$ate + c(-1.96, 1.96) * dml$sd)