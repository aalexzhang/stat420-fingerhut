source("extract.R")          # builds `dat`
library(grf)
library(data.table)

# Patient characteristics the forest uses (measured before BMI matters; SOFA left out as a mediator)
Xcov <- c("Z_age", "Z_sex", "Z_charlson")

forest <- causal_forest(
  X = as.matrix(dat[, ..Xcov]),
  Y = dat$Y_death,
  W = dat$X_bmi,
  num.trees = 2000,
  seed = 2026
)

# Predicted effect for each patient (CATE)
dat[, cate := predict(forest)$predictions]

# Effect with a 95% CI, overall or in a subgroup
sub_ate <- function(label, idx) {
  est <- average_treatment_effect(forest, subset = idx)
  data.table(group = label, n = sum(idx),
             effect = est[["estimate"]], se = est[["std.err"]],
             lower = est[["estimate"]] - 1.96 * est[["std.err"]],
             upper = est[["estimate"]] + 1.96 * est[["std.err"]])
}

# Placeholder subgroups: swap in your team's final choices (e.g. insurance)
res <- rbind(
  sub_ate("All patients", rep(TRUE, nrow(dat))),
  sub_ate("Age < 65",     dat$Z_age < 65),
  sub_ate("Age 65+",      dat$Z_age >= 65),
  sub_ate("Female",       dat$Z_sex == 0),
  sub_ate("Male",         dat$Z_sex == 1),
  sub_ate("Medical",      dat$adm %in% "med"),
  sub_ate("Surgical",     dat$adm %in% "surg"),
  sub_ate("Medicare",     dat$insurance %in% "Medicare"),
  sub_ate("Not Medicare", !is.na(dat$insurance) & dat$insurance != "Medicare")
)
print(res, digits = 2)

# Forest plot: effect with CI for each group (saved as an image)
png("forest_plot.png", width = 1600, height = 1000, res = 200)
par(mar = c(5, 9, 2, 2))
k <- rev(seq_len(nrow(res)))
plot(res$effect, k, xlim = range(c(res$lower, res$upper)), yaxt = "n", pch = 19,
     xlab = "Effect of BMI > 25 on death (risk difference)", ylab = "")
axis(2, at = k, labels = res$group, las = 1)
segments(res$lower, k, res$upper, k)
abline(v = 0, lty = 2)
dev.off()

# Is the effect different between Medicare and not? (difference with 95% CI)
a <- res[group == "Medicare"]; b <- res[group == "Not Medicare"]
diff <- a$effect - b$effect
se_diff <- sqrt(a$se^2 + b$se^2)
cat("Medicare minus Not Medicare:", round(diff, 3),
    "[", round(diff - 1.96 * se_diff, 3), ",", round(diff + 1.96 * se_diff, 3), "]\n")