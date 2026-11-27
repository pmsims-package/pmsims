suppressMessages({library(synthpop); library(mlbench)})
data("BreastCancer"); d <- na.omit(BreastCancer); d$Id <- NULL
d$Class <- as.integer(d$Class == "malignant")
d[] <- lapply(d, function(x) if (is.factor(x)) as.numeric(as.character(x)) else x)
cat("real rows:", nrow(d), "cols:", ncol(d), "\n")
for (k in c(1e5, 1e6)) {
  g0 <- gc(reset = TRUE)
  t <- system.time(s <- syn(d, k = k, print.flag = FALSE, minnumlevels = 2, seed = 1))
  g1 <- gc()
  cat(sprintf("k=%g: %.1fs elapsed, object %.0f MB, peak Vcells %.0f MB\n", k, t[["elapsed"]],
      object.size(s$syn) / 2^20, g1[2, 6]))
}
# Fidelity check: glm AUC on real vs synthetic
auc <- function(y, p) { r <- rank(p); n1 <- sum(y); (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (as.numeric(n1) * (length(y) - n1)) }
syn_d <- s$syn; syn_d$Class <- as.integer(as.character(syn_d$Class))
f_real <- glm(Class ~ ., data = d, family = binomial)
idx <- sample(nrow(syn_d), 2e5)
f_syn <- glm(Class ~ ., data = syn_d[idx, ], family = binomial)
cat("in-sample AUC real:", round(auc(d$Class, fitted(f_real)), 4), "\n")
test <- syn_d[-idx, ][1:1e5, ]
cat("synthetic-trained AUC on synthetic test:", round(auc(test$Class, predict(f_syn, test)), 4), "\n")
cat("synthetic-trained AUC on real data:", round(auc(d$Class, predict(f_syn, d)), 4), "\n")
cat("prevalence real/syn:", round(mean(d$Class), 3), round(mean(syn_d$Class), 3), "\n")
cat("duplicates of real rows in synthetic (%):", round(100 * mean(duplicated(rbind(d, syn_d[1:1e5, ]))[-(1:nrow(d))]), 1), "\n")
