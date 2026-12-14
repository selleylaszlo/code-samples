# LOGIT ÉS PROBIT REGRESSZIÓ

library(lmtest)
library(sandwich)
library(marginaleffects)

# Beállítások
adatok <- adathalmaz_neve
celvaltozo <- "celvaltozo_neve"
magyarazo_valtozok <- c("valtozonev1", "valtozonev2", "valtozonev3", "valtozonev4")
kategorialis_valtozok <- c("valtozonev4")
interakciok <- c()
kuszob_alap <- 0.50

# Adatok előkészítése
osszes <- unique(c(celvaltozo, magyarazo_valtozok, kategorialis_valtozok))
bin_adat <- adatok[complete.cases(adatok[, osszes]), osszes, drop = FALSE]
bin_adat[[celvaltozo]] <- as.numeric(as.factor(bin_adat[[celvaltozo]])) - 1
for (kv in kategorialis_valtozok) bin_adat[[kv]] <- as.factor(bin_adat[[kv]])
modell_formula <- as.formula(paste(celvaltozo, "~", paste(c(magyarazo_valtozok, interakciok), collapse = " + ")))

# Logit és Probit becslés
logit_mod <- glm(modell_formula, data = bin_adat, family = binomial(link = "logit"))
probit_mod <- glm(modell_formula, data = bin_adat, family = binomial(link = "probit"))
vcov_l <- vcovHC(logit_mod, type = "HC3")
vcov_p <- vcovHC(probit_mod, type = "HC3")
kl <- coeftest(logit_mod, vcov = vcov_l)
kp <- coeftest(probit_mod, vcov = vcov_p)

print(data.frame(
  Valtozo = rownames(kl),
  Logit_B = round(kl[, 1], 4), Logit_SE = round(kl[, 2], 4), Logit_p = round(kl[, 4], 4),
  Probit_B = round(kp[, 1], 4), Probit_SE = round(kp[, 2], 4), Probit_p = round(kp[, 4], 4),
  row.names = NULL
), row.names = FALSE)

# Odds Ratio (Logit)
ci_l <- exp(coefci(logit_mod, vcov = vcov_l))
print(data.frame(
  Valtozo = rownames(kl)[-1], OR = round(exp(kl[-1, 1]), 4),
  CI_also = round(ci_l[-1, 1], 4), CI_felso = round(ci_l[-1, 2], 4),
  p = round(kl[-1, 4], 4), row.names = NULL
), row.names = FALSE)

# Átlagos Marginális Hatások (AME)
print(avg_slopes(logit_mod, vcov = vcov_l))
print(avg_slopes(probit_mod, vcov = vcov_p))

# McFadden Pseudo-R2 és Brier
y <- bin_adat[[celvaltozo]]
pl <- fitted(logit_mod); pp <- fitted(probit_mod)
mcf <- function(m) 1 - as.numeric(logLik(m)) / as.numeric(logLik(update(m, . ~ 1)))
auc_fn <- function(y, p) {
  n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(rank(p)[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
print(data.frame(
  Modell = c("Logit", "Probit"),
  McFadden_R2 = round(c(mcf(logit_mod), mcf(probit_mod)), 4),
  Brier = round(c(mean((pl - y)^2), mean((pp - y)^2)), 4),
  AUC = round(c(auc_fn(y, pl), auc_fn(y, pp)), 4)
), row.names = FALSE)

# Klasszifikáció és ROC
cm <- table(Valos = y, Becsult = ifelse(pl >= kuszob_alap, 1, 0))
print(addmargins(cm))
print(c(Accuracy_pct = round(sum(diag(cm)) / sum(cm) * 100, 1),
        Sens_pct = round(cm[2, 2] / sum(cm[2, ]) * 100, 1),
        Spec_pct = round(cm[1, 1] / sum(cm[1, ]) * 100, 1)))

ord <- order(pl, decreasing = TRUE)
tpr <- c(0, cumsum(y[ord] == 1) / sum(y == 1), 1)
fpr <- c(0, cumsum(y[ord] == 0) / sum(y == 0), 1)
plot(fpr, tpr, type = "l", lwd = 2, xlab = "1 - Specificitás", ylab = "Szenzitivitás",
     main = sprintf("ROC-görbe (AUC = %.3f)", auc_fn(y, pl)))
abline(0, 1, lty = 2)
