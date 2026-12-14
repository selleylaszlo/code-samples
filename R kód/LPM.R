# LINEÁRIS VALÓSZÍNŰSÉGI MODELL (LPM)

library(lmtest)
library(sandwich)

# Beállítások
adatok <- adathalmaz_neve
celvaltozo <- "celvaltozo_neve"
magyarazo_valtozok <- c("valtozonev1", "valtozonev2", "valtozonev3", "valtozonev4")
kategorialis_valtozok <- c("valtozonev4")
interakciok <- c()
kuszob_alap <- 0.50

# Adatok előkészítése
osszes <- unique(c(celvaltozo, magyarazo_valtozok, kategorialis_valtozok))
lpm_adat <- adatok[complete.cases(adatok[, osszes]), osszes, drop = FALSE]
lpm_adat[[celvaltozo]] <- as.numeric(as.factor(lpm_adat[[celvaltozo]])) - 1
for (kv in kategorialis_valtozok) lpm_adat[[kv]] <- as.factor(lpm_adat[[kv]])
modell_formula <- as.formula(paste(celvaltozo, "~", paste(c(magyarazo_valtozok, interakciok), collapse = " + ")))

# LPM becslés (HC3)
lpm <- lm(modell_formula, data = lpm_adat)
lpm_sum <- summary(lpm)
hc3 <- vcovHC(lpm, type = "HC3")
koef <- coeftest(lpm, vcov = hc3)
ci <- coefci(lpm, vcov = hc3)

print(data.frame(
  Valtozo = rownames(koef), Beta = round(koef[, 1], 4), Pp_hatas = round(koef[, 1] * 100, 2),
  SE_HC3 = round(koef[, 2], 4), p_HC3 = round(koef[, 4], 4),
  CI95_also = round(ci[, 1], 4), CI95_felso = round(ci[, 2], 4), row.names = NULL
), row.names = FALSE)

# Modelljóság és [0,1] határok
y <- lpm_adat[[celvaltozo]]
p_hat <- fitted(lpm)
print(c(R2 = round(lpm_sum$r.squared, 4), Korr_R2 = round(lpm_sum$adj.r.squared, 4),
        Brier = round(mean((p_hat - y)^2), 4), Kint_pct = round(mean(p_hat < 0 | p_hat > 1) * 100, 1),
        p_alatt = sum(p_hat < 0), p_felett = sum(p_hat > 1)))

# Klasszifikáció és Youden-küszöb
n1 <- sum(y == 1); n0 <- sum(y == 0)
auc <- (sum(rank(p_hat)[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
ord <- order(p_hat, decreasing = TRUE)
dupl <- duplicated(p_hat[ord], fromLast = TRUE)
tpr <- c(0, cumsum(y[ord] == 1)[!dupl] / n1, 1)
fpr <- c(0, cumsum(y[ord] == 0)[!dupl] / n0, 1)
kuszobok <- c(Inf, p_hat[ord][!dupl], -Inf)
opt_idx <- which.max(tpr - fpr)
opt_kuszob <- kuszobok[opt_idx]

metrika <- function(thr) {
  yp <- ifelse(p_hat >= thr, 1, 0)
  TP <- sum(y == 1 & yp == 1); TN <- sum(y == 0 & yp == 0)
  FP <- sum(y == 0 & yp == 1); FN <- sum(y == 1 & yp == 0)
  sens <- TP / (TP + FN); spec <- TN / (TN + FP); prec <- TP / (TP + FP)
  c(round(thr, 3), round((TP + TN) / length(y) * 100, 1), round(sens * 100, 1),
    round(spec * 100, 1), round(2 * prec * sens / (prec + sens), 3))
}

print(addmargins(table(Valos = y, Becsult_alap = ifelse(p_hat >= kuszob_alap, 1, 0))))
print(addmargins(table(Valos = y, Becsult_youden = ifelse(p_hat >= opt_kuszob, 1, 0))))
print(c(AUC = round(auc, 4)))
print(data.frame(
  Mutato = c("Küszöb", "Accuracy (%)", "Szenzitivitás (%)", "Specificitás (%)", "F1"),
  Alap = metrika(kuszob_alap), Youden = metrika(opt_kuszob)
), row.names = FALSE)

# ROC-görbe rajzolása
plot(fpr, tpr, type = "l", lwd = 2, xlab = "1 - Specificitás", ylab = "Szenzitivitás",
     main = sprintf("ROC-görbe (AUC = %.3f)", auc))
abline(0, 1, lty = 2)
points(fpr[opt_idx], tpr[opt_idx], pch = 19, col = "red")
