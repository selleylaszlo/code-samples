# BINÁRIS KLASSZIFIKÁCIÓ KIÉRTÉKELÉSE: ROC-AUC, YOUDEN J ÉS PR-AUC
library(pROC)

# Beállítások
adatok <- adathalmaz_neve
celvaltozo <- "y"
magyarazo_valtozok <- c("x1", "x2", "x3")
tanito_arany <- 0.7
C_FP <- 1
C_FN <- 10
kvintilisek <- 5

# Rétegzett tanító/teszt felosztás
szukseges <- c(celvaltozo, magyarazo_valtozok)
kl_adat <- adatok[complete.cases(adatok[, szukseges]), szukseges]
y_mind <- as.numeric(kl_adat[[celvaltozo]])
idx1 <- which(y_mind == 1); idx0 <- which(y_mind == 0)

set.seed(42)
tr_idx <- c(sample(idx1, round(tanito_arany * length(idx1))),
            sample(idx0, round(tanito_arany * length(idx0))))
tr_adat <- kl_adat[tr_idx, ]; te_adat <- kl_adat[-tr_idx, ]
y_tr <- as.numeric(tr_adat[[celvaltozo]]); y_te <- as.numeric(te_adat[[celvaltozo]])

# Modell becslése és predikciók
logit_mod <- glm(reformulate(magyarazo_valtozok, response = celvaltozo), data = tr_adat, family = binomial)
p_tr <- as.numeric(predict(logit_mod, newdata = tr_adat, type = "response"))
p_te <- as.numeric(predict(logit_mod, newdata = te_adat, type = "response"))

# ROC-AUC, PR-AUC és Youden-küszöb (tanítóról)
roc_tr <- roc(y_tr, p_tr, quiet = TRUE)
c_youden <- as.numeric(coords(roc_tr, "best", best.method = "youden", ret = "threshold")[1, 1])
c_koltseg <- C_FP / (C_FP + C_FN)

roc_te <- roc(y_te, p_te, quiet = TRUE)
ci_delong <- as.numeric(ci.auc(roc_te, method = "delong"))
ord <- order(p_te, decreasing = TRUE)
y_ord <- y_te[ord]
pr_auc <- mean(cumsum(y_ord)[y_ord == 1] / which(y_ord == 1))

# Kalibráció (Brier-felbontás) és PSI
pi_te <- mean(y_te)
brier <- mean((p_te - y_te)^2)
sav <- cut(p_te, breaks = sort(unique(c(0, as.numeric(quantile(p_te, seq(0.1, 0.9, 0.1))), 1))), include.lowest = TRUE)
ng <- as.numeric(table(sav))
res <- sum(ng * (as.numeric(tapply(y_te, sav, mean)) - pi_te)^2) / length(y_te)
rel <- sum(ng * (as.numeric(tapply(p_te, sav, mean)) - as.numeric(tapply(y_te, sav, mean)))^2) / length(y_te)

b_psi <- sort(unique(c(0, as.numeric(quantile(p_tr, seq(0.1, 0.9, 0.1))), 1)))
p1 <- pmax(as.numeric(prop.table(table(cut(p_tr, b_psi, include.lowest = TRUE)))), 1e-6)
p2 <- pmax(as.numeric(prop.table(table(cut(p_te, b_psi, include.lowest = TRUE)))), 1e-6)
psi <- sum((p2 - p1) * log(p2 / p1))

print(round(c(Teszt_n = length(y_te), Prevalencia = pi_te, ROC_AUC = ci_delong[2],
              CI_Also = ci_delong[1], CI_Felso = ci_delong[3], PR_AUC = pr_auc,
              Brier = brier, UNC = pi_te * (1 - pi_te), RES = res, REL = rel, PSI = psi), 4))

# Küszöbök összehasonlítása a tesztmintán
kuszobok <- c(Alap_0.50 = 0.50, Youden = c_youden, Koltseg = c_koltseg)
kuszob_tabla <- do.call(rbind, lapply(names(kuszobok), function(nev) {
  c_v <- kuszobok[[nev]]; yhat <- as.integer(p_te >= c_v)
  TP <- sum(yhat == 1 & y_te == 1); FP <- sum(yhat == 1 & y_te == 0)
  FN <- sum(yhat == 0 & y_te == 1); TN <- sum(yhat == 0 & y_te == 0)
  sens <- TP / (TP + FN); spec <- TN / (TN + FP); prec <- TP / (TP + FP)
  mcc <- (TP * TN - FP * FN) / sqrt((TP + FP) * (TP + FN) * (TN + FP) * (TN + FN))
  data.frame(Kuszob_nev = nev, c = round(c_v, 4), TP = TP, FP = FP, FN = FN, TN = TN,
             Sens = round(sens, 3), Spec = round(spec, 3), Prec = round(prec, 3),
             F1 = round(2 * prec * sens / (prec + sens), 3),
             BalAcc = round((sens + spec) / 2, 3), MCC = round(mcc, 3),
             Lift = round(prec / pi_te, 2), Osszkar = FP * C_FP + FN * C_FN)
}))
print(kuszob_tabla, row.names = FALSE)

# Kvintilis Lift-tábla
kv <- cut(rank(-p_te, ties.method = "first"), breaks = kvintilisek, labels = paste0("Top_", 1:kvintilisek))
kv_n <- as.numeric(table(kv)); kv_pos <- as.numeric(tapply(y_te, kv, sum))
lift_tabla <- data.frame(
  Sav = levels(kv), N = kv_n, Pozitiv = kv_pos,
  Arany_pct = round(kv_pos / kv_n * 100, 1),
  Kum_Gain_pct = round(cumsum(kv_pos) / sum(y_te) * 100, 1),
  Kum_Lift = round((cumsum(kv_pos) / cumsum(kv_n)) / pi_te, 2)
)
print(lift_tabla, row.names = FALSE)

# Diagnosztikai ábrák
plot(roc_te, main = "ROC-görbe (tesztminta)")
plot(cumsum(y_ord) / sum(y_te), cumsum(y_ord) / seq_along(y_ord), type = "l",
     xlab = "Recall", ylab = "Precizitás", main = "Precision-Recall görbe")
abline(h = pi_te, lty = 2)
plot(roc_te$thresholds, roc_te$sensitivities, type = "l", xlim = c(0, 1),
     xlab = "Küszöb (c)", ylab = "Mutató", main = "Szenzitivitás és Specificitás")
lines(roc_te$thresholds, roc_te$specificities, col = "red")
abline(v = c(c_youden, c_koltseg), lty = c(2, 3))
