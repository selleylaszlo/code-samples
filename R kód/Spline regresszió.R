# LINEÁRIS SPLINE REGRESSZIÓ (SZEGMENTÁLT OLS ÉS HC3)

library(car)
library(lmtest)
library(sandwich)

# Beállítások
adatok <- adathalmaz_neve
celvaltozo <- "celvaltozo_neve"
celvaltozo_log <- FALSE
spline_valtozo <- "valtozonev1"
csomopontok <- c(30, 50)
magyarazo_valtozok <- c("valtozonev2", "valtozonev3", "valtozonev4")
kategorialis_valtozok <- c("valtozonev4")

# Adatok előkészítése
alap_x <- unique(c(spline_valtozo, magyarazo_valtozok))
osszes <- unique(c(celvaltozo, alap_x, kategorialis_valtozok))
reg_adat <- adatok[complete.cases(adatok[, osszes]), osszes, drop = FALSE]
for (kv in kategorialis_valtozok) reg_adat[[kv]] <- as.factor(reg_adat[[kv]])
reg_adat <- reg_adat[!celvaltozo_log | reg_adat[[celvaltozo]] > 0, , drop = FALSE]

spline_oszlopok <- paste0(spline_valtozo, "_knot_", seq_along(csomopontok))
for (i in seq_along(csomopontok)) {
  reg_adat[[spline_oszlopok[i]]] <- pmax(0, reg_adat[[spline_valtozo]] - csomopontok[i])
}

y_tag <- c(celvaltozo, paste0("log(", celvaltozo, ")"))[1 + celvaltozo_log]
alap_f <- reformulate(alap_x, response = y_tag)
spline_f <- reformulate(c(alap_x, spline_oszlopok), response = y_tag)

# Modellek becslése
ols_alap <- lm(alap_f, data = reg_adat)
ols_spline <- lm(spline_f, data = reg_adat)
sp_sum <- summary(ols_spline)
koef <- sp_sum$coefficients
koef_hc3 <- coeftest(ols_spline, vcov = vcovHC(ols_spline, type = "HC3"))
ci_sp <- confint(ols_spline)

X_mat <- model.matrix(ols_spline)[, -1, drop = FALSE]
y_vec <- model.response(model.frame(ols_spline))
beta_std <- c(NA, coef(ols_spline)[-1] * (apply(X_mat, 2, sd) / sd(y_vec)))

eredmeny <- data.frame(
  Valtozo = rownames(koef),
  B = round(koef[, "Estimate"], 4), Beta_std = round(beta_std, 3),
  SE_OLS = round(koef[, "Std. Error"], 4), p_OLS = round(koef[, "Pr(>|t|)"], 4),
  SE_HC3 = round(koef_hc3[, "Std. Error"], 4), p_HC3 = round(koef_hc3[, "Pr(>|t|)"], 4),
  CI95_also = round(ci_sp[, 1], 4), CI95_felso = round(ci_sp[, 2], 4), row.names = NULL
)
print(eredmeny, row.names = FALSE)

# Szakaszonkénti meredekségek
hatarok <- c(-Inf, csomopontok, Inf)
szakasz_b <- cumsum(coef(ols_spline)[c(spline_valtozo, spline_oszlopok)])
szakasz_tabla <- data.frame(
  Szakasz = paste0("(", head(hatarok, -1), ", ", tail(hatarok, -1), "]"),
  Meredekseg = round(as.numeric(szakasz_b), 4)
)
print(szakasz_tabla, row.names = FALSE)

# Modellösszehasonlítás és csomópont-próba
osszehas <- data.frame(
  Modell = c("Lineáris OLS", "Lineáris spline"),
  R2 = round(c(summary(ols_alap)$r.squared, sp_sum$r.squared), 4),
  Korr_R2 = round(c(summary(ols_alap)$adj.r.squared, sp_sum$adj.r.squared), 4),
  RMSE = round(c(sqrt(mean(residuals(ols_alap)^2)), sqrt(mean(residuals(ols_spline)^2))), 4),
  AIC = round(c(AIC(ols_alap), AIC(ols_spline)), 2),
  BIC = round(c(BIC(ols_alap), BIC(ols_spline)), 2)
)
print(osszehas, row.names = FALSE)
print(waldtest(ols_alap, ols_spline, vcov = vcovHC(ols_spline, type = "HC3")))

# Spline illesztés ábrája
x_racs <- seq(min(reg_adat[[spline_valtozo]]), max(reg_adat[[spline_valtozo]]), length.out = 200)
grid_adat <- reg_adat[rep(1, 200), , drop = FALSE]
num_oszlop <- setdiff(names(reg_adat)[sapply(reg_adat, is.numeric)], c(celvaltozo, spline_valtozo, spline_oszlopok))
for (nv in num_oszlop) grid_adat[[nv]] <- mean(reg_adat[[nv]])
grid_adat[[spline_valtozo]] <- x_racs
for (i in seq_along(csomopontok)) grid_adat[[spline_oszlopok[i]]] <- pmax(0, x_racs - csomopontok[i])

plot(reg_adat[[spline_valtozo]], y_vec, pch = 19, col = "gray65",
     xlab = spline_valtozo, ylab = y_tag, main = "Lineáris spline regresszió")
lines(x_racs, predict(ols_spline, newdata = grid_adat), col = "blue", lwd = 2)
abline(v = csomopontok, lty = 2, col = "red")
