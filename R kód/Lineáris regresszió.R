# LINEÁRIS REGRESSZIÓ (OLS ÉS HC3 ROBUSZTUS HIBÁK)

library(car)
library(lmtest)
library(sandwich)

# Beállítások
adatok <- adathalmaz_neve
celvaltozo <- "celvaltozo_neve"
celvaltozo_log <- FALSE
magyarazo_valtozok <- c("valtozonev1", "valtozonev2", "valtozonev3", "valtozonev4")
kategorialis_valtozok <- c("valtozonev4")
interakciok <- c()
negyzetes_valtozok <- c()

# Adatok előkészítése
osszes <- unique(c(celvaltozo, magyarazo_valtozok, kategorialis_valtozok))
reg_adat <- adatok[complete.cases(adatok[, osszes]), osszes, drop = FALSE]
for (kv in kategorialis_valtozok) reg_adat[[kv]] <- as.factor(reg_adat[[kv]])
reg_adat <- reg_adat[!celvaltozo_log | reg_adat[[celvaltozo]] > 0, , drop = FALSE]

y_tag <- c(celvaltozo, paste0("log(", celvaltozo, ")"))[1 + celvaltozo_log]
jobb <- c(magyarazo_valtozok, sprintf("I(%s^2)", negyzetes_valtozok), interakciok)
modell_formula <- as.formula(paste(y_tag, "~", paste(jobb, collapse = " + ")))

# Modell becslése
ols <- lm(modell_formula, data = reg_adat)
ols_sum <- summary(ols)
koef_ols <- ols_sum$coefficients
koef_hc3 <- coeftest(ols, vcov = vcovHC(ols, type = "HC3"))
ci_ols <- confint(ols)

X_mat <- model.matrix(ols)[, -1, drop = FALSE]
y_vec <- model.response(model.frame(ols))
beta_std <- c(NA, coef(ols)[-1] * (apply(X_mat, 2, sd) / sd(y_vec)))

eredmeny <- data.frame(
  Valtozo = rownames(koef_ols),
  B = round(koef_ols[, "Estimate"], 4), Beta_std = round(beta_std, 3),
  SE_OLS = round(koef_ols[, "Std. Error"], 4), p_OLS = round(koef_ols[, "Pr(>|t|)"], 4),
  SE_HC3 = round(koef_hc3[, "Std. Error"], 4), p_HC3 = round(koef_hc3[, "Pr(>|t|)"], 4),
  CI95_also = round(ci_ols[, 1], 4), CI95_felso = round(ci_ols[, 2], 4), row.names = NULL
)
print(eredmeny, row.names = FALSE)

# Modelljóság
f_s <- ols_sum$fstatistic
f_p <- pf(f_s[1], f_s[2], f_s[3], lower.tail = FALSE)
josag <- data.frame(
  Mutato = c("R2", "Korrigált R2", "F-próba", "F p-érték", "SEE", "RMSE", "AIC", "BIC"),
  Ertek = c(round(ols_sum$r.squared, 4), round(ols_sum$adj.r.squared, 4), round(f_s[1], 3),
            round(f_p, 4), round(ols_sum$sigma, 4), round(sqrt(mean(residuals(ols)^2)), 4),
            round(AIC(ols), 2), round(BIC(ols), 2))
)
print(josag, row.names = FALSE)

# Multikollinearitás (VIF)
v_mat <- as.matrix(vif(ols))
v_vals <- v_mat[, ncol(v_mat)]^(1 + (ncol(v_mat) > 1))
print(data.frame(Valtozo = rownames(v_mat), VIF = round(v_vals, 2), row.names = NULL), row.names = FALSE)
