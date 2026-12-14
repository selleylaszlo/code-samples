# KVANTILIS REGRESSZIÓ

library(quantreg)

# Beállítások
adatok <- adathalmaz_neve
celvaltozo <- "celvaltozo_neve"
magyarazo_valtozok <- c("valtozonev1", "valtozonev2", "valtozonev3")
kvantilisek <- seq(0.05, 0.95, by = 0.05)
teszt_tau_1 <- 0.10
teszt_tau_2 <- 0.90
se_mod <- "nid"

# Adatok és formula
osszes <- c(celvaltozo, magyarazo_valtozok)
qr_adat <- adatok[complete.cases(adatok[, osszes]), osszes]
modell_formula <- as.formula(paste(celvaltozo, "~", paste(magyarazo_valtozok, collapse = " + ")))

# Modell becslése
set.seed(123)
qr_modell <- rq(modell_formula, tau = kvantilisek, data = qr_adat)
qr_sum <- summary(qr_modell, se = se_mod)
ols_modell <- lm(modell_formula, data = qr_adat)

eredmeny_tabla <- do.call(rbind, lapply(seq_along(kvantilisek), function(i) {
  k <- as.data.frame(qr_sum[[i]]$coefficients)
  data.frame(
    Tau = kvantilisek[i], Valtozo = rownames(k),
    Beta = round(k$Value, 4), SE = round(k$`Std. Error`, 4),
    CI_also = round(k$Value - 1.96 * k$`Std. Error`, 4),
    CI_felso = round(k$Value + 1.96 * k$`Std. Error`, 4),
    p_ertek = round(k$`Pr(>|t|)`, 4), row.names = NULL
  )
}))
print(eredmeny_tabla, row.names = FALSE)

# Együtthatók ábrázolása
plot(qr_sum, parm = magyarazo_valtozok, xlab = "Kvantilis (tau)", ylab = "Együttható")

# Különbségteszt
rq_1 <- rq(modell_formula, tau = teszt_tau_1, data = qr_adat)
rq_2 <- rq(modell_formula, tau = teszt_tau_2, data = qr_adat)
print(anova(rq_1, rq_2, joint = TRUE))
print(anova(rq_1, rq_2, joint = FALSE))

# Pseudo-R2 számítása
qr_null <- rq(as.formula(paste(celvaltozo, "~ 1")), tau = kvantilisek, data = qr_adat)
pseudo_r2 <- data.frame(Tau = kvantilisek, Pseudo_R2 = round(1 - (qr_modell$rho / qr_null$rho), 4))
print(pseudo_r2, row.names = FALSE)
print(c(OLS_R2 = round(summary(ols_modell)$r.squared, 4)))
