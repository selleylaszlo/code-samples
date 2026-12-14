# KOINTEGRÁCIÓ ÉS HIBAKIIGAZÍTÓ MODELL (VECM)
library(urca)

# Beállítások
adatok <- adathalmaz_neve
valtozok <- c("y1", "y2")
K_lag <- 2
rang <- 1

# Adatok előkészítése
vecm_adat <- adatok[complete.cases(adatok[, valtozok]), valtozok]

# Egységgyök-tesztek (ADF)
print(summary(ur.df(vecm_adat[[1]], type = "drift", selectlags = "AIC")))
print(summary(ur.df(vecm_adat[[2]], type = "drift", selectlags = "AIC")))

# Engle-Granger kétlépcsős próba
eg_f <- as.formula(paste(valtozok[1], "~", valtozok[2]))
eg_mod <- lm(eg_f, data = vecm_adat)
print(summary(eg_mod))
print(summary(ur.df(residuals(eg_mod), type = "none", selectlags = "AIC")))

# Johansen kointegrációs teszt
jo_trace <- ca.jo(vecm_adat, type = "trace", ecdet = "const", K = K_lag)
print(summary(jo_trace))

# VECM becslése és felezési idő
vecm_mod <- cajorls(jo_trace, r = rang)
print(summary(vecm_mod$rlm))
print(round(vecm_mod$beta, 4))

alpha_1 <- coef(vecm_mod$rlm)["ect1", 1]
print(c(Alpha_1 = round(alpha_1, 4), Felezesi_ido = round(log(0.5) / log(1 + alpha_1), 2)))

# Egyensúlyi hibatag ábrája
plot(residuals(eg_mod), type = "l", ylab = "ECT", main = "Hosszú távú egyensúlyi hibatag")
abline(h = 0, lty = 2)
