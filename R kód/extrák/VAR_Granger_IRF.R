# VEKTOR-AUTOREGRESSZIÓ (VAR), GRANGER-OKSÁG ÉS IRF
library(vars)

# Beállítások
adatok <- adathalmaz_neve
valtozok <- c("y1", "y2", "y3")
max_lag <- 8
irf_horizont <- 12
sokkolt <- "y1"
valaszolo <- "y2"

# Adatok előkészítése
var_adat <- adatok[complete.cases(adatok[, valtozok]), valtozok]

# Késleltetés kiválasztása és becslés
lag_val <- VARselect(var_adat, lag.max = max_lag, type = "const")
print(lag_val$selection)
p_opt <- as.numeric(lag_val$selection["SC(n)"])

var_mod <- VAR(var_adat, p = p_opt, type = "const")
print(summary(var_mod))

# Stabilitás és diagnosztika
print(c(Max_modulus = round(max(roots(var_mod, modulus = TRUE)), 4)))
print(serial.test(var_mod, lags.pt = 12, type = "PT.asymptotic"))
print(arch.test(var_mod, lags.multi = 5))
print(normality.test(var_mod))

# Granger-okság
print(causality(var_mod, cause = sokkolt)$Granger)

# Ortogonalizált IRF és FEVD
irf_mod <- irf(var_mod, impulse = sokkolt, response = valaszolo, n.ahead = irf_horizont, ortho = TRUE, boot = TRUE, runs = 500)
print(irf_mod)
print(fevd(var_mod, n.ahead = irf_horizont))

# IRF ábra
plot(irf_mod)
