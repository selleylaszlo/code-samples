# DIFFERENCE-IN-DIFFERENCES (DiD)
library(fixest)
library(lmtest)
library(sandwich)

# Beállítások
adatok <- adathalmaz_neve
celvaltozo <- "y"
kezelt_valtozo <- "kezelt"
utana_valtozo <- "utana"
egyseg_id <- "egyseg_id"
ido_valtozo <- "ev"
ref_ido <- 2020
kontrollok <- c()

# Adatok előkészítése
szukseges <- c(celvaltozo, kezelt_valtozo, utana_valtozo, egyseg_id, ido_valtozo, kontrollok)
did_adat <- adatok[complete.cases(adatok[, szukseges]), szukseges]
did_adat$kezelve <- did_adat[[kezelt_valtozo]] * did_adat[[utana_valtozo]]

# Csoportátlagok (2x2)
atlag_f <- as.formula(paste(celvaltozo, "~", kezelt_valtozo, "+", utana_valtozo))
print(aggregate(atlag_f, data = did_adat, FUN = mean))

# Klasszikus 2x2 DiD és klaszterezett SE
did_f <- reformulate(c(paste0(kezelt_valtozo, " * ", utana_valtozo), kontrollok), response = celvaltozo)
did_2x2 <- lm(did_f, data = did_adat)
vc_klaszter <- vcovCL(did_2x2, cluster = did_adat[[egyseg_id]])
print(coeftest(did_2x2, vcov = vc_klaszter))

# TWFE DiD modell
twfe_f <- as.formula(paste0(
  celvaltozo, " ~ ", paste(c("kezelve", kontrollok), collapse = " + "),
  " | ", egyseg_id, " + ", ido_valtozo
))
twfe_mod <- feols(twfe_f, data = did_adat, cluster = egyseg_id)
print(summary(twfe_mod))

# Dinamikus DiD (Event Study)
es_tag <- paste0("i(", ido_valtozo, ", ", kezelt_valtozo, ", ref = ", ref_ido, ")")
es_f <- as.formula(paste0(
  celvaltozo, " ~ ", paste(c(es_tag, kontrollok), collapse = " + "),
  " | ", egyseg_id, " + ", ido_valtozo
))
es_mod <- feols(es_f, data = did_adat, cluster = egyseg_id)
print(coeftable(es_mod))

# Event study ábra
iplot(es_mod, main = "Dinamikus DiD (Event Study)")
