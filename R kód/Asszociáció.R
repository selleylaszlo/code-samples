# ASSZOCIÁCIÓVIZSGÁLAT: KHI-NÉGYZET ÉS CRAMÉR-FÉLE V

# Beállítások
adatok <- adathalmaz_neve
valtozo_1 <- "valtozonev1"
valtozo_2 <- "valtozonev2"

# Kereszttábla előkészítése
teljes <- complete.cases(adatok[, c(valtozo_1, valtozo_2)])
tabla <- table(as.factor(adatok[[valtozo_1]][teljes]), as.factor(adatok[[valtozo_2]][teljes]))
names(dimnames(tabla)) <- c(valtozo_1, valtozo_2)

# Khi-négyzet és Cramér V
chi <- suppressWarnings(chisq.test(tabla, correct = FALSE))
cramer_v <- sqrt(as.numeric(chi$statistic) / (sum(tabla) * (min(dim(tabla)) - 1)))

# Eredmények kiírása
print(addmargins(tabla))
print(round(prop.table(tabla, margin = 1) * 100, 1))
print(chi)
print(c(Cramer_V = round(cramer_v, 3)))
