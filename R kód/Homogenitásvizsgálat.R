# HOMOGENITÁSVIZSGÁLAT (KATEGORIÁLIS)

# Beállítások
adatok <- adathalmaz_neve
csoport_valtozo <- "csoport_valtozonev"
kat_valtozo <- "kategorialis_valtozonev"

# Kereszttábla előkészítése
teljes <- complete.cases(adatok[, c(csoport_valtozo, kat_valtozo)])
tabla <- table(Csoport = as.factor(adatok[[csoport_valtozo]][teljes]),
               Kategoria = as.factor(adatok[[kat_valtozo]][teljes]))

# Khi-négyzet és Cramér V
chi <- suppressWarnings(chisq.test(tabla, correct = FALSE))
cramer_v <- sqrt(as.numeric(chi$statistic) / (sum(tabla) * (min(dim(tabla)) - 1)))

# Eredmények kiírása
print(addmargins(tabla))
print(round(prop.table(tabla, margin = 1) * 100, 1))
print(round(chi$expected, 2))
print(round(chi$stdres, 2))
print(chi)
print(c(Cramer_V = round(cramer_v, 3)))
