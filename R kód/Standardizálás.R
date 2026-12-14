# KITAGAWA-FÉLE STANDARDIZÁLÁS

# Beállítások
adatok <- adathalmaz_neve
celvaltozo <- "celvaltozo_neve"
csoportvaltozo <- "csoportvaltozo_neve"
csoport_1 <- "targycsoport_erteke"
csoport_0 <- "baziscsoport_erteke"
standardizalo_valtozok <- c("valtozonev1", "valtozonev2")

# Cellák kialakítása
osszes <- c(celvaltozo, csoportvaltozo, standardizalo_valtozok)
k_adat <- adatok[adatok[[csoportvaltozo]] %in% c(csoport_1, csoport_0), osszes]
k_adat <- k_adat[complete.cases(k_adat), ]
k_adat$Cella <- apply(k_adat[, standardizalo_valtozok, drop = FALSE], 1, paste, collapse = " | ")

g1 <- k_adat[k_adat[[csoportvaltozo]] == csoport_1, ]
g0 <- k_adat[k_adat[[csoportvaltozo]] == csoport_0, ]

stat_1 <- data.frame(Cella = names(tapply(g1[[celvaltozo]], g1$Cella, mean)),
                     n1 = as.numeric(tapply(g1[[celvaltozo]], g1$Cella, length)),
                     y1 = as.numeric(tapply(g1[[celvaltozo]], g1$Cella, mean)))
stat_0 <- data.frame(Cella = names(tapply(g0[[celvaltozo]], g0$Cella, mean)),
                     n0 = as.numeric(tapply(g0[[celvaltozo]], g0$Cella, length)),
                     y0 = as.numeric(tapply(g0[[celvaltozo]], g0$Cella, mean)))

ct <- merge(stat_1, stat_0, by = "Cella")
ct$p1 <- ct$n1 / sum(ct$n1); ct$p0 <- ct$n0 / sum(ct$n0)
ct$p_atlag <- (ct$p1 + ct$p0) / 2; ct$y_atlag <- (ct$y1 + ct$y0) / 2

# Főátlagok és indexek
Y1 <- sum(ct$p1 * ct$y1); Y0 <- sum(ct$p0 * ct$y0)
Y1_std <- sum(ct$p_atlag * ct$y1); Y0_std <- sum(ct$p_atlag * ct$y0)

teljes_kul <- Y1 - Y0
resz_hatas <- sum((ct$y1 - ct$y0) * ct$p_atlag)
ossz_hatas <- sum((ct$p1 - ct$p0) * ct$y_atlag)

Y1_std0 <- sum(ct$p0 * ct$y1); Y0_std1 <- sum(ct$p1 * ct$y0)
fo_idx <- Y1 / Y0
resz_idx <- sqrt((Y1_std0 / Y0) * (Y1 / Y0_std1))
ossz_idx <- sqrt((Y1 / Y1_std0) * (Y0_std1 / Y0))

# Eredmények kiírása
print(data.frame(Csoport = c(csoport_1, csoport_0), Letszam = c(sum(ct$n1), sum(ct$n0)),
                 Nyers = round(c(Y1, Y0), 3), Standardizalt = round(c(Y1_std, Y0_std), 3)), row.names = FALSE)

print(data.frame(
  Komponens = c("Teljes különbség", "Részátlag-hatás", "Összetétel-hatás"),
  Ertek = round(c(teljes_kul, resz_hatas, ossz_hatas), 3),
  Pct = round(c(100, resz_hatas / teljes_kul * 100, ossz_hatas / teljes_kul * 100), 1)
), row.names = FALSE)

idx_vec <- c(fo_idx, resz_idx, ossz_idx)
print(data.frame(
  Index = c("Főátlagindex", "Részátlagindex", "Összetételindex"),
  Aranyszam = round(idx_vec, 4), Szazalek = round(idx_vec * 100, 1)
), row.names = FALSE)
