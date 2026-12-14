# KLASZTEREK PROFILOZÁSA

# Beállítások
adatok <- adathalmaz_neve
klaszter_oszlop <- "Klaszter_Kmeans"
tobbi_numerikus <- c("tobbi_num_valtozo1", "tobbi_num_valtozo2", "tobbi_num_valtozo3")
tobbi_kategorialis <- c("tobbi_kat_valtozo1", "tobbi_kat_valtozo2")

# Numerikus profilozás
atlagok <- aggregate(adatok[, tobbi_numerikus, drop = FALSE],
                     by = list(Klaszter = adatok[[klaszter_oszlop]]),
                     FUN = function(x) mean(x, na.rm = TRUE))
print(round(atlagok, 2), row.names = FALSE)

anova_df <- do.call(rbind, lapply(tobbi_numerikus, function(v) {
  m <- summary(aov(adatok[[v]] ~ factor(adatok[[klaszter_oszlop]])))[[1]]
  data.frame(Valtozo = v, F_ertek = round(m$`F value`[1], 3), p_ertek = round(m$`Pr(>F)`[1], 4))
}))
print(anova_df[order(-anova_df$F_ertek), ], row.names = FALSE)

# Kategoriális profilozás
for (k in tobbi_kategorialis) {
  tabla <- table(Klaszter = adatok[[klaszter_oszlop]], Kategoria = adatok[[k]])
  print(tabla)
  print(round(prop.table(tabla, margin = 1) * 100, 1))
  print(suppressWarnings(chisq.test(tabla)))
}
