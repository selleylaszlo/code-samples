# K-KÖZÉP (K-MEANS) KLASZTERELEMZÉS

library(cluster)

# Beállítások
adatok <- adathalmaz_neve
klaszter_valtozok <- c("valtozonev1", "valtozonev2", "valtozonev3", "valtozonev4")
max_k <- 8
klaszterek_szama <- 3

# Adatok standardizálása
teljes_sorok <- complete.cases(adatok[, klaszter_valtozok])
adat_eredeti <- adatok[teljes_sorok, klaszter_valtozok]
adat_std <- scale(adat_eredeti)
tav_mat <- dist(adat_std, method = "euclidean")

# Klaszterszám keresése
set.seed(123)
wss <- sapply(1:max_k, function(k) kmeans(adat_std, centers = k, nstart = 25)$tot.withinss)
sil <- c(NA, sapply(2:max_k, function(k) {
  mean(silhouette(kmeans(adat_std, centers = k, nstart = 25)$cluster, tav_mat)[, 3])
}))
print(data.frame(k = 1:max_k, WSS = round(wss, 2), Sziluett = round(sil, 3)), row.names = FALSE)

# Könyök és sziluett görbék
plot(1:max_k, wss, type = "b", pch = 19, xlab = "k", ylab = "WSS", main = "Könyökmódszer")
plot(2:max_k, sil[2:max_k], type = "b", pch = 19, xlab = "k", ylab = "Átlagos sziluett", main = "Sziluett-görbe")

# Végleges klaszterezés
set.seed(123)
km_vegleges <- kmeans(adat_std, centers = klaszterek_szama, nstart = 25)
km_klaszter <- km_vegleges$cluster

sil_km <- silhouette(km_klaszter, tav_mat)
print(c(Atlagos_sziluett = round(mean(sil_km[, 3]), 3)))
plot(sil_km, col = 1:klaszterek_szama, border = NA, main = "Sziluett-ábra (K-means)")

# Klaszterek 2D ábrája
dim2d <- prcomp(adat_std)$x[, 1:2]
plot(dim2d[, 1], dim2d[, 2], col = km_klaszter, pch = 19,
     xlab = "Standardizált 1. dimenzió", ylab = "Standardizált 2. dimenzió",
     main = paste0("Klaszterek eloszlása (k = ", klaszterek_szama, ")"))
legend("bottomright", legend = paste0(1:klaszterek_szama, ". klaszter"),
       col = 1:klaszterek_szama, pch = 19, bty = "n")

# Klaszterméretek és átlagok
print(data.frame(Klaszter = 1:klaszterek_szama, Db = km_vegleges$size,
                 Pct = round(km_vegleges$size / sum(km_vegleges$size) * 100, 1)), row.names = FALSE)
print(round(km_vegleges$centers, 2))
print(round(aggregate(adat_eredeti, by = list(Klaszter = km_klaszter), FUN = mean), 2), row.names = FALSE)

# ANOVA táblázat
anova_df <- do.call(rbind, lapply(klaszter_valtozok, function(v) {
  m <- summary(aov(adat_eredeti[[v]] ~ factor(km_klaszter)))[[1]]
  data.frame(Valtozo = v, F_ertek = round(m$`F value`[1], 3), p_ertek = round(m$`Pr(>F)`[1], 4))
}))
print(anova_df[order(-anova_df$F_ertek), ], row.names = FALSE)

# Visszaírás adatokba
adatok$Klaszter_Kmeans <- NA
adatok$Klaszter_Kmeans[teljes_sorok] <- km_klaszter
