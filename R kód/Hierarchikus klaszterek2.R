# HIERARCHIKUS KLASZTERELEMZÉS

library(cluster)

# Beállítások
adatok <- adathalmaz_neve
klaszter_valtozok <- c("valtozonev1", "valtozonev2", "valtozonev3", "valtozonev4")
klaszterek_szama <- 3
osszekapcsolas <- "ward.D2"
tavolsag_tipus <- "euclidean"

# Adatok standardizálása
teljes_sorok <- complete.cases(adatok[, klaszter_valtozok])
adat_eredeti <- adatok[teljes_sorok, klaszter_valtozok]
adat_std <- scale(adat_eredeti)

# Klaszterezés futtatása
tav_mat <- dist(adat_std, method = tavolsag_tipus)
hc <- hclust(tav_mat, method = osszekapcsolas)

# Összevonási tábla
osszevonasi_tabla <- data.frame(
  Lepes = seq_along(hc$height),
  K1 = hc$merge[, 1], K2 = hc$merge[, 2],
  Tavolsag = round(hc$height, 3),
  Ugras = round(c(NA, diff(hc$height)), 3)
)
print(tail(osszevonasi_tabla, 15), row.names = FALSE)

# Dendrogram rajzolása
plot(hc, labels = FALSE, hang = -1, main = paste("Dendrogram:", osszekapcsolas), xlab = "", ylab = "Távolság")
rect.hclust(hc, k = klaszterek_szama, border = "red")

# Klaszterek és sziluett
hc_klaszter <- cutree(hc, k = klaszterek_szama)
meret <- table(hc_klaszter)
print(data.frame(Klaszter = names(meret), Db = as.numeric(meret), Pct = round(as.numeric(prop.table(meret)) * 100, 1)), row.names = FALSE)

sil_hc <- silhouette(hc_klaszter, tav_mat)
print(c(Atlagos_sziluett = round(mean(sil_hc[, 3]), 3)))
plot(sil_hc, col = 1:klaszterek_szama, border = NA, main = "Sziluett-ábra (HC)")

# Klaszterek 2D ábrája
dim2d <- prcomp(adat_std)$x[, 1:2]
plot(dim2d[, 1], dim2d[, 2], col = hc_klaszter, pch = 19,
     xlab = "Standardizált 1. dimenzió", ylab = "Standardizált 2. dimenzió",
     main = paste0("Klaszterek eloszlása (k = ", klaszterek_szama, ")"))
legend("bottomright", legend = paste0(1:klaszterek_szama, ". klaszter"),
       col = 1:klaszterek_szama, pch = 19, bty = "n")

# Klaszterátlagok és ANOVA
print(round(aggregate(adat_eredeti, by = list(Klaszter = hc_klaszter), FUN = mean), 2), row.names = FALSE)
print(round(aggregate(as.data.frame(adat_std), by = list(Klaszter = hc_klaszter), FUN = mean), 2), row.names = FALSE)

anova_df <- do.call(rbind, lapply(klaszter_valtozok, function(v) {
  m <- summary(aov(adat_eredeti[[v]] ~ factor(hc_klaszter)))[[1]]
  data.frame(Valtozo = v, F_ertek = round(m$`F value`[1], 3), p_ertek = round(m$`Pr(>F)`[1], 4))
}))
print(anova_df[order(-anova_df$F_ertek), ], row.names = FALSE)

# Visszaírás adatokba
adatok$Klaszter_HC <- NA
adatok$Klaszter_HC[teljes_sorok] <- hc_klaszter
