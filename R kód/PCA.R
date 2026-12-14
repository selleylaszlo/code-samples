# FŐKOMPONENS-ELEMZÉS (PCA)

library(psych)

# Beállítások
adatok <- adathalmaz_neve
pca_valtozok <- c("valtozonev1", "valtozonev2", "valtozonev3", "valtozonev4", "valtozonev5")
komponensek_szama <- 2
forgatasi_mod <- "varimax"

# Adatok előkészítése
teljes_sorok <- complete.cases(adatok[, pca_valtozok])
pca_adat <- adatok[teljes_sorok, pca_valtozok]

# Alkalmassági tesztek
print(KMO(pca_adat))
print(cortest.bartlett(cor(pca_adat), n = nrow(pca_adat)))

# Sajátértékek és Scree plot
teljes_pca <- principal(pca_adat, nfactors = length(pca_valtozok), rotate = "none")
lambdak <- teljes_pca$values
var_pct <- (lambdak / sum(lambdak)) * 100
print(data.frame(
  Komponens = paste0("PC", seq_along(lambdak)),
  Sajatertek = round(lambdak, 3),
  Var_pct = round(var_pct, 2),
  Kum_pct = round(cumsum(var_pct), 2)
), row.names = FALSE)

plot(seq_along(lambdak), lambdak, type = "b", pch = 19, xaxt = "n",
     xlab = "Főkomponens", ylab = "Sajátérték", main = "Scree Plot")
axis(1, at = seq_along(lambdak), labels = paste0("PC", seq_along(lambdak)))
abline(h = 1, col = "red", lty = 2)

# Végleges PCA
vegleges_pca <- principal(pca_adat, nfactors = komponensek_szama, rotate = forgatasi_mod, scores = TRUE)
print(vegleges_pca$loadings, cutoff = 0, sort = TRUE)
print(data.frame(Valtozo = names(vegleges_pca$communality), h2 = round(vegleges_pca$communality, 3)), row.names = FALSE)
print(round(vegleges_pca$Vaccounted, 3))

# Pontszámok visszaírása
uj_nevek <- paste0("PC", 1:komponensek_szama)
adatok[, uj_nevek] <- NA
adatok[teljes_sorok, uj_nevek] <- vegleges_pca$scores
