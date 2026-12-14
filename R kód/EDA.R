# FELTÁRÓ ADATELEMZÉS (EDA)

library(psych)

# Beállítások
adatok <- adathalmaz_neve
id_oszlopok <- c("id_valtozo")
kategoria_kent_kezelendo <- c("kod_valtozonev")

# Adatok szétválogatása
elemzendo <- adatok[, setdiff(names(adatok), id_oszlopok), drop = FALSE]
for (k in intersect(kategoria_kent_kezelendo, names(elemzendo))) elemzendo[[k]] <- as.factor(elemzendo[[k]])

num_nevek <- names(elemzendo)[sapply(elemzendo, is.numeric)]
kat_nevek <- names(elemzendo)[sapply(elemzendo, function(x) is.factor(x) || is.character(x) || is.logical(x))]

# Áttekintés és NA-tábla
print(c(Sorok = nrow(adatok), Oszlopok = ncol(elemzendo),
        Duplikalt = sum(duplicated(adatok)), Teljes_sorok = sum(complete.cases(elemzendo))))

attekintes <- data.frame(
  Valtozo = names(elemzendo),
  Tipus = sapply(elemzendo, function(x) class(x)[1]),
  Egyedi = sapply(elemzendo, function(x) length(unique(x[!is.na(x)]))),
  NA_db = colSums(is.na(elemzendo)),
  NA_pct = round(colMeans(is.na(elemzendo)) * 100, 1),
  row.names = NULL
)
print(attekintes[order(-attekintes$NA_db), ], row.names = FALSE)

# Numerikus leírók
num_leiro <- do.call(rbind, lapply(num_nevek, function(v) {
  xv <- elemzendo[[v]][!is.na(elemzendo[[v]])]
  q <- quantile(xv, c(0.25, 0.50, 0.75))
  iqr <- q[3] - q[1]; s <- sd(xv)
  data.frame(
    Valtozo = v, n = length(xv), Atlag = round(mean(xv), 2), SD = round(s, 2),
    Min = round(min(xv), 2), Q1 = round(q[1], 2), Median = round(q[2], 2),
    Q3 = round(q[3], 2), Max = round(max(xv), 2),
    Ferdeseg = round(mean(((xv - mean(xv)) / s)^3), 2),
    Outlier_db = sum(xv < q[1] - 1.5 * iqr | xv > q[3] + 1.5 * iqr), row.names = NULL
  )
}))
print(num_leiro, row.names = FALSE)

# Kategoriális leírók
kat_leiro <- do.call(rbind, lapply(kat_nevek, function(v) {
  xv <- elemzendo[[v]][!is.na(elemzendo[[v]])]
  tab <- sort(table(xv), decreasing = TRUE)
  data.frame(
    Valtozo = v, n = length(xv), Szintek = length(tab),
    Modusz = names(tab)[1],
    Modusz_pct = round(as.numeric(tab[1]) / length(xv) * 100, 1),
    row.names = NULL
  )
}))
print(kat_leiro, row.names = FALSE)

for (v in kat_nevek) {
  tab <- sort(table(elemzendo[[v]], useNA = "ifany"), decreasing = TRUE)
  print(data.frame(Valtozo = v, Kategoria = names(tab), Db = as.numeric(tab),
                   Pct = round(as.numeric(prop.table(tab)) * 100, 1)), row.names = FALSE)
}

# Korrelációk és pontdiagram-mátrix
num_aktiv <- num_nevek[sapply(elemzendo[, num_nevek, drop = FALSE], function(x) sd(x, na.rm = TRUE) > 0)]
num_adat <- elemzendo[, num_aktiv, drop = FALSE]
print(round(cor(num_adat, use = "pairwise.complete.obs", method = "pearson"), 3))
print(round(cor(num_adat, use = "pairwise.complete.obs", method = "spearman"), 3))
pairs.panels(
  num_adat[, 1:min(10, ncol(num_adat)), drop = FALSE],
  ellipses = FALSE,
  smooth = TRUE,
  lm = FALSE,
  pch = 20
)
