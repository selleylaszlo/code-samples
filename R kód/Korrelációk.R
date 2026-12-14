# PEARSON ÉS SPEARMAN KORRELÁCIÓK

# Beállítások
adatok <- adathalmaz_neve
valtozo_x <- "valtozonev1"
valtozo_y <- "valtozonev2"
korrelacios_valtozok <- c("valtozonev1", "valtozonev2", "valtozonev3", "valtozonev4")

# Páros korreláció
teljes <- complete.cases(adatok[, c(valtozo_x, valtozo_y)])
x <- as.numeric(adatok[[valtozo_x]][teljes])
y <- as.numeric(adatok[[valtozo_y]][teljes])

p_teszt <- cor.test(x, y, method = "pearson")
s_teszt <- cor.test(x, y, method = "spearman", exact = FALSE)

paros_tabla <- data.frame(
  Modszer = c("Pearson (r)", "Spearman (rho)"),
  Egyutthato = round(c(p_teszt$estimate, s_teszt$estimate), 4),
  R2_pct = c(round(as.numeric(p_teszt$estimate)^2 * 100, 1), NA),
  CI95 = c(sprintf("[%.3f; %.3f]", p_teszt$conf.int[1], p_teszt$conf.int[2]), NA),
  p_ertek = round(c(p_teszt$p.value, s_teszt$p.value), 4)
)
print(paros_tabla, row.names = FALSE)

# Korrelációs és p-érték mátrix
korr_matrix <- function(df, metodus) {
  k <- ncol(df); nevek <- colnames(df)
  r_mat <- matrix(1, k, k, dimnames = list(nevek, nevek))
  p_mat <- matrix(0, k, k, dimnames = list(nevek, nevek))
  for (i in seq_len(k)) for (j in seq_len(k)) {
    t_res <- suppressWarnings(cor.test(df[[i]], df[[j]], method = metodus, exact = FALSE))
    r_mat[i, j] <- t_res$estimate; p_mat[i, j] <- t_res$p.value
  }
  list(r = round(r_mat, 3), p = round(p_mat, 4))
}

mat_adat <- as.data.frame(lapply(adatok[, korrelacios_valtozok, drop = FALSE], as.numeric))
pearson_mat <- korr_matrix(mat_adat, "pearson")
spearman_mat <- korr_matrix(mat_adat, "spearman")

print(pearson_mat$r); print(pearson_mat$p)
print(spearman_mat$r); print(spearman_mat$p)
