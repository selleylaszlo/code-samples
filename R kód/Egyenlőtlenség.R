# EGYENLŐTLENSÉGI ÉS KONCENTRÁCIÓS MUTATÓK

# Beállítások
adatok <- adathalmaz_neve
vizsgalt_valtozo <- "valtozonev"
csoportvaltozo <- "csoportvaltozo_neve"

# Adatok szűrése
oszlopok <- c(vizsgalt_valtozo, csoportvaltozo)
egyenl_adat <- adatok[complete.cases(adatok[, oszlopok, drop = FALSE]), oszlopok, drop = FALSE]
x <- as.numeric(egyenl_adat[[vizsgalt_valtozo]])
egyenl_adat <- egyenl_adat[x >= 0, , drop = FALSE]
x <- sort(x[x >= 0])
n <- length(x)
osszeg <- sum(x)

# Alapmutatók és HHI
i <- seq_len(n)
gini <- sum((2 * i - n - 1) * x) / (n * osszeg)
p_kum <- c(0, i / n)
L_kum <- c(0, cumsum(x) / osszeg)

s80_s20 <- (1 - approx(p_kum, L_kum, xout = 0.80)$y) / approx(p_kum, L_kum, xout = 0.20)$y
palma <- (1 - approx(p_kum, L_kum, xout = 0.90)$y) / approx(p_kum, L_kum, xout = 0.40)$y

resz <- x / osszeg
hhi_01 <- sum(resz^2)
hhi_min <- 1 / n
hhi_norm <- (hhi_01 - hhi_min) / (1 - hhi_min)
hhi_10000 <- sum((resz * 100)^2)

alap_tabla <- data.frame(
  Mutato = c("n", "Gini", "S80/S20", "Palma", "HHI (0-1)", "HHI min (1/n)", "Normalizált HHI*", "HHI (0-10000)"),
  Ertek = c(n, round(gini, 4), round(s80_s20, 3), round(palma, 3),
            round(hhi_01, 4), round(hhi_min, 4), round(hhi_norm, 4), round(hhi_10000, 1))
)
print(alap_tabla, row.names = FALSE)

# Lorenz-görbe
plot(p_kum * 100, L_kum * 100, type = "l", lwd = 2,
     xlab = "Népesség halmozott aránya (%)", ylab = "Érték halmozott aránya (%)",
     main = paste0("Lorenz-görbe (Gini = ", round(gini, 3), ")"))
abline(0, 1, lty = 2)

# Theil-index felbontása
x_pos <- as.numeric(egyenl_adat[[vizsgalt_valtozo]])[as.numeric(egyenl_adat[[vizsgalt_valtozo]]) > 0]
mu <- mean(x_pos)
T_teljes <- mean((x_pos / mu) * log(x_pos / mu))
L_teljes <- mean(log(mu / x_pos))

csop <- as.factor(egyenl_adat[[csoportvaltozo]][as.numeric(egyenl_adat[[vizsgalt_valtozo]]) > 0])
N_pos <- length(x_pos)
csop_df <- do.call(rbind, lapply(levels(csop), function(g) {
  xg <- x_pos[csop == g]; mug <- mean(xg)
  data.frame(pg = length(xg) / N_pos, sg = sum(xg) / sum(x_pos), mug = mug,
             Tg = mean((xg / mug) * log(xg / mug)), Lg = mean(log(mug / xg)))
}))
T_within <- sum(csop_df$sg * csop_df$Tg)
T_between <- sum(csop_df$sg * log(csop_df$mug / mu))
L_within <- sum(csop_df$pg * csop_df$Lg)
L_between <- sum(csop_df$pg * log(mu / csop_df$mug))

theil_tabla <- data.frame(
  Komponens = c("Teljes", "Between", "Within"),
  Theil_T = round(c(T_teljes, T_between, T_within), 4),
  Theil_T_pct = round(c(100, T_between / T_teljes * 100, T_within / T_teljes * 100), 1),
  Theil_L = round(c(L_teljes, L_between, L_within), 4),
  Theil_L_pct = round(c(100, L_between / L_teljes * 100, L_within / L_teljes * 100), 1)
)
print(theil_tabla, row.names = FALSE)
