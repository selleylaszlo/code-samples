# ÖSSZETETT INDEXEK: LASPEYRES, PAASCHE, FISHER

# Beállítások
adatok <- adathalmaz_neve
termek_oszlop <- "termek_valtozo"
p0_oszlop <- "bazis_ar_valtozo"
q0_oszlop <- "bazis_mennyiseg_valtozo"
p1_oszlop <- "targy_ar_valtozo"
q1_oszlop <- "targy_mennyiseg_valtozo"

# Adatok előkészítése
szukseges <- c(termek_oszlop, p0_oszlop, q0_oszlop, p1_oszlop, q1_oszlop)
idx_adat <- adatok[complete.cases(adatok[, szukseges]), szukseges]
p0 <- as.numeric(idx_adat[[p0_oszlop]]); q0 <- as.numeric(idx_adat[[q0_oszlop]])
p1 <- as.numeric(idx_adat[[p1_oszlop]]); q1 <- as.numeric(idx_adat[[q1_oszlop]])

# Fő forgalomösszegek
V0 <- sum(p0 * q0); V1 <- sum(p1 * q1)
V10 <- sum(p1 * q0); V01 <- sum(p0 * q1)

# Egyedi indexek
egyedi_tabla <- data.frame(
  Termek = idx_adat[[termek_oszlop]],
  Ertek_0 = round(p0 * q0, 2), Ertek_1 = round(p1 * q1, 2),
  Arindex_pct = round((p1 / p0) * 100, 1),
  Volumenindex_pct = round((q1 / q0) * 100, 1),
  Ertekindex_pct = round(((p1 * q1) / (p0 * q0)) * 100, 1)
)
print(egyedi_tabla, row.names = FALSE)

# Összetett indexek
Iv <- V1 / V0
Ip_L <- V10 / V0; Ip_P <- V1 / V01; Ip_F <- sqrt(Ip_L * Ip_P)
Iq_L <- V01 / V0; Iq_P <- V1 / V10; Iq_F <- sqrt(Iq_L * Iq_P)

ertekek <- c(Iv, Ip_L, Ip_P, Ip_F, Iq_L, Iq_P, Iq_F)
osszefoglalo <- data.frame(
  Index = c("Iv", "Ip Laspeyres", "Ip Paasche", "Ip Fisher", "Iq Laspeyres", "Iq Paasche", "Iq Fisher"),
  Aranyszam = round(ertekek, 4),
  Szazalek = round(ertekek * 100, 2),
  Valtozas_pct = round((ertekek - 1) * 100, 2)
)
print(osszefoglalo, row.names = FALSE)

# Abszolút változás felbontása
dV <- V1 - V0
absz_ertek <- c(dV, V10 - V0, V1 - V10, V1 - V01, V01 - V0)
absz_tabla <- data.frame(
  Komponens = c("Teljes (V1-V0)", "A) Árhatás (q0)", "A) Volumenhatás (p1)", "B) Árhatás (q1)", "B) Volumenhatás (p0)"),
  Ertek = round(absz_ertek, 2),
  Arany_pct = round((absz_ertek / dV) * 100, 1)
)
print(absz_tabla, row.names = FALSE)
