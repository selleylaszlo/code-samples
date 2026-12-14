# DINAMIKUS VISZONYSZÁMOK: BÁZIS- ÉS LÁNCINDEXEK

# Beállítások
adatok <- adathalmaz_neve
ido_oszlop <- "ido_valtozo"
nyers_oszlop <- "nyers_valtozo"
bazis_oszlop <- "bazis_valtozo"
lanc_oszlop <- "lanc_valtozo"
bemenet_szazalekban <- TRUE
valasztott_bazis_ido <- 2020
uj_bazis_ido <- 2023
ismert_ido <- 2022
ismert_ertek <- 150000

# Adatok rendezése
adatok <- adatok[order(adatok[[ido_oszlop]]), ]
n <- nrow(adatok)
to_arany <- function(x) x / (100^bemenet_szazalekban)

# Nyersből indexek
y <- as.numeric(adatok[[nyers_oszlop]])
bazis_idx <- which(adatok[[ido_oszlop]] == valasztott_bazis_ido)[1]

adatok$Bazis_pct <- round((y / y[bazis_idx]) * 100, 2)
adatok$Lanc_pct <- round(c(NA, y[-1] / y[-n]) * 100, 2)
atlagos_lanc <- (y[n] / y[1])^(1 / (n - 1))

print(adatok[, c(ido_oszlop, nyers_oszlop, "Bazis_pct", "Lanc_pct")], row.names = FALSE)
print(c(Atlagos_lanc_pct = round(atlagos_lanc * 100, 2), Atlagos_valtozas_pct = round((atlagos_lanc - 1) * 100, 2)))

# Bázisból láncindex
B <- to_arany(as.numeric(adatok[[bazis_oszlop]]))
adatok$Lanc_bazisbol_pct <- round(c(NA, B[-1] / B[-n]) * 100, 2)
print(adatok[, c(ido_oszlop, bazis_oszlop, "Lanc_bazisbol_pct")], row.names = FALSE)

# Láncból bázisindex
L <- to_arany(as.numeric(adatok[[lanc_oszlop]]))
bazis_elsohoz <- cumprod(ifelse(is.na(L), 1, L))
adatok$Bazis_lancbol_pct <- round((bazis_elsohoz / bazis_elsohoz[bazis_idx]) * 100, 2)
L_erv <- L[!is.na(L)]
atlagos_L <- prod(L_erv)^(1 / length(L_erv))

print(adatok[, c(ido_oszlop, lanc_oszlop, "Bazis_lancbol_pct")], row.names = FALSE)
print(c(Atlagos_L_pct = round(atlagos_L * 100, 2), Atlagos_L_valtozas_pct = round((atlagos_L - 1) * 100, 2)))

# Bázisváltás
uj_idx <- which(adatok[[ido_oszlop]] == uj_bazis_ido)[1]
adatok$Bazis_uj_pct <- round((B / B[uj_idx]) * 100, 2)
print(adatok[, c(ido_oszlop, bazis_oszlop, "Bazis_uj_pct")], row.names = FALSE)

# Nyers visszaszámolása
ismert_idx <- which(adatok[[ido_oszlop]] == ismert_ido)[1]
adatok$Nyers_bazisbol <- round(ismert_ertek * (B / B[ismert_idx]), 2)
adatok$Nyers_lancbol <- round(ismert_ertek * (bazis_elsohoz / bazis_elsohoz[ismert_idx]), 2)
print(adatok[, c(ido_oszlop, "Nyers_bazisbol", "Nyers_lancbol")], row.names = FALSE)
