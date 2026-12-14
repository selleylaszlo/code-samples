# ILLESZKEDÉSVIZSGÁLAT: KHI-NÉGYZET ÉS NORMALITÁS

# Beállítások
adatok <- adathalmaz_neve
kat_valtozo <- "kategorialis_valtozonev"
elmeleti_aranyok <- NULL
folyt_valtozo <- "folytonos_valtozonev"

# Kategoriális illeszkedésvizsgálat
kat_adat <- adatok[[kat_valtozo]][!is.na(adatok[[kat_valtozo]])]
megfigyelt <- table(kat_adat)
k <- length(megfigyelt)
arany <- c(elmeleti_aranyok, rep(1, k))[1:k]
p_elmeleti <- arany / sum(arany)

chi <- suppressWarnings(chisq.test(megfigyelt, p = p_elmeleti))

illeszkedes_tabla <- data.frame(
  Kategoria = names(megfigyelt),
  Megfigyelt_db = as.numeric(megfigyelt),
  Vart_db = round(as.numeric(chi$expected), 2),
  Megfigyelt_pct = round(as.numeric(prop.table(megfigyelt)) * 100, 1),
  Vart_pct = round(p_elmeleti * 100, 1),
  Std_rezidualis = round(as.numeric(chi$stdres), 2)
)
print(illeszkedes_tabla, row.names = FALSE)
print(chi)

# Folytonos normalitásvizsgálat
x <- as.numeric(adatok[[folyt_valtozo]])
x <- x[!is.na(x)]

print(shapiro.test(x))
print(suppressWarnings(ks.test(x, "pnorm", mean = mean(x), sd = sd(x))))
