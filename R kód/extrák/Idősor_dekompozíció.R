# IDŐSOR-DEKOMPOZÍCIÓ ÉS SZEZONÁLIS KIIGAZÍTÁS (STL)

# Beállítások
adatok <- adathalmaz_neve
ertek_oszlop <- "ertek"
munkanap_oszlop <- "munkanap_elt"
husvet_oszlop <- "husvet_dummy"
kezdet <- c(2015, 1)
frekvencia <- 12
s_ablak <- 13

# Naptárhatás-korrekció
y <- as.numeric(adatok[[ertek_oszlop]])
mn <- as.numeric(adatok[[munkanap_oszlop]])
hu <- as.numeric(adatok[[husvet_oszlop]])
ts_nyers <- ts(y, start = kezdet, frequency = frekvencia)

cal_mod <- lm(y ~ mn + hu + factor(cycle(ts_nyers)))
y_cal <- y - coef(cal_mod)["mn"] * mn - coef(cal_mod)["hu"] * hu
ts_cal <- ts(y_cal, start = kezdet, frequency = frekvencia)

# Robusztus STL-dekompozíció
stl_mod <- stl(ts_cal, s.window = s_ablak, robust = TRUE)
T_komp <- stl_mod$time.series[, "trend"]
S_komp <- stl_mod$time.series[, "seasonal"]
R_komp <- stl_mod$time.series[, "remainder"]
ts_sa <- ts_cal - S_komp

# Varianciaarányok és erősségi mutatók
F_S <- max(0, 1 - var(R_komp) / var(S_komp + R_komp))
F_T <- max(0, 1 - var(R_komp) / var(T_komp + R_komp))
print(c(
  Var_Trend_pct = round(var(T_komp) / var(y_cal) * 100, 1),
  Var_Szezon_pct = round(var(S_komp) / var(y_cal) * 100, 1),
  Var_Maradek_pct = round(var(R_komp) / var(y_cal) * 100, 1),
  Szezonalitas_ero_FS = round(F_S, 3),
  Trend_ero_FT = round(F_T, 3)
))

# Átlagos szezonális profil
szezon_profil <- tapply(S_komp, cycle(ts_cal), mean)
print(round(szezon_profil, 3))

# Diagnosztikai ábrák
plot(stl_mod, main = "STL dekompozíció")
plot(ts_cal, col = "gray60", ylab = ertek_oszlop, main = "Nyers vs. szezonálisan kiigazított (SA)")
lines(ts_sa, col = "blue", lwd = 2)
