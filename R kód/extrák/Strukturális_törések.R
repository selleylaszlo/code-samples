# STRUKTURÁLIS TÖRÉSEK (CHOW, QUANDT-ANDREWS, BAI-PERRON)
library(strucchange)
library(sandwich)
library(lmtest)

# Beállítások
adatok <- adathalmaz_neve
ertek_oszlop <- "ertek"
kezdet <- c(2010, 1)
frekvencia <- 4
torespont_idx <- 41
min_szegmens <- 0.15

# Adatok előkészítése
y <- as.numeric(adatok[[ertek_oszlop]])
y <- y[!is.na(y)]
n <- length(y)
y_ts <- ts(y, start = kezdet, frequency = frekvencia)
df <- data.frame(y = y, t = seq_len(n), D = as.integer(seq_len(n) >= torespont_idx))

# Ismert töréspont: Chow-teszt és HC3 interakció
print(sctest(y ~ t, data = df, type = "Chow", point = torespont_idx))
chow_ols <- lm(y ~ t * D, data = df)
print(coeftest(chow_ols, vcov = vcovHC(chow_ols, type = "HC3")))

# Ismeretlen egyetlen törés: Quandt-Andrews
qa_fs <- Fstats(y ~ t, data = df, from = min_szegmens)
print(sctest(qa_fs, type = "supF"))
print(sctest(qa_fs, type = "aveF"))
print(sctest(qa_fs, type = "expF"))

# Többszörös töréspontok: Bai-Perron
bp <- breakpoints(y ~ t, data = df, h = min_szegmens)
print(summary(bp))
print(confint(bp))

# Szegmentált regresszió
df$szegmens <- breakfactor(bp)
szeg_mod <- lm(y ~ szegmens / t - 1, data = df)
print(summary(szeg_mod))

# Ábrák
plot(qa_fs, main = "Quandt-Andrews F-statisztikák")
plot(bp, main = "Bai-Perron BIC és RSS")
plot(y_ts, ylab = ertek_oszlop, main = "Szegmentált trendillesztés")
lines(ts(fitted(szeg_mod), start = kezdet, frequency = frekvencia), col = "blue", lwd = 2)
