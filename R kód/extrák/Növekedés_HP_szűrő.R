# NÖVEKEDÉSI RÁTÁK, BÁZISHATÁS ÉS HP-SZŰRŐ

# Beállítások
adatok <- adathalmaz_neve
ertek_oszlop <- "ertek"
kezdet <- c(2015, 1)
frekvencia <- 4
hp_lambda <- 1600

# Növekedési ráták
y <- as.numeric(adatok[[ertek_oszlop]])
y <- y[!is.na(y)]
n <- length(y)
y_ts <- ts(y, start = kezdet, frequency = frekvencia)

mom_r <- y / c(NA, y[-n]) - 1
saar_r <- (1 + mom_r)^frekvencia - 1
yoy_r <- y / c(rep(NA, frekvencia), y[1:(n - frekvencia)]) - 1

ev <- floor(as.numeric(time(y_ts)) + 1e-6)
ytd_kum <- ave(y, ev, FUN = cumsum)
ytd_r <- ytd_kum / c(rep(NA, frekvencia), ytd_kum[1:(n - frekvencia)]) - 1
cagr <- (y[n] / y[1])^(frekvencia / (n - 1)) - 1

# Bázishatás felbontása
yoy_l1 <- c(NA, yoy_r[-n])
mom_ls <- c(rep(NA, frekvencia), mom_r[1:(n - frekvencia)])
delta_yoy <- yoy_r - yoy_l1
aktualis_hatas <- (1 + yoy_l1) / (1 + mom_ls) * mom_r
bazishatas <- -(1 + yoy_l1) / (1 + mom_ls) * mom_ls

# Hodrick-Prescott trendszűrés
D <- diff(diag(n), differences = 2)
hp_trend <- as.numeric(solve(diag(n) + hp_lambda * crossprod(D), y))
hp_ciklus_pct <- (y - hp_trend) / hp_trend * 100

# Eredménytábla
eredmeny <- data.frame(
  Ido = round(as.numeric(time(y_ts)), 2),
  Ertek = round(y, 2),
  MoM_pct = round(mom_r * 100, 2),
  SAAR_pct = round(saar_r * 100, 2),
  YoY_pct = round(yoy_r * 100, 2),
  YTD_pct = round(ytd_r * 100, 2),
  Delta_YoY = round(delta_yoy * 100, 2),
  Aktualis_hatas = round(aktualis_hatas * 100, 2),
  Bazishatas = round(bazishatas * 100, 2),
  HP_Trend = round(hp_trend, 2),
  HP_Ciklus_pct = round(hp_ciklus_pct, 2)
)
print(tail(eredmeny, 16), row.names = FALSE)
print(c(CAGR_pct = round(cagr * 100, 2)))

# Ábrák
plot(y_ts, ylab = ertek_oszlop, main = "Idősor és HP-trend")
lines(ts(hp_trend, start = kezdet, frequency = frekvencia), col = "red", lwd = 2)
plot(ts(hp_ciklus_pct, start = kezdet, frequency = frekvencia), ylab = "Ciklus (%)", main = "HP-ciklus (kibocsátási rés)")
abline(h = 0, lty = 2)
