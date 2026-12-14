# STACIONARITÁS, ARIMA ÉS ETS ELŐREJELZÉS
library(forecast)
library(urca)

# Beállítások
adatok <- adathalmaz_neve
ertek_oszlop <- "ertek"
kezdet <- c(2015, 1)
frekvencia <- 12
teszt_hossz <- 12

# Adatok előkészítése
y <- as.numeric(adatok[[ertek_oszlop]])
y <- y[!is.na(y)]
n <- length(y)
y_ts <- ts(y, start = kezdet, frequency = frekvencia)
train_ts <- subset(y_ts, end = n - teszt_hossz)
test_ts <- subset(y_ts, start = n - teszt_hossz + 1)

# Stacionaritás (ADF és KPSS)
print(summary(ur.df(y_ts, type = "trend", selectlags = "AIC")))
print(summary(ur.kpss(y_ts, type = "tau")))
print(summary(ur.df(diff(y_ts), type = "drift", selectlags = "AIC")))
print(summary(ur.kpss(diff(y_ts), type = "mu")))

# Modellek becslése (ARIMA, ETS, SNaive)
fit_arima <- auto.arima(train_ts, stepwise = FALSE, approximation = FALSE)
fit_ets <- ets(train_ts)
print(summary(fit_arima))
print(summary(fit_ets))

# Maradékdiagnosztika (Ljung-Box)
print(Box.test(residuals(fit_arima), lag = frekvencia * 2, type = "Ljung-Box", fitdf = length(coef(fit_arima))))
print(Box.test(residuals(fit_ets), lag = frekvencia * 2, type = "Ljung-Box"))

# Előrejelzés és pontossági verseny
fc_arima <- forecast(fit_arima, h = teszt_hossz)
fc_ets <- forecast(fit_ets, h = teszt_hossz)
fc_snaive <- snaive(train_ts, h = teszt_hossz)

print(accuracy(fc_arima, test_ts))
print(accuracy(fc_ets, test_ts))
print(accuracy(fc_snaive, test_ts))

# Diebold-Mariano próba
e_arima <- as.numeric(test_ts) - as.numeric(fc_arima$mean)
e_ets <- as.numeric(test_ts) - as.numeric(fc_ets$mean)
print(dm.test(e_arima, e_ets, h = 1))

# Ábrák
acf(diff(y_ts), main = "Differenciált ACF")
pacf(diff(y_ts), main = "Differenciált PACF")
plot(fc_arima, main = "ARIMA előrejelzés vs. tény")
lines(test_ts, col = "red", lwd = 2)
