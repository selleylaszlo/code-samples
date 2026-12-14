# VEGYES KAPCSOLAT: H2, H ÉS ANOVA

# Beállítások
adatok <- adathalmaz_neve
csoport_valtozo <- "csoport_valtozonev"
numerikus_valtozo <- "numerikus_valtozonev"

# Adatok előkészítése
teljes <- complete.cases(adatok[, c(csoport_valtozo, numerikus_valtozo)])
g <- as.factor(adatok[[csoport_valtozo]][teljes])
y <- as.numeric(adatok[[numerikus_valtozo]][teljes])

# Csoportstatisztikák
csoport_tabla <- data.frame(
  Csoport = levels(g),
  Letszam = as.numeric(tapply(y, g, length)),
  Atlag = round(as.numeric(tapply(y, g, mean)), 2),
  Median = round(as.numeric(tapply(y, g, median)), 2),
  Szoras = round(as.numeric(tapply(y, g, sd)), 2)
)
print(csoport_tabla, row.names = FALSE)

# H2, H és ANOVA
anova_res <- summary(aov(y ~ g))
anova_tab <- anova_res[[1]]
H2 <- anova_tab$`Sum Sq`[1] / sum(anova_tab$`Sum Sq`)
H <- sqrt(H2)

print(c(Foatlag = round(mean(y), 2), H2 = round(H2, 4), H = round(H, 4)))
print(anova_res)
