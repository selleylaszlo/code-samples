# OAXACA–BLINDER DEKOMPOZÍCIÓ

library(oaxaca)

# Beállítások
adatok <- adathalmaz_neve
celvaltozo <- "celvaltozo_neve"
csoportvaltozo <- "csoportvaltozo_neve"
magyarazo_valtozok <- c("valtozonev1", "valtozonev2", "valtozonev3", "valtozonev4")
normalizalt_dummyk <- c()
referencia_suly <- -2
bootstrap_R <- 100

# Adatok és formula
osszes <- unique(c(celvaltozo, csoportvaltozo, magyarazo_valtozok, normalizalt_dummyk))
ob_adat <- adatok[complete.cases(adatok[, osszes]), osszes]
f_alap <- paste(celvaltozo, "~", paste(magyarazo_valtozok, collapse = " + "), "|", csoportvaltozo)
f_str <- paste(c(f_alap, paste(normalizalt_dummyk, collapse = " + ")[length(normalizalt_dummyk) > 0]), collapse = " | ")

# Dekompozíció futtatása
set.seed(123)
ob <- oaxaca(formula = as.formula(f_str), data = ob_adat, R = bootstrap_R)
s_idx <- which(abs(ob$twofold$overall[, "group.weight"] - referencia_suly) < 1e-6)
ov <- ob$twofold$overall[s_idx, ]
y_diff <- ob$y$y.diff

# Teljes felbontás
teljes_tabla <- data.frame(
  Komponens = c("A átlag", "B átlag", "Különbség (A-B)", "Magyarázott", "Nem magyarázott"),
  Ertek = round(c(ob$y$y.A, ob$y$y.B, y_diff, ov["coef(explained)"], ov["coef(unexplained)"]), 4),
  SE = round(c(NA, NA, NA, ov["se(explained)"], ov["se(unexplained)"]), 4),
  p = round(c(NA, NA, NA,
              2 * (1 - pnorm(abs(ov["coef(explained)"] / ov["se(explained)"]))),
              2 * (1 - pnorm(abs(ov["coef(unexplained)"] / ov["se(unexplained)"])))), 4),
  Arany_pct = round(c(NA, NA, 100, ov["coef(explained)"] / y_diff * 100, ov["coef(unexplained)"] / y_diff * 100), 1)
)
print(teljes_tabla, row.names = FALSE)

# Változónkénti felbontás
vm <- ob$twofold$variables[[s_idx]]
reszletes <- data.frame(
  Valtozo = rownames(vm),
  Magy_koef = round(vm[, "coef(explained)"], 4),
  Magy_p = round(2 * (1 - pnorm(abs(vm[, "coef(explained)"] / vm[, "se(explained)"]))), 4),
  Magy_pct = round(vm[, "coef(explained)"] / y_diff * 100, 1),
  NemMagy_koef = round(vm[, "coef(unexplained)"], 4),
  NemMagy_p = round(2 * (1 - pnorm(abs(vm[, "coef(unexplained)"] / vm[, "se(unexplained)"]))), 4),
  NemMagy_pct = round(vm[, "coef(unexplained)"] / y_diff * 100, 1),
  row.names = NULL
)
print(reszletes, row.names = FALSE)
