# PARCIÁLIS REGRESSZIÓS ÁBRA (KONTROLLÁLT KAPCSOLAT)

source("00_tema.R")

# Beállítások
x_valtozo <- "x_valtozo"
y_valtozo <- "cel_valtozo"
kontrollok <- c("kontroll_1", "kontroll_2")

# Kontrollált reziduálisok számítása
szukseges <- c(y_valtozo, x_valtozo, kontrollok)
df_parc <- df[complete.cases(df[, szukseges]), szukseges]

res_x <- resid(lm(reformulate(c("1", kontrollok), response = x_valtozo), data = df_parc))
res_y <- resid(lm(reformulate(c("1", kontrollok), response = y_valtozo), data = df_parc))
teljes_mod <- lm(reformulate(c("1", x_valtozo, kontrollok), response = y_valtozo), data = df_parc)

r_parc <- cor(res_x, res_y)
sor_x <- summary(teljes_mod)$coefficients[x_valtozo, ]
print(round(c(Parcialis_r = r_parc, Beta = sor_x[["Estimate"]], p_ertek = sor_x[["Pr(>|t|)"]]), 4))

# Parciális ábra rajzolása
parc_df <- data.frame(res_x = res_x, res_y = res_y)
ggplot(parc_df, aes(x = res_x, y = res_y)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = paste("Parciális kapcsolat:", x_valtozo, "és", y_valtozo),
    subtitle = paste0("Kontrollálva: ", paste(kontrollok, collapse = ", "),
                      " | Parciális r = ", round(r_parc, 3),
                      " (p = ", signif(sor_x[["Pr(>|t|)"]], 3), ")"),
    x = paste(x_valtozo, "(kontrollált reziduális)"),
    y = paste(y_valtozo, "(kontrollált reziduális)")
  )

# Mentés
dir.create("output", showWarnings = FALSE)
ggsave("output/10_parcialis_abra.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
