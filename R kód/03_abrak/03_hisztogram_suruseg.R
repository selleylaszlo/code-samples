# HISZTOGRAM ÉS SŰRŰSÉGGÖRBE MEDIÁNVONALLAL

source("00_tema.R")

# Adatok szűrése
df_plot <- df %>% filter(!is.na(valtozonev))
median_ertek <- median(df_plot$valtozonev)

# Ábra rajzolása
ggplot(df_plot, aes(x = valtozonev)) +
  geom_histogram(aes(y = after_stat(density)), bins = 20, fill = szin_piros, color = szin_hatter, alpha = 0.75) +
  geom_density(color = szin_szoveg, linewidth = 1) +
  geom_vline(xintercept = median_ertek, color = szin_szoveg, linetype = "dashed", linewidth = 1) +
  labs(title = "Változó eloszlása", subtitle = paste("Medián =", round(median_ertek, 2)),
       x = "Érték", y = "Sűrűség")

# Mentés
dir.create("output", showWarnings = FALSE)
ggsave("output/03_hisztogram.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
