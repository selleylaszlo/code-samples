# PONTDIAGRAM LINEÁRIS TRENDVONALLAL

source("00_tema.R")

# Súlyozatlan ábra
df_plot <- df %>% filter(!is.na(x_valtozo), !is.na(cel_valtozo))
ggplot(df_plot, aes(x = x_valtozo, y = cel_valtozo)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(title = "Két változó kapcsolata",
       subtitle = paste("Pearson r =", round(cor(df_plot$x_valtozo, df_plot$cel_valtozo), 2)),
       x = "X változó", y = "Célváltozó")

dir.create("output", showWarnings = FALSE)
ggsave("output/04_pontdiagram.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)

# Súlyozott ábra
df_s <- df_plot %>% filter(!is.na(suly_valtozo))
r_s <- cov.wt(cbind(df_s$x_valtozo, df_s$cel_valtozo), wt = df_s$suly_valtozo, cor = TRUE)$cor[1, 2]
ggplot(df_s, aes(x = x_valtozo, y = cel_valtozo, size = suly_valtozo)) +
  geom_point(alpha = 0.7) +
  geom_smooth(aes(weight = suly_valtozo), method = "lm", se = TRUE, show.legend = FALSE) +
  labs(title = "Két változó kapcsolata (súlyozva)",
       subtitle = paste("Súlyozott r =", round(r_s, 2)),
       x = "X változó", y = "Célváltozó", size = "Súly")

ggsave("output/04_pontdiagram_sulyozott.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
