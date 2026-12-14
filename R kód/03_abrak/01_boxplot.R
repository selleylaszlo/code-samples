# BOX-PLOT (MEDIÁN SZERINT RENDEZVE)

source("00_tema.R")

# Ábra rajzolása
ggplot(filter(df, !is.na(valtozonev), !is.na(csoport_valtozo)),
       aes(x = reorder(csoport_valtozo, valtozonev, FUN = median), y = valtozonev)) +
  geom_boxplot() +
  coord_flip() +
  labs(title = "Eloszlás csoportonként", subtitle = "Medián szerint rendezve", x = NULL, y = "Érték")

# Mentés
dir.create("output", showWarnings = FALSE)
ggsave("output/01_boxplot.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
