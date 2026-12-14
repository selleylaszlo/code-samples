# SMALL MULTIPLE (CSOPORTONKÉNTI DIAGRAMOK)

source("00_tema.R")

# Ábra rajzolása
ggplot(filter(df, !is.na(ev_valtozo), !is.na(valtozonev), !is.na(csoport_valtozo)),
       aes(x = ev_valtozo, y = valtozonev)) +
  geom_line() +
  geom_point() +
  facet_wrap(~ csoport_valtozo, ncol = 4, scales = "free_y") +
  labs(title = "Időbeli trendek csoportonként", x = "Időszak", y = "Érték")

# Mentés
dir.create("output", showWarnings = FALSE)
ggsave("output/07_small_multiple.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
