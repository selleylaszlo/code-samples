# VONALDIAGRAM (CSOPORTONKÉNTI IDŐSOR)

source("00_tema.R")

# Ábra rajzolása
ggplot(filter(df, !is.na(valtozonev), !is.na(ev_valtozo), !is.na(csoport_valtozo)),
       aes(x = ev_valtozo, y = valtozonev, color = csoport_valtozo, group = csoport_valtozo)) +
  geom_line() +
  geom_point() +
  labs(title = "Időbeli alakulás csoportonként", x = "Időszak", y = "Érték", color = NULL)

# Mentés
dir.create("output", showWarnings = FALSE)
ggsave("output/02_vonaldiagram.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
