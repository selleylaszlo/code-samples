# VÍZESÉS DIAGRAM

source("00_tema.R")

# Adatok előkészítése
df_v <- df %>%
  filter(!is.na(kategoria_valtozo), !is.na(valtozonev)) %>%
  mutate(id = row_number(), kat = factor(kategoria_valtozo, levels = kategoria_valtozo),
         veg = cumsum(valtozonev), kezdet = lag(veg, default = 0),
         irany = if_else(valtozonev >= 0, "Növekedés", "Csökkenés"))

# Ábra rajzolása
ggplot(df_v, aes(x = kat)) +
  geom_rect(aes(xmin = id - 0.35, xmax = id + 0.35, ymin = kezdet, ymax = veg, fill = irany)) +
  geom_text(aes(y = pmax(kezdet, veg), label = round(valtozonev, 1)), vjust = -0.5, size = 3.5) +
  labs(title = "Változások összetétele", subtitle = paste("Végeredmény:", round(last(df_v$veg), 1)),
       x = NULL, y = "Érték", fill = NULL)

# Mentés
dir.create("output", showWarnings = FALSE)
ggsave("output/05_vizeses_diagram.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
