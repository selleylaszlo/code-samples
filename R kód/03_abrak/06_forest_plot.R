# FOREST PLOT (HC3 REGRESSZIÓS EGYÜTTHATÓK)

source("00_tema.R")
library(broom)
library(sandwich)
library(lmtest)

# Modell becslése
mod <- lm(cel_valtozo ~ x1 + x2 + x3, data = drop_na(df, cel_valtozo, x1, x2, x3))
df_h <- coeftest(mod, vcov = vcovHC(mod, type = "HC3")) %>% tidy(conf.int = TRUE) %>% filter(term != "(Intercept)")

# Ábra rajzolása
ggplot(df_h, aes(x = estimate, y = reorder(term, estimate))) +
  geom_vline(xintercept = 0, linetype = "dashed", color = szin_szoveg) +
  geom_pointrange(aes(xmin = conf.low, xmax = conf.high)) +
  labs(title = "Becsült hatások (95%-os HC3 CI)", x = "Együttható", y = NULL)

# Mentés
dir.create("output", showWarnings = FALSE)
ggsave("output/06_forest_plot.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
