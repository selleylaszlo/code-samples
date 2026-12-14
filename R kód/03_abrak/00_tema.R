# KÖZPONTI ÁBRATÉMA

library(tidyverse)

# Színpaletta
szin_hatter <- "#FAF7F2"
szin_szoveg <- "#4A3728"
szin_piros <- "#B8292F"
szin_kek <- "#1F6391"
paletta <- c(szin_piros, szin_kek, "#4A3728", "#8C6D46", "#2E7D6B", "#A39284")

# Alap téma
theme_set(
  theme_minimal(base_size = 12) +
    theme(
      plot.background = element_rect(fill = szin_hatter, color = NA),
      panel.background = element_rect(fill = szin_hatter, color = NA),
      panel.grid.major = element_line(color = "#DDD4C7", linetype = "dotted", linewidth = 0.5),
      panel.grid.minor = element_blank(),
      axis.line = element_line(color = "#9C8F82", linewidth = 0.6),
      text = element_text(color = szin_szoveg),
      axis.text = element_text(color = szin_szoveg, face = "bold"),
      axis.title = element_text(color = szin_szoveg, face = "bold"),
      plot.title = element_text(color = szin_szoveg, face = "bold", hjust = 0.5),
      plot.subtitle = element_text(color = "#6E5A4B", hjust = 0.5),
      legend.position = "top",
      legend.background = element_rect(fill = szin_hatter, color = "#CFC4B4", linewidth = 0.5),
      legend.key = element_rect(fill = szin_hatter, color = NA),
      strip.text = element_text(color = szin_szoveg, face = "bold")
    )
)

# Alapértelmezett színek
options(ggplot2.discrete.colour = paletta, ggplot2.discrete.fill = paletta)
update_geom_defaults("point", list(colour = szin_piros, size = 2.5))
update_geom_defaults("line", list(colour = szin_kek, linewidth = 1))
update_geom_defaults("smooth", list(colour = szin_kek, fill = "#DDD4C7"))
update_geom_defaults("boxplot", list(fill = szin_piros, colour = szin_szoveg, alpha = 0.85))
update_geom_defaults("pointrange", list(colour = szin_piros, linewidth = 0.9))
update_geom_defaults("text", list(colour = szin_szoveg, fontface = "bold"))
