# KORRELÁCIÓS HŐTÉRKÉP (ALSÓ HÁROMSZÖG)

source("00_tema.R")

# Korrelációs tábla előkészítése
korr_mat <- df %>% select(where(is.numeric)) %>% cor(use = "pairwise.complete.obs")
korr_df <- as.data.frame(as.table(korr_mat)) %>%
  rename(r = Freq) %>%
  mutate(Var1 = factor(Var1, levels = colnames(korr_mat)),
         Var2 = factor(Var2, levels = rev(colnames(korr_mat)))) %>%
  filter(as.numeric(Var1) < (ncol(korr_mat) + 1 - as.numeric(Var2)))

# Ábra rajzolása
ggplot(korr_df, aes(x = Var1, y = Var2, fill = r)) +
  geom_tile(color = szin_hatter, linewidth = 1) +
  geom_text(aes(label = round(r, 2)), size = 3.5) +
  scale_fill_gradient2(low = szin_kek, mid = szin_hatter, high = szin_piros, midpoint = 0, limits = c(-1, 1)) +
  labs(title = "Korrelációs hőtérkép (Pearson r)", x = NULL, y = NULL, fill = "r") +
  theme(axis.text.x = element_text(angle = 35, hjust = 1))

# Mentés
dir.create("output", showWarnings = FALSE)
ggsave("output/09_korrelacios_hoterkep.png", width = 10, height = 5.6, dpi = 300, bg = szin_hatter)
