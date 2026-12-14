# ADATTISZTÍTÁS ÉS ADATELŐKÉSZÍTÉS (FŐ FÜGGVÉNYEK)
library(tidyverse)
library(readxl)

# Beolvasás
df <- read_csv("adatok.csv", locale = locale(encoding = "UTF-8"))
df <- read_csv2("adatok_magyar.csv")
df <- read_excel("adatok.xlsx", sheet = 1, na = c("", "NA", "-"))

# Oszlopnevek és típusok
names(df) <- tolower(gsub("[^A-Za-z0-9]+", "_", names(df)))
df <- rename(df, uj_nev = regi_nev)
df <- mutate(df, x = as.numeric(x), kat = as.factor(kat))
df$x <- parse_number(df$szoveg_szam, locale = locale(decimal_mark = ",", grouping_mark = " "))

# Hiányzó értékek
colSums(is.na(df))
df <- drop_na(df)
df <- drop_na(df, x, y)
df <- df[complete.cases(df), ]
df <- mutate(df, x = replace_na(x, 0))
df <- mutate(df, x = coalesce(x, median(x, na.rm = TRUE)))
df <- fill(df, csoport_nev, .direction = "down")

# Duplikátumok
sum(duplicated(df))
df <- distinct(df)
df <- distinct(df, id, .keep_all = TRUE)

# Szűrés és válogatás
df <- filter(df, ev >= 2020, !is.na(ertek), kategoria %in% c("A", "B"))
df <- select(df, id, ertek, starts_with("ev_"))
df <- select(df, -felesleges_oszlop)
df <- arrange(df, desc(ertek))

# Átalakítás és újrakódolás
df <- mutate(df,
  log_ertek = log(ertek),
  kategoria_uj = case_when(
    ertek < 100 ~ "Alacsony",
    ertek < 500 ~ "Közepes",
    TRUE ~ "Magas"
  ),
  dummy = as.integer(feltetel == "Igen")
)
df <- mutate(df, across(where(is.character), str_trim))

# Szövegtisztítás
x <- str_squish(str_to_lower(x))
x <- str_replace_all(x, ",", ".")
x <- str_remove_all(x, "\\s+|Ft|%")
x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT")
df <- separate(df, telj_kod, into = c("ev", "ho"), sep = "-")

# Dátumkezelés
d1 <- ymd("2024-03-15")
d2 <- dmy("15.03.2024")
df <- mutate(df, ev = year(datum), ho = month(datum), negyedev = quarter(datum))

# Kiugró értékek
q <- quantile(df$x, c(0.25, 0.75), na.rm = TRUE)
iqr <- q[2] - q[1]
df <- filter(df, x >= q[1] - 1.5 * iqr, x <= q[2] + 1.5 * iqr)
df$x <- pmin(pmax(df$x, q[1] - 1.5 * iqr), q[2] + 1.5 * iqr)

# Faktorok kezelése
df <- mutate(df, kat = fct_relevel(kat, "Alapfok", "Középfok", "Felsőfok"))
df <- mutate(df, kat = fct_lump_n(kat, n = 5, other_level = "Egyéb"))
df$kat <- relevel(factor(df$kat), ref = "Referencia")

# Összekapcsolás és átrendezés
df <- left_join(df_alap, df_extra, by = "id")
df <- bind_rows(df_2023, df_2024)
hosszu <- pivot_longer(df, cols = c("2022", "2023", "2024"), names_to = "ev", values_to = "ertek")
szeles <- pivot_wider(hosszu, names_from = "ev", values_from = "ertek")

# Csoportos összegzés
osszeg <- df %>%
  group_by(kategoria) %>%
  summarise(n = n(), atlag = mean(ertek, na.rm = TRUE), median = median(ertek, na.rm = TRUE), .groups = "drop")
