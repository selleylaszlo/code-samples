# ÖSSZES CSOMAG TELEPÍTÉSE ÉS BETÖLTÉSE

# Szükséges csomagok
csomagok <- c(
  "tidyverse",
  "readxl",
  "broom",
  "psych",
  "car",
  "lmtest",
  "sandwich",
  "cluster",
  "quantreg",
  "marginaleffects",
  "oaxaca",
  "fixest",
  "forecast",
  "urca",
  "strucchange",
  "vars",
  "glmnet",
  "pROC"
)

# Hiányzó csomagok telepítése
options(repos = c(CRAN = "https://cloud.r-project.org"))
hianyzo <- setdiff(csomagok, rownames(installed.packages()))
install.packages(hianyzo)

# Csomagok betöltése
invisible(lapply(csomagok, library, character.only = TRUE))

# Állapot ellenőrzése
print(data.frame(
  Csomag = csomagok,
  Betoltve = paste0("package:", csomagok) %in% search(),
  row.names = NULL
), row.names = FALSE)
