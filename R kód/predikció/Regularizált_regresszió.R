# REGULARIZÁLT REGRESSZIÓ: RIDGE, LASSO ÉS ELASTIC NET
library(glmnet)

# Beállítások
adatok <- adathalmaz_neve
celvaltozo <- "y"
magyarazo_valtozok <- c("x1", "x2", "x3")
tanito_arany <- 0.7
cv_fold <- 10
elnet_alpha <- 0.5
alpha_racs <- c(0, 0.25, 0.5, 0.75, 1)

# Adatok előkészítése és tanító/teszt felosztás
szukseges <- c(celvaltozo, magyarazo_valtozok)
reg_adat <- adatok[complete.cases(adatok[, szukseges]), szukseges]
X_teljes <- model.matrix(reformulate(magyarazo_valtozok), data = reg_adat)[, -1, drop = FALSE]
y_teljes <- as.numeric(reg_adat[[celvaltozo]])

set.seed(42)
tr_idx <- sample(seq_len(nrow(X_teljes)), round(tanito_arany * nrow(X_teljes)))
X_tr_nyers <- X_teljes[tr_idx, , drop = FALSE]
X_te_nyers <- X_teljes[-tr_idx, , drop = FALSE]
y_tr <- y_teljes[tr_idx]; y_te <- y_teljes[-tr_idx]

# Standardizálás kizárólag tanítómintából
sd_tr <- apply(X_tr_nyers, 2, sd)
aktiv <- sd_tr > 0
mu_tr <- colMeans(X_tr_nyers[, aktiv, drop = FALSE])
sd_tr <- sd_tr[aktiv]
X_tr <- scale(X_tr_nyers[, aktiv, drop = FALSE], center = mu_tr, scale = sd_tr)
X_te <- scale(X_te_nyers[, aktiv, drop = FALSE], center = mu_tr, scale = sd_tr)

# Keresztvalidációs foldok és alpha-rács
set.seed(42)
foldid <- sample(rep(1:cv_fold, length.out = nrow(X_tr)))
alpha_tabla <- do.call(rbind, lapply(alpha_racs, function(a) {
  m <- cv.glmnet(X_tr, y_tr, alpha = a, foldid = foldid, standardize = FALSE)
  data.frame(Alpha = a, Lambda_min = round(m$lambda.min, 4),
             Lambda_1se = round(m$lambda.1se, 4), CV_RMSE = round(sqrt(min(m$cvm)), 4))
}))
print(alpha_tabla, row.names = FALSE)

# Modellek illesztése
ols_mod <- lm(y_tr ~ ., data = as.data.frame(X_tr))
cv_ridge <- cv.glmnet(X_tr, y_tr, alpha = 0, foldid = foldid, standardize = FALSE)
cv_enet <- cv.glmnet(X_tr, y_tr, alpha = elnet_alpha, foldid = foldid, standardize = FALSE)
cv_lasso <- cv.glmnet(X_tr, y_tr, alpha = 1, foldid = foldid, standardize = FALSE)

# Mintán kívüli teljesítmény
ertekelo <- function(nev, pred_tr, pred_te, akt_db) {
  r2_tr <- 1 - sum((y_tr - pred_tr)^2) / sum((y_tr - mean(y_tr))^2)
  r2_te <- 1 - sum((y_te - pred_te)^2) / sum((y_te - mean(y_tr))^2)
  data.frame(Modell = nev, Aktiv_p = akt_db,
             Teszt_RMSE = round(sqrt(mean((y_te - pred_te)^2)), 3),
             Teszt_MAE = round(mean(abs(y_te - pred_te)), 3),
             Tanito_R2 = round(r2_tr, 3), Teszt_R2 = round(r2_te, 3))
}

osszehasonlitas <- rbind(
  ertekelo("OLS", predict(ols_mod), predict(ols_mod, as.data.frame(X_te)), ncol(X_tr)),
  ertekelo("Ridge (min)", predict(cv_ridge, X_tr, s = "lambda.min"), predict(cv_ridge, X_te, s = "lambda.min"), sum(coef(cv_ridge, s = "lambda.min")[-1] != 0)),
  ertekelo("Elastic Net (min)", predict(cv_enet, X_tr, s = "lambda.min"), predict(cv_enet, X_te, s = "lambda.min"), sum(coef(cv_enet, s = "lambda.min")[-1] != 0)),
  ertekelo("Lasso (min)", predict(cv_lasso, X_tr, s = "lambda.min"), predict(cv_lasso, X_te, s = "lambda.min"), sum(coef(cv_lasso, s = "lambda.min")[-1] != 0)),
  ertekelo("Lasso (1se)", predict(cv_lasso, X_tr, s = "lambda.1se"), predict(cv_lasso, X_te, s = "lambda.1se"), sum(coef(cv_lasso, s = "lambda.1se")[-1] != 0))
)
print(osszehasonlitas, row.names = FALSE)

# Standardizált együtthatók
eh_tabla <- data.frame(
  Valtozo = colnames(X_tr),
  OLS = round(as.numeric(coef(ols_mod)[-1]), 3),
  Ridge_min = round(as.numeric(coef(cv_ridge, s = "lambda.min")[-1]), 3),
  Enet_min = round(as.numeric(coef(cv_enet, s = "lambda.min")[-1]), 3),
  Lasso_1se = round(as.numeric(coef(cv_lasso, s = "lambda.1se")[-1]), 3)
)
print(eh_tabla, row.names = FALSE)

# Diagnosztikai ábrák
plot(cv_lasso, main = "Lasso CV MSE-görbe")
plot(cv_lasso$glmnet.fit, xvar = "lambda", label = TRUE, main = "Lasso zsugorítási pályák")
