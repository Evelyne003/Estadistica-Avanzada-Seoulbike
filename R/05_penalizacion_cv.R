# 05_penalizacion_cv.R
source(here::here("R", "00_funciones_auxiliares.R"), encoding = "UTF-8")
seccion("05 | Ridge, Garrote no negativo, Lasso y Lasso adaptativo")
datos <- cargar_datos_procesados()
entrena <- datos %>% filter(conjunto == "entrenamiento")
prueba <- datos %>% filter(conjunto == "prueba")
foldid <- entrena$fold

# 1. Matriz de diseño
f_diseno <- ~ Temperature + Dew_point_temperature + Humidity + Wind_speed +
  visibilidad_km + Solar_Radiation + log_lluvia + log_nieve + estacion +
  festivo + fin_semana + hora_f
X_ent_crudo <- stats::model.matrix(f_diseno, data = entrena)[, -1]
X_pru_crudo <- stats::model.matrix(f_diseno, data = prueba)[, -1]
centro <- colMeans(X_ent_crudo)
escala <- apply(X_ent_crudo, 2, stats::sd)
X_ent <- escalar_con_referencia(X_ent_crudo, centro, escala)
X_pru <- escalar_con_referencia(X_pru_crudo, centro, escala)
y_ent <- entrena$y_sqrt
y_pru <- prueba$y_sqrt
p <- ncol(X_ent)
message("  Predictores (columnas de diseño): ", p)

# 2. MCO de referencia
m_mco <- stats::lm(y_ent ~ X_ent)
b_mco <- stats::coef(m_mco)
names(b_mco) <- c("(Intercept)", colnames(X_ent))
stopifnot(!anyNA(b_mco))   # diseño de rango completo, requisito del Garrote

# 3. Ridge (alpha = 0)
set.seed(SEMILLA)
cv_ridge <- glmnet::cv.glmnet(X_ent, y_ent, alpha = 0, foldid = foldid,
                              standardize = FALSE, nlambda = 100)

# 4. Lasso clásico (alpha = 1)
set.seed(SEMILLA)
cv_lasso <- glmnet::cv.glmnet(X_ent, y_ent, alpha = 1, foldid = foldid,
                              standardize = FALSE, nlambda = 100)

# 5. Lasso adaptativo
# Pesos a partir de Ridge (estimador inicial consistente y estable con colinealidad
gamma_ada <- 1
b_ridge_ini <- as.numeric(stats::coef(cv_ridge, s = "lambda.min"))[-1]
pesos_ada <- 1 / (abs(b_ridge_ini)^gamma_ada + 1e-8)
set.seed(SEMILLA)
cv_ada <- glmnet::cv.glmnet(X_ent, y_ent, alpha = 1, foldid = foldid,
                            standardize = FALSE, penalty.factor = pesos_ada,
                            nlambda = 100)

# 6. Garrote no negativo
b_mco_sin_int <- b_mco[-1]
Z_ent <- sweep(X_ent, 2, b_mco_sin_int, "*")
Z_pru <- sweep(X_pru, 2, b_mco_sin_int, "*")
set.seed(SEMILLA)
cv_garrote <- glmnet::cv.glmnet(Z_ent, y_ent, alpha = 1, foldid = foldid,
                                standardize = FALSE, lower.limits = 0,
                                nlambda = 100)
c_garrote_min <- as.numeric(stats::coef(cv_garrote, s = "lambda.min"))
c_garrote_1se <- as.numeric(stats::coef(cv_garrote, s = "lambda.1se"))
beta_garrote <- function(cvec) c(cvec[1], cvec[-1] * b_mco_sin_int)
b_garrote_min <- beta_garrote(c_garrote_min)
b_garrote_1se <- beta_garrote(c_garrote_1se)
# Verificación: las predicciones con beta reconstruido coinciden con glmnet
stopifnot(isTRUE(all.equal(
  drop(cbind(1, X_pru) %*% b_garrote_min),
  drop(stats::predict(cv_garrote, newx = Z_pru, s = "lambda.min")),
  tolerance = 1e-8)))

# 7. Coeficientes comparados
coefs <- function(modelo, s) as.numeric(stats::coef(modelo, s = s))
tabla_coefs <- data.frame(
  termino = names(b_mco),
  MCO = b_mco,
  Ridge = coefs(cv_ridge, "lambda.min"),
  Garrote = b_garrote_min,
  Lasso = coefs(cv_lasso, "lambda.min"),
  Lasso_adaptativo = coefs(cv_ada, "lambda.min"),
  Garrote_factor_c = c(NA, c_garrote_min[-1]),
  row.names = NULL
)
guardar_tabla(tabla_coefs, "05_coeficientes_estandarizados")

# Coeficientes de las variables climáticas en escala original 
clima <- c("Temperature", "Dew_point_temperature", "Humidity", "Wind_speed",
           "visibilidad_km", "Solar_Radiation", "log_lluvia", "log_nieve")
coef_orig <- tabla_coefs %>% filter(termino %in% clima)
coef_orig[, c("MCO", "Ridge", "Garrote", "Lasso", "Lasso_adaptativo")] <-
  coef_orig[, c("MCO", "Ridge", "Garrote", "Lasso", "Lasso_adaptativo")] /
  escala[coef_orig$termino]
coef_orig$Garrote_factor_c <- NULL
guardar_tabla(coef_orig, "05_coeficientes_clima_escala_original")

# 8. Resumen de selección y desempeño
pred_mco <- drop(cbind(1, X_pru) %*% b_mco)
resumen_modelo <- function(nombre, cvobj, newx, sel = "lambda.min") {
  pred <- drop(stats::predict(cvobj, newx = newx, s = sel))
  b <- as.numeric(stats::coef(cvobj, s = sel))[-1]
  i <- if (sel == "lambda.min") cvobj$index["min", ] else cvobj$index["1se", ]
  data.frame(modelo = nombre, criterio = sel,
             lambda = cvobj[[sel]],
             log_lambda = log(cvobj[[sel]]),
             cv_mse = cvobj$cvm[i], cv_se = cvobj$cvsd[i],
             coef_no_nulos = sum(b != 0),
             RMSE_prueba_sqrt = rmse(y_pru, pred),
             RMSE_prueba_original = rmse(prueba$y_cont, pmax(pred, 0)^2),
             R2_prueba_original = r2(prueba$y_cont, pmax(pred, 0)^2))
}
resumen <- rbind(
  data.frame(modelo = "MCO", criterio = "-", lambda = 0, log_lambda = -Inf,
             cv_mse = NA_real_, cv_se = NA_real_, coef_no_nulos = p,
             RMSE_prueba_sqrt = rmse(y_pru, pred_mco),
             RMSE_prueba_original = rmse(prueba$y_cont, pmax(pred_mco, 0)^2),
             R2_prueba_original = r2(prueba$y_cont, pmax(pred_mco, 0)^2)),
  resumen_modelo("Ridge", cv_ridge, X_pru, "lambda.min"),
  resumen_modelo("Ridge", cv_ridge, X_pru, "lambda.1se"),
  resumen_modelo("Garrote no negativo", cv_garrote, Z_pru, "lambda.min"),
  resumen_modelo("Garrote no negativo", cv_garrote, Z_pru, "lambda.1se"),
  resumen_modelo("Lasso", cv_lasso, X_pru, "lambda.min"),
  resumen_modelo("Lasso", cv_lasso, X_pru, "lambda.1se"),
  resumen_modelo("Lasso adaptativo", cv_ada, X_pru, "lambda.min"),
  resumen_modelo("Lasso adaptativo", cv_ada, X_pru, "lambda.1se")
)
guardar_tabla(resumen, "05_resumen_penalizacion")

# Variables eliminadas por cada método 
eliminadas <- function(cvobj) {
  b <- as.numeric(stats::coef(cvobj, s = "lambda.1se"))[-1]
  paste(colnames(X_ent)[b == 0], collapse = "; ")
}
tabla_elim <- data.frame(
  modelo = c("Garrote no negativo", "Lasso", "Lasso adaptativo"),
  variables_eliminadas_lambda_1se = c(eliminadas(cv_garrote), eliminadas(cv_lasso),
                                      eliminadas(cv_ada))
)
guardar_tabla(tabla_elim, "05_variables_eliminadas")

# 9. Figuras
guardar_figura_base(function() {
  graphics::par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3.5, 1))
  plot(cv_ridge);   graphics::title("Ridge (L2)", line = 2.4)
  plot(cv_garrote); graphics::title("Garrote no negativo", line = 2.4)
  plot(cv_lasso);   graphics::title("Lasso (L1)", line = 2.4)
  plot(cv_ada);     graphics::title("Lasso adaptativo", line = 2.4)
}, "05_curvas_cv", ancho = 10, alto = 8)

guardar_figura_base(function() {
  graphics::par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3.5, 1))
  plot(cv_ridge$glmnet.fit, xvar = "lambda")
  graphics::abline(v = log(cv_ridge$lambda.min), lty = 2)
  graphics::title("Trayectorias Ridge", line = 2.4)
  plot(cv_garrote$glmnet.fit, xvar = "lambda")
  graphics::abline(v = log(cv_garrote$lambda.min), lty = 2)
  graphics::title("Trayectorias Garrote (factores c_j)", line = 2.4)
  plot(cv_lasso$glmnet.fit, xvar = "lambda")
  graphics::abline(v = log(cv_lasso$lambda.min), lty = 2)
  graphics::title("Trayectorias Lasso", line = 2.4)
  plot(cv_ada$glmnet.fit, xvar = "lambda")
  graphics::abline(v = log(cv_ada$lambda.min), lty = 2)
  graphics::title("Trayectorias Lasso adaptativo", line = 2.4)
}, "05_trayectorias_coeficientes", ancho = 10, alto = 8)

g_coef <- tabla_coefs %>%
  filter(termino %in% c(clima, "festivo", "fin_semana", "estacionSpring",
                        "estacionSummer", "estacionAutumn")) %>%
  select(termino, MCO, Ridge, Garrote, Lasso, Lasso_adaptativo) %>%
  pivot_longer(-termino, names_to = "metodo", values_to = "coeficiente") %>%
  mutate(metodo = factor(metodo, levels = c("MCO", "Ridge", "Garrote", "Lasso",
                                            "Lasso_adaptativo"))) %>%
  ggplot(aes(x = coeficiente, y = termino, colour = metodo, shape = metodo)) +
  geom_vline(xintercept = 0, colour = "grey50") +
  geom_point(size = 2.4, position = position_dodge(width = 0.6)) +
  labs(title = "Coeficientes estandarizados por método (lambda.min)",
       subtitle = "Ridge contrae; Lasso, Lasso adaptativo y Garrote pueden anular",
       x = "Coeficiente (predictores estandarizados, respuesta sqrt(y))",
       y = NULL, colour = NULL, shape = NULL) +
  tema_proyecto()
guardar_figura(g_coef, "05_comparacion_coeficientes", ancho = 9, alto = 6)

guardar_modelo(list(cv_ridge = cv_ridge, cv_lasso = cv_lasso, cv_ada = cv_ada,
                    cv_garrote = cv_garrote, b_mco = b_mco,
                    centro = centro, escala = escala, gamma = gamma_ada),
               "05_modelos_penalizados")
message("05 terminado.")