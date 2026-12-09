#03_regresion_clasica_wls.R
source(here::here("R", "00_funciones_auxiliares.R"), encoding = "UTF-8")
seccion("03 | Regresión simple, múltiple, Breusch-Pagan y WLS")
datos <- cargar_datos_procesados()
entrena <- datos %>% filter(conjunto == "entrenamiento")
prueba <- datos %>% filter(conjunto == "prueba")

# 1. Regresión lineal simple
m_simple <- stats::lm(y_cont ~ Temperature, data = entrena)
coef_simple <- tabla_coeficientes(m_simple, nombre_modelo = "Simple")
ic_simple <- stats::confint(m_simple)
coef_simple$ic_inf_95 <- ic_simple[, 1]
coef_simple$ic_sup_95 <- ic_simple[, 2]
guardar_tabla(coef_simple, "03_coeficientes_simple")

# Interpretación de la pendiente vía covarianza
verif_pendiente <- data.frame(
  b1_lm = unname(stats::coef(m_simple)[2]),
  b1_cov_var = stats::cov(entrena$Temperature, entrena$y_cont) /
    stats::var(entrena$Temperature),
  r_xy = stats::cor(entrena$Temperature, entrena$y_cont),
  r_xy_al_cuadrado = stats::cor(entrena$Temperature, entrena$y_cont)^2,
  R2_lm = summary(m_simple)$r.squared
)
guardar_tabla(verif_pendiente, "03_pendiente_por_covarianza")

g_simple <- ggplot(entrena, aes(Temperature, y_cont)) +
  geom_point(alpha = 0.15, size = 0.6) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "#D7301F", se = TRUE) +
  geom_smooth(method = "loess", formula = y ~ x, colour = "#2C7FB8",
              se = FALSE, linetype = "dashed") +
  labs(title = "Regresión simple: demanda ~ temperatura",
       subtitle = "Rojo: recta MCO; azul punteado: suavizado LOESS (no linealidad)",
       x = "Temperatura (°C)", y = "Bicicletas/hora") +
  tema_proyecto()
guardar_figura(g_simple, "03_regresion_simple")

# 2. Regresión múltiple y colinealidad
f_con_rocio <- y_cont ~ Temperature + Dew_point_temperature + Humidity +
  Wind_speed + visibilidad_km + Solar_Radiation + log_lluvia + log_nieve +
  estacion + festivo + fin_semana + hora_f
f_multiple <- y_cont ~ Temperature + Humidity + Wind_speed + visibilidad_km +
  Solar_Radiation + log_lluvia + log_nieve + estacion + festivo + fin_semana +
  hora_f

m_con_rocio <- stats::lm(f_con_rocio, data = entrena)
m_multiple  <- stats::lm(f_multiple,  data = entrena)

vif_con_rocio <- tabla_vif(m_con_rocio)
vif_multiple  <- tabla_vif(m_multiple)
vif_comp <- merge(
  vif_con_rocio[, c("variable", "VIF_equivalente")],
  vif_multiple[, c("variable", "VIF_equivalente")],
  by = "variable", all.x = TRUE, suffixes = c("_con_rocio", "_sin_rocio")
) %>% arrange(desc(VIF_equivalente_con_rocio))
guardar_tabla(vif_comp, "03_vif_seoul")

coef_multiple <- tabla_coeficientes(m_multiple, nombre_modelo = "Multiple MCO")
guardar_tabla(coef_multiple, "03_coeficientes_multiple")

# Efecto de la colinealidad sobre la estimación del coeficiente de temperatura
efecto_col <- rbind(
  tabla_coeficientes(m_con_rocio, nombre_modelo = "Con punto de rocío"),
  tabla_coeficientes(m_multiple,  nombre_modelo = "Sin punto de rocío")
) %>% filter(termino %in% c("Temperature", "Dew_point_temperature", "Humidity"))
guardar_tabla(efecto_col, "03_efecto_colinealidad_coeficientes")

# Caso clásico: Boston Housing
boston <- MASS::Boston
m_boston <- stats::lm(medv ~ ., data = boston)
vif_boston <- tabla_vif(m_boston) %>%
  select(variable, VIF = VIF_equivalente) %>%
  arrange(desc(VIF))
guardar_tabla(vif_boston, "03_vif_boston")

contraste_boston <- data.frame(
  caso = c("Boston (MASS)", "Seúl con punto de rocío",
           "Seúl sin punto de rocío"),
  n = c(nrow(boston), nrow(entrena), nrow(entrena)),
  VIF_maximo = c(max(vif_boston$VIF), max(vif_con_rocio$VIF_equivalente),
                 max(vif_multiple$VIF_equivalente)),
  variable_VIF_maximo = c(
    vif_boston$variable[which.max(vif_boston$VIF)],
    vif_con_rocio$variable[which.max(vif_con_rocio$VIF_equivalente)],
    vif_multiple$variable[which.max(vif_multiple$VIF_equivalente)]),
  n_VIF_mayor_10 = c(sum(vif_boston$VIF > 10),
                     sum(vif_con_rocio$VIF_equivalente > 10),
                     sum(vif_multiple$VIF_equivalente > 10)),
  R2_ajustado = c(summary(m_boston)$adj.r.squared,
                  summary(m_con_rocio)$adj.r.squared,
                  summary(m_multiple)$adj.r.squared),
  cor_par_critico = c(stats::cor(boston$tax, boston$rad),
                      stats::cor(entrena$Temperature,
                                 entrena$Dew_point_temperature),
                      NA_real_)
)
guardar_tabla(contraste_boston, "03_contraste_boston")

g_vif <- bind_rows(
  vif_con_rocio %>% transmute(variable, VIF = VIF_equivalente,
                              modelo = "Seúl con punto de rocío"),
  vif_multiple %>% transmute(variable, VIF = VIF_equivalente,
                             modelo = "Seúl sin punto de rocío"),
  vif_boston %>% transmute(variable, VIF, modelo = "Boston (referencia)")
) %>%
  ggplot(aes(x = reorder(variable, VIF), y = VIF, fill = modelo)) +
  geom_col() +
  geom_hline(yintercept = 5, linetype = "dotted") +
  geom_hline(yintercept = 10, linetype = "dashed") +
  scale_y_log10() +
  coord_flip() +
  facet_wrap(~ modelo, scales = "free_y") +
  labs(title = "Factores de inflación de varianza",
       subtitle = "Líneas en VIF = 5 y VIF = 10; eje en escala logarítmica",
       x = NULL, y = "VIF (equivalente GVIF^(1/gl))^2") +
  tema_proyecto() + theme(legend.position = "none")
guardar_figura(g_vif, "03_vif_comparacion", ancho = 11, alto = 5)

# 3. Heterocedasticidad: Breusch-Pagan
X_mult <- stats::model.matrix(m_multiple)[, -1]
bp_ols_lmtest <- lmtest::bptest(m_multiple, studentize = TRUE)
bp_ols_manual <- bp_manual(stats::residuals(m_multiple), X_mult)
stopifnot(abs(unname(bp_ols_lmtest$statistic) - bp_ols_manual$estadistico_LM) < 1e-6)

diag_ols <- data.frame(ajustado = stats::fitted(m_multiple),
                       residuo = stats::residuals(m_multiple))
g_resid <- ggplot(diag_ols, aes(ajustado, residuo)) +
  geom_point(alpha = 0.2, size = 0.6) +
  geom_hline(yintercept = 0, colour = "#D7301F") +
  geom_smooth(aes(y = abs(residuo)), method = "loess", formula = y ~ x,
              colour = "#2C7FB8", se = FALSE) +
  labs(title = "Residuos vs. ajustados (MCO múltiple, escala original)",
       subtitle = "Curva azul: |residuo| suavizado -> la dispersión crece con la media (forma de embudo)",
       x = "Valor ajustado", y = "Residuo") +
  tema_proyecto()
guardar_figura(g_resid, "03_residuos_vs_ajustados_mco")

# 4. Box-Cox: ¿qué transformación estabiliza la varianza?
stopifnot(min(entrena$y_cont) > 0)
bc <- MASS::boxcox(f_multiple, data = entrena,
                   lambda = seq(-0.5, 1.5, by = 0.01), plotit = FALSE)
lambda_opt <- bc$x[which.max(bc$y)]
ic_lambda  <- range(bc$x[bc$y > max(bc$y) - stats::qchisq(0.95, 1) / 2])
boxcox_tab <- data.frame(lambda_optimo = lambda_opt,
                         ic95_inf = ic_lambda[1], ic95_sup = ic_lambda[2],
                         transformacion_elegida = "sqrt (lambda = 0.5)")
guardar_tabla(boxcox_tab, "03_boxcox")
message("  Box-Cox: lambda óptimo = ", lambda_opt)

# Comparación de transformaciones candidatas
transformaciones <- list(
  "Sin transformar (lambda = 1)" = list(f = function(y) y,
                                        inv = function(z) z),
  "Raíz cuadrada (lambda = 0.5)" = list(f = function(y) sqrt(y),
                                        inv = function(z) pmax(z, 0)^2),
  "Box-Cox óptima"               = list(f = function(y) (y^lambda_opt - 1) / lambda_opt,
                                        inv = function(z) pmax(lambda_opt * z + 1, 0)^(1 / lambda_opt)),
  "Logaritmo (lambda = 0)"       = list(f = function(y) log(y),
                                        inv = function(z) exp(z))
)
comp_transf <- do.call(rbind, lapply(names(transformaciones), function(nm) {
  tr <- transformaciones[[nm]]
  d_ent <- entrena; d_ent$y_tr <- tr$f(d_ent$y_cont)
  m_tr  <- stats::lm(stats::update(f_multiple, y_tr ~ .), data = d_ent)
  bp_tr <- bp_manual(stats::residuals(m_tr), X_mult)
  pred  <- tr$inv(stats::predict(m_tr, prueba))
  data.frame(transformacion = nm, BP_LM = bp_tr$estadistico_LM,
             BP_p_valor = bp_tr$p_valor,
             R2_ajustado_escala_transformada = summary(m_tr)$adj.r.squared,
             RMSE_prueba_escala_original = rmse(prueba$y_cont, pred),
             MAE_prueba_escala_original = mae(prueba$y_cont, pred))
}))
guardar_tabla(comp_transf, "03_comparacion_transformaciones")

g_bc <- ggplot(data.frame(lambda = bc$x, logL = bc$y), aes(lambda, logL)) +
  geom_line(linewidth = 0.9) +
  geom_vline(xintercept = lambda_opt, colour = "#D7301F") +
  geom_vline(xintercept = c(0, 0.5, 1), linetype = "dotted") +
  annotate("text", x = c(0, 0.5, 1), y = min(bc$y),
           label = c("log", "sqrt", "sin transf."), vjust = -0.5, size = 3) +
  labs(title = "Perfil de log-verosimilitud de Box-Cox",
       x = expression(lambda), y = "log-verosimilitud perfil") +
  tema_proyecto()
guardar_figura(g_bc, "03_boxcox")

# Modelo en escala sqrt (raíz: transformación estabilizadora para conteos,
# Var(sqrt(Y)) ~ constante si Var(Y) proporcional a E(Y)).
f_multiple_sqrt <- stats::update(f_multiple, y_sqrt ~ .)
m_sqrt <- stats::lm(f_multiple_sqrt, data = entrena)
bp_sqrt <- bp_manual(stats::residuals(m_sqrt), X_mult)

# 5. Mínimos Cuadrados Ponderados 
aux_var <- stats::lm(log(stats::residuals(m_multiple)^2) ~ X_mult)
h_hat   <- exp(stats::fitted(aux_var))
entrena$peso_wls <- 1 / h_hat
m_wls <- stats::lm(f_multiple, data = entrena, weights = peso_wls)
bp_wls <- bp_manual(stats::residuals(m_wls), X_mult,
                    pesos = entrena$peso_wls)

# Errores robustos HC3 
vcov_hc3 <- sandwich::vcovHC(m_multiple, type = "HC3")

bp_tabla <- rbind(
  cbind(modelo = "MCO múltiple (y original) - lmtest::bptest",
        data.frame(estadistico_LM = unname(bp_ols_lmtest$statistic),
                   gl = unname(bp_ols_lmtest$parameter),
                   p_valor = unname(bp_ols_lmtest$p.value))),
  cbind(modelo = "MCO múltiple (y original) - manual", bp_ols_manual),
  cbind(modelo = "MCO múltiple (sqrt(y))", bp_sqrt),
  cbind(modelo = "WLS (residuos ponderados)", bp_wls)
)
guardar_tabla(bp_tabla, "03_breusch_pagan")

terminos_clave <- c("(Intercept)", "Temperature", "Humidity", "Wind_speed",
                    "visibilidad_km", "Solar_Radiation", "log_lluvia",
                    "log_nieve", "festivo", "fin_semana")
comp_se <- data.frame(
  termino = terminos_clave,
  coef_MCO = stats::coef(m_multiple)[terminos_clave],
  se_MCO_clasico = sqrt(diag(stats::vcov(m_multiple)))[terminos_clave],
  se_MCO_HC3 = sqrt(diag(vcov_hc3))[terminos_clave],
  coef_WLS = stats::coef(m_wls)[terminos_clave],
  se_WLS = sqrt(diag(stats::vcov(m_wls)))[terminos_clave],
  row.names = NULL
)
comp_se$razon_se_HC3_vs_clasico <- comp_se$se_MCO_HC3 / comp_se$se_MCO_clasico
guardar_tabla(comp_se, "03_mco_vs_hc3_vs_wls")

diag_wls <- data.frame(ajustado = stats::fitted(m_wls),
                       residuo_pond = stats::residuals(m_wls) *
                         sqrt(entrena$peso_wls))
g_wls <- ggplot(diag_wls, aes(ajustado, residuo_pond)) +
  geom_point(alpha = 0.2, size = 0.6) +
  geom_hline(yintercept = 0, colour = "#D7301F") +
  labs(title = "Residuos ponderados vs. ajustados (WLS)",
       subtitle = "Tras ponderar por 1/h_i la dispersión es aproximadamente constante",
       x = "Valor ajustado", y = "sqrt(w) * residuo") +
  tema_proyecto()
guardar_figura(g_wls, "03_residuos_wls")

# 6. Desempeño fuera de muestra
pred_simple <- stats::predict(m_simple, prueba)
pred_mult   <- stats::predict(m_multiple, prueba)
pred_wls    <- stats::predict(m_wls, prueba)
pred_sqrt   <- pmax(stats::predict(m_sqrt, prueba), 0)^2
desempeno <- data.frame(
  modelo = c("Simple (Temperature)", "Múltiple MCO", "Múltiple WLS",
             "Múltiple MCO en sqrt(y) (retransformado)"),
  n_parametros = c(length(stats::coef(m_simple)), length(stats::coef(m_multiple)),
                   length(stats::coef(m_wls)), length(stats::coef(m_sqrt))),
  R2_ajustado_entrena = c(summary(m_simple)$adj.r.squared,
                          summary(m_multiple)$adj.r.squared,
                          summary(m_wls)$adj.r.squared,
                          summary(m_sqrt)$adj.r.squared),
  RMSE_prueba = c(rmse(prueba$y_cont, pred_simple),
                  rmse(prueba$y_cont, pred_mult),
                  rmse(prueba$y_cont, pred_wls),
                  rmse(prueba$y_cont, pred_sqrt)),
  MAE_prueba = c(mae(prueba$y_cont, pred_simple), mae(prueba$y_cont, pred_mult),
                 mae(prueba$y_cont, pred_wls), mae(prueba$y_cont, pred_sqrt)),
  R2_prueba = c(r2(prueba$y_cont, pred_simple), r2(prueba$y_cont, pred_mult),
                r2(prueba$y_cont, pred_wls), r2(prueba$y_cont, pred_sqrt)),
  pred_negativas_prueba = c(sum(pred_simple < 0), sum(pred_mult < 0),
                            sum(pred_wls < 0), 0)
)
guardar_tabla(desempeno, "03_desempeno_prueba")

guardar_modelo(list(simple = m_simple, con_rocio = m_con_rocio,
                    multiple = m_multiple, sqrt = m_sqrt, wls = m_wls,
                    boston = m_boston, lambda_boxcox = lambda_opt),
               "03_modelos_clasicos")
message("03 terminado.")