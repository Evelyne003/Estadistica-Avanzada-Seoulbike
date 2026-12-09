# 06_glm_newton_logistica_poisson.R
source(here::here("R", "00_funciones_auxiliares.R"), encoding = "UTF-8")
seccion("06 | Newton-Raphson: regresión logística y Poisson")
datos   <- cargar_datos_procesados()
entrena <- datos %>% filter(conjunto == "entrenamiento")
prueba  <- datos %>% filter(conjunto == "prueba")
umbral_alerta <- attr(datos, "umbral_alerta")

# A. REGRESIÓN LOGÍSTICA

# A1. Diagnóstico de separación (justifica qué variables NO entran)
separacion <- bind_rows(
  entrena %>% group_by(nivel = as.character(estacion)) %>%
    summarise(n = n(), eventos = sum(y_bin), .groups = "drop") %>%
    mutate(variable = "estacion"),
  entrena %>% group_by(nivel = ifelse(nieve_ind == 1, "con nieve", "sin nieve")) %>%
    summarise(n = n(), eventos = sum(y_bin), .groups = "drop") %>%
    mutate(variable = "nieve_ind"),
  entrena %>% group_by(nivel = ifelse(lluvia_ind == 1, "con lluvia", "sin lluvia")) %>%
    summarise(n = n(), eventos = sum(y_bin), .groups = "drop") %>%
    mutate(variable = "lluvia_ind"),
  entrena %>% group_by(nivel = as.character(Hour)) %>%
    summarise(n = n(), eventos = sum(y_bin), .groups = "drop") %>%
    mutate(variable = "hora_f")
) %>%
  mutate(tasa_evento = eventos / n,
         separacion = ifelse(eventos == 0 | eventos == n, "SI", "no")) %>%
  select(variable, nivel, n, eventos, tasa_evento, separacion)
guardar_tabla(separacion, "06_diagnostico_separacion")
f_logit <- y_bin ~ Temperature + Humidity + Wind_speed + visibilidad_km +
  Solar_Radiation + log_lluvia + festivo + fin_semana +
  hora_sin1 + hora_cos1 + hora_sin2 + hora_cos2

X_logit <- stats::model.matrix(f_logit, data = entrena)
y_logit <- entrena$y_bin

# A2. Newton-Raphson desde cero vs. glm()
nr_logit <- newton_raphson_glm(X_logit, y_logit, familia = "binomial",
                               tol = 1e-10, max_iter = 100)
advertencias_glm <- character(0)
glm_logit <- withCallingHandlers(
  stats::glm(f_logit, data = entrena, family = stats::binomial(),
             control = stats::glm.control(epsilon = 1e-12, maxit = 100)),
  warning = function(w) {
    if (grepl("fitted probabilities numerically 0 or 1", conditionMessage(w))) {
      advertencias_glm <<- c(advertencias_glm, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  }
)
prob_ent <- stats::fitted(glm_logit)
probs_extremas <- data.frame(
  advertencia_glm_capturada = length(advertencias_glm) > 0,
  n_prob_menor_1e8 = sum(prob_ent < 1e-8),
  n_prob_mayor_1_menos_1e8 = sum(prob_ent > 1 - 1e-8),
  prob_minima = min(prob_ent),
  prob_maxima = max(prob_ent),
  min_lluvia_mm_en_esas_horas = if (any(prob_ent < 1e-8))
    min(entrena$Rainfall[prob_ent < 1e-8]) else NA_real_,
  max_lluvia_mm_en_esas_horas = if (any(prob_ent < 1e-8))
    max(entrena$Rainfall[prob_ent < 1e-8]) else NA_real_,
  max_abs_coeficiente = max(abs(stats::coef(glm_logit)))
)
guardar_tabla(probs_extremas, "06_logistica_probabilidades_extremas")
message("  Logística NR: ", nr_logit$iteraciones, " iteraciones; convergió = ",
        nr_logit$convergio)

comp_logit <- data.frame(
  termino = names(nr_logit$coeficientes),
  beta_newton_raphson = nr_logit$coeficientes,
  beta_glm = stats::coef(glm_logit),
  dif_absoluta = abs(nr_logit$coeficientes - stats::coef(glm_logit)),
  se_newton_raphson = nr_logit$errores_estandar,
  se_glm = sqrt(diag(stats::vcov(glm_logit))),
  row.names = NULL
)
comp_logit$z <- comp_logit$beta_newton_raphson / comp_logit$se_newton_raphson
comp_logit$p_valor <- 2 * stats::pnorm(-abs(comp_logit$z))
comp_logit$odds_ratio <- exp(comp_logit$beta_newton_raphson)
comp_logit$OR_ic95_inf <- exp(comp_logit$beta_newton_raphson -
                                1.959964 * comp_logit$se_newton_raphson)
comp_logit$OR_ic95_sup <- exp(comp_logit$beta_newton_raphson +
                                1.959964 * comp_logit$se_newton_raphson)
guardar_tabla(comp_logit, "06_logistica_nr_vs_glm", digitos = 10)

verif_logit <- data.frame(
  modelo = "Logística",
  iteraciones_NR = nr_logit$iteraciones,
  iteraciones_glm_IRLS = glm_logit$iter,
  logLik_NR = nr_logit$log_verosimilitud,
  logLik_glm = as.numeric(stats::logLik(glm_logit)),
  max_dif_coeficientes = max(comp_logit$dif_absoluta),
  max_dif_errores_estandar = max(abs(comp_logit$se_newton_raphson -
                                       comp_logit$se_glm)),
  norma_gradiente_final = nr_logit$norma_gradiente_final
)
stopifnot(verif_logit$max_dif_coeficientes < 1e-6)

guardar_tabla(nr_logit$historia, "06_logistica_historia_nr", digitos = 12)

hist_nr <- nr_logit$historia %>% filter(iteracion > 0)
g_conv <- bind_rows(
  data.frame(iteracion = hist_nr$iteracion, valor = hist_nr$log_verosimilitud,
             medida = "log-verosimilitud"),
  data.frame(iteracion = hist_nr$iteracion, valor = log10(hist_nr$norma_paso),
             medida = "log10( max |beta_t+1 - beta_t| )")
) %>%
  ggplot(aes(iteracion, valor)) +
  geom_line() + geom_point() +
  facet_wrap(~ medida, scales = "free_y") +
  labs(title = "Convergencia de Newton-Raphson (regresión logística)",
       subtitle = "Cerca del óptimo la convergencia es cuadrática: el error del paso cae varios órdenes por iteración",
       x = "Iteración", y = NULL) +
  tema_proyecto()
guardar_figura(g_conv, "06_convergencia_newton_logistica", ancho = 9, alto = 4)

# A3. Desempeño en prueba
X_logit_pru <- stats::model.matrix(f_logit, data = prueba)
prob_pru <- drop(stats::plogis(X_logit_pru %*% nr_logit$coeficientes))
prevalencia <- mean(entrena$y_bin)
clasif <- rbind(matriz_confusion(prueba$y_bin, prob_pru, 0.5),
                matriz_confusion(prueba$y_bin, prob_pru, prevalencia))
clasif$AUC <- auc_mann_whitney(prob_pru, prueba$y_bin)
clasif$log_loss <- -mean(prueba$y_bin * log(prob_pru) +
                           (1 - prueba$y_bin) * log(1 - prob_pru))
guardar_tabla(clasif, "06_logistica_clasificacion_prueba")
# Curva ROC (cálculo manual)
umbrales <- sort(unique(c(0, prob_pru, 1)), decreasing = TRUE)
roc <- do.call(rbind, lapply(umbrales, function(u) {
  pred <- prob_pru >= u
  data.frame(umbral = u,
             TPR = sum(pred & prueba$y_bin == 1) / sum(prueba$y_bin == 1),
             FPR = sum(pred & prueba$y_bin == 0) / sum(prueba$y_bin == 0))
}))
g_roc <- ggplot(roc, aes(FPR, TPR)) +
  geom_abline(linetype = "dashed", colour = "grey50") +
  geom_path(linewidth = 1, colour = "#2C7FB8") +
  coord_equal() +
  labs(title = "Curva ROC en el conjunto de prueba",
       subtitle = sprintf("AUC = %.4f", clasif$AUC[1]),
       x = "Tasa de falsos positivos", y = "Tasa de verdaderos positivos") +
  tema_proyecto()
guardar_figura(g_roc, "06_roc_logistica", ancho = 6, alto = 6)


# B. REGRESIÓN POISSON
f_pois <- y_count ~ Temperature + Humidity + Wind_speed + visibilidad_km +
  Solar_Radiation + log_lluvia + log_nieve + estacion + festivo + fin_semana +
  hora_f
X_pois <- stats::model.matrix(f_pois, data = entrena)
y_pois <- entrena$y_count

nr_pois  <- newton_raphson_glm(X_pois, y_pois, familia = "poisson",
                               tol = 1e-10, max_iter = 100)
glm_pois <- stats::glm(f_pois, data = entrena, family = stats::poisson(),
                       control = stats::glm.control(epsilon = 1e-12, maxit = 100))
message("  Poisson NR: ", nr_pois$iteraciones, " iteraciones; convergió = ",
        nr_pois$convergio)

comp_pois <- data.frame(
  termino = names(nr_pois$coeficientes),
  beta_newton_raphson = nr_pois$coeficientes,
  beta_glm = stats::coef(glm_pois),
  dif_absoluta = abs(nr_pois$coeficientes - stats::coef(glm_pois)),
  se_poisson = nr_pois$errores_estandar,
  razon_tasas = exp(nr_pois$coeficientes),
  row.names = NULL
)
verif <- rbind(verif_logit, data.frame(
  modelo = "Poisson",
  iteraciones_NR = nr_pois$iteraciones,
  iteraciones_glm_IRLS = glm_pois$iter,
  logLik_NR = nr_pois$log_verosimilitud,
  logLik_glm = as.numeric(stats::logLik(glm_pois)),
  max_dif_coeficientes = max(comp_pois$dif_absoluta),
  max_dif_errores_estandar = max(abs(nr_pois$errores_estandar -
                                       sqrt(diag(stats::vcov(glm_pois))))),
  norma_gradiente_final = nr_pois$norma_gradiente_final
))
stopifnot(all(verif$max_dif_coeficientes < 1e-6))
guardar_tabla(verif, "06_verificacion_nr_vs_glm", digitos = 10)


# B2. Diagnóstico de equidispersión
disp <- razon_dispersion(glm_pois)
ct   <- prueba_cameron_trivedi(y_pois, stats::fitted(glm_pois))
equi <- cbind(disp, ct,
              media_y = mean(y_pois), varianza_y = stats::var(y_pois),
              razon_var_media = stats::var(y_pois) / mean(y_pois))
guardar_tabla(equi, "06_equidispersion")
message("  Razón de dispersión de Pearson: ", round(disp$phi_pearson, 2))


# B3. Alternativas ante sobredispersión
glm_qpois <- stats::glm(f_pois, data = entrena, family = stats::quasipoisson())
glm_nb    <- MASS::glm.nb(f_pois, data = entrena,
                          control = stats::glm.control(maxit = 100))

terminos_clave <- c("(Intercept)", "Temperature", "Humidity", "Wind_speed",
                    "visibilidad_km", "Solar_Radiation", "log_lluvia",
                    "log_nieve", "festivo", "fin_semana")
comp_conteo <- data.frame(
  termino = terminos_clave,
  beta_poisson = stats::coef(glm_pois)[terminos_clave],
  se_poisson = sqrt(diag(stats::vcov(glm_pois)))[terminos_clave],
  se_quasipoisson = sqrt(diag(stats::vcov(glm_qpois)))[terminos_clave],
  beta_binneg = stats::coef(glm_nb)[terminos_clave],
  se_binneg = sqrt(diag(stats::vcov(glm_nb)))[terminos_clave],
  row.names = NULL
)
guardar_tabla(comp_conteo, "06_poisson_quasi_binneg_coeficientes")

lr_nb <- 2 * (as.numeric(stats::logLik(glm_nb)) - as.numeric(stats::logLik(glm_pois)))
pred_pois_pru <- stats::predict(glm_pois, prueba, type = "response")
pred_nb_pru   <- stats::predict(glm_nb, prueba, type = "response")
comp_modelos_conteo <- data.frame(
  modelo = c("Poisson", "Quasi-Poisson", "Binomial negativa (NB2)"),
  logLik = c(as.numeric(stats::logLik(glm_pois)), NA,
             as.numeric(stats::logLik(glm_nb))),
  AIC = c(stats::AIC(glm_pois), NA, stats::AIC(glm_nb)),
  BIC = c(stats::BIC(glm_pois), NA, stats::BIC(glm_nb)),
  parametro_dispersion = c(1, summary(glm_qpois)$dispersion, glm_nb$theta),
  tipo_parametro = c("phi fijo = 1", "phi estimado", "theta (Var = mu + mu^2/theta)"),
  RMSE_prueba = c(rmse(prueba$y_count, pred_pois_pru),
                  rmse(prueba$y_count, pred_pois_pru),
                  rmse(prueba$y_count, pred_nb_pru)),
  MAE_prueba = c(mae(prueba$y_count, pred_pois_pru),
                 mae(prueba$y_count, pred_pois_pru),
                 mae(prueba$y_count, pred_nb_pru)),
  R2_prueba = c(r2(prueba$y_count, pred_pois_pru), r2(prueba$y_count, pred_pois_pru),
                r2(prueba$y_count, pred_nb_pru))
)
comp_modelos_conteo$LR_vs_Poisson <- c(NA, NA, lr_nb)
comp_modelos_conteo$p_valor_LR <- c(NA, NA,
                                    0.5 * stats::pchisq(lr_nb, 1, lower.tail = FALSE))
guardar_tabla(comp_modelos_conteo, "06_comparacion_modelos_conteo")

mu_hat <- stats::fitted(glm_pois)
bins <- data.frame(mu = mu_hat, r2 = (y_pois - mu_hat)^2) %>%
  mutate(grupo = dplyr::ntile(mu, 30)) %>%
  group_by(grupo) %>%
  summarise(media_mu = mean(mu), var_empirica = mean(r2), .groups = "drop")
malla_mu <- seq(min(bins$media_mu), max(bins$media_mu), length.out = 200)
curvas_var <- bind_rows(
  data.frame(mu = malla_mu, varianza = malla_mu, supuesto = "Poisson: Var = mu"),
  data.frame(mu = malla_mu, varianza = summary(glm_qpois)$dispersion * malla_mu,
             supuesto = "Quasi-Poisson: Var = phi mu"),
  data.frame(mu = malla_mu, varianza = malla_mu + malla_mu^2 / glm_nb$theta,
             supuesto = "Binomial negativa: Var = mu + mu^2/theta")
)
g_var <- ggplot() +
  geom_point(data = bins, aes(media_mu, var_empirica), size = 2) +
  geom_line(data = curvas_var, aes(mu, varianza, colour = supuesto),
            linewidth = 1) +
  scale_x_log10() + scale_y_log10() +
  labs(title = "Diagnóstico de equidispersión",
       subtitle = "Puntos: media de (y - mu)^2 en 30 grupos de mu ajustada (Poisson)",
       x = "Media ajustada mu (escala log)", y = "Varianza (escala log)",
       colour = NULL) +
  tema_proyecto() + guides(colour = guide_legend(ncol = 1))
guardar_figura(g_var, "06_equidispersion_funcion_varianza", ancho = 8, alto = 6)

guardar_modelo(list(nr_logit = nr_logit, glm_logit = glm_logit,
                    nr_pois = nr_pois, glm_pois = glm_pois,
                    glm_qpois = glm_qpois, glm_nb = glm_nb,
                    umbral_alerta = umbral_alerta), "06_glm")
message("06 terminado.")