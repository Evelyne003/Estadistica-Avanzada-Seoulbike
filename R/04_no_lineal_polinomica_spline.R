# 04_no_lineal_polinomica_spline.R
source(here::here("R", "00_funciones_auxiliares.R"), encoding = "UTF-8")
seccion("04 | Regresión polinómica y splines con validación cruzada")
datos <- cargar_datos_procesados()
entrena <- datos %>% filter(conjunto == "entrenamiento")
prueba <- datos %>% filter(conjunto == "prueba")
folds <- entrena$fold

rango_temp <- range(datos$Temperature)
rango_hora <- c(0, 23)
bk_temp <- sprintf("Boundary.knots = c(%.4f, %.4f)", rango_temp[1], rango_temp[2])
bk_hora <- sprintf("Boundary.knots = c(%d, %d)", rango_hora[1], rango_hora[2])

# 1. Regresión polinómica (polinomios ortogonales)
grados <- 1:10
f_poly <- lapply(grados, function(d) {
  stats::as.formula(sprintf("y_sqrt ~ poly(Temperature, %d)", d))
})
cv_poly <- cv_lm_formulas(f_poly, entrena, folds,
                          etiquetas = paste0("poly grado ", grados))
cv_poly$parametro <- grados
cv_poly$familia <- "Polinomio"
i_poly_min <- which.min(cv_poly$cv_rmse)
i_poly_1se <- regla_1se(cv_poly$cv_rmse, cv_poly$cv_se, grados)
grado_opt  <- grados[i_poly_1se]
message("  Polinomio: grado mínimo CV = ", grados[i_poly_min],
        "; grado 1-SE = ", grado_opt)

# Pruebas F anidadas (ANOVA secuencial) como contraste inferencial clásico
m_poly_lista <- lapply(f_poly[1:6], stats::lm, data = entrena)
anova_poly <- do.call(stats::anova, m_poly_lista)
anova_poly_tab <- data.frame(grado = 1:6, gl_residual = anova_poly$Res.Df,
                             RSS = anova_poly$RSS, F = anova_poly$F,
                             p_valor = anova_poly$`Pr(>F)`)
guardar_tabla(anova_poly_tab, "04_anova_polinomios")

# 2. B-splines cúbicos y splines naturales 
df_bs <- 3:20
f_bs <- lapply(df_bs, function(k) {
  stats::as.formula(sprintf("y_sqrt ~ bs(Temperature, df = %d, degree = 3, %s)",
                            k, bk_temp))
})
cv_bs <- cv_lm_formulas(f_bs, entrena, folds, etiquetas = paste0("bs df ", df_bs))
cv_bs$parametro <- df_bs
cv_bs$familia <- "B-spline cúbico (bs)"
df_bs_opt <- df_bs[regla_1se(cv_bs$cv_rmse, cv_bs$cv_se, df_bs)]

df_ns <- 1:20
f_ns <- lapply(df_ns, function(k) {
  stats::as.formula(sprintf("y_sqrt ~ ns(Temperature, df = %d, %s)", k, bk_temp))
})
cv_ns <- cv_lm_formulas(f_ns, entrena, folds, etiquetas = paste0("ns df ", df_ns))
cv_ns$parametro <- df_ns
cv_ns$familia <- "Spline natural (ns)"
df_ns_opt <- df_ns[regla_1se(cv_ns$cv_rmse, cv_ns$cv_se, df_ns)]
message("  bs: df 1-SE = ", df_bs_opt, "; ns: df 1-SE = ", df_ns_opt)

cv_temperatura <- rbind(cv_poly, cv_bs, cv_ns)
guardar_tabla(cv_temperatura, "04_cv_temperatura")

seleccion_temp <- data.frame(
  familia = c("Polinomio", "B-spline cúbico (bs)", "Spline natural (ns)"),
  parametro = c("grado", "df", "df"),
  valor_min_cv = c(grados[i_poly_min], df_bs[which.min(cv_bs$cv_rmse)],
                   df_ns[which.min(cv_ns$cv_rmse)]),
  valor_1se = c(grado_opt, df_bs_opt, df_ns_opt),
  cv_rmse_1se = c(cv_poly$cv_rmse[i_poly_1se],
                  cv_bs$cv_rmse[df_bs == df_bs_opt],
                  cv_ns$cv_rmse[df_ns == df_ns_opt])
)
guardar_tabla(seleccion_temp, "04_seleccion_parametros_temperatura")

g_cv <- ggplot(cv_temperatura, aes(parametro, cv_rmse, colour = familia)) +
  geom_line() + geom_point(size = 1.5) +
  geom_errorbar(aes(ymin = cv_rmse - cv_se, ymax = cv_rmse + cv_se),
                width = 0.25, alpha = 0.6) +
  facet_wrap(~ familia, scales = "free_x") +
  labs(title = "Validación cruzada (k = 10) para la temperatura",
       subtitle = "Barras: ±1 error estándar; respuesta sqrt(y)",
       x = "Grado (polinomio) o grados de libertad (splines)",
       y = "RMSE de validación (escala sqrt)") +
  tema_proyecto() + theme(legend.position = "none")
guardar_figura(g_cv, "04_cv_temperatura", ancho = 11, alto = 4.5)

# Curvas ajustadas con los parámetros elegidos
m_lineal_t <- stats::lm(y_sqrt ~ Temperature, data = entrena)
m_poly_t   <- stats::lm(f_poly[[grado_opt]], data = entrena)
m_bs_t     <- stats::lm(f_bs[[which(df_bs == df_bs_opt)]], data = entrena)
m_ns_t     <- stats::lm(f_ns[[which(df_ns == df_ns_opt)]], data = entrena)
malla <- data.frame(Temperature = seq(rango_temp[1], rango_temp[2],
                                      length.out = 300))
curvas <- bind_rows(
  data.frame(malla, ajuste = stats::predict(m_lineal_t, malla), modelo = "Lineal"),
  data.frame(malla, ajuste = stats::predict(m_poly_t, malla),
             modelo = paste0("Polinomio grado ", grado_opt)),
  data.frame(malla, ajuste = stats::predict(m_bs_t, malla),
             modelo = paste0("bs df = ", df_bs_opt)),
  data.frame(malla, ajuste = stats::predict(m_ns_t, malla),
             modelo = paste0("ns df = ", df_ns_opt))
)
set.seed(SEMILLA)
muestra <- entrena[sample(nrow(entrena), 2500), ]
g_curvas <- ggplot() +
  geom_point(data = muestra, aes(Temperature, y_sqrt), alpha = 0.15, size = 0.6) +
  geom_line(data = curvas, aes(Temperature, ajuste, colour = modelo),
            linewidth = 1) +
  labs(title = "Ajustes no lineales de sqrt(demanda) sobre la temperatura",
       x = "Temperatura (°C)", y = "sqrt(bicicletas/hora)", colour = NULL) +
  tema_proyecto()
guardar_figura(g_curvas, "04_curvas_temperatura")

# 3. Spline natural para la hora
termino_ns_hora <- function(k) {
  interiores <- seq(rango_hora[1], rango_hora[2], length.out = k + 1)[-c(1, k + 1)]
  if (length(interiores) == 0) {
    return(sprintf("ns(Hour, df = 1, %s)", bk_hora))
  }
  sprintf("ns(Hour, knots = c(%s), %s)",
          paste(sprintf("%.4f", interiores), collapse = ", "), bk_hora)
}
df_h <- 3:20
f_h <- lapply(df_h, function(k) {
  stats::as.formula(paste("y_sqrt ~", termino_ns_hora(k)))
})
cv_hora <- cv_lm_formulas(f_h, entrena, folds, etiquetas = paste0("ns hora df ", df_h))
cv_hora$parametro <- df_h
df_h_opt <- df_h[regla_1se(cv_hora$cv_rmse, cv_hora$cv_se, df_h)]
cv_factor_hora <- cv_lm_formulas(list(y_sqrt ~ hora_f), entrena, folds,
                                 etiquetas = "factor hora (23 gl)")
cv_hora <- rbind(cv_hora[, c("modelo", "cv_rmse", "cv_se")], cv_factor_hora)
guardar_tabla(cv_hora, "04_cv_hora")
message("  ns(Hour): df 1-SE = ", df_h_opt)

m_h <- stats::lm(f_h[[which(df_h == df_h_opt)]], data = entrena)
malla_h <- data.frame(Hour = seq(0, 23, length.out = 200))
perfil_obs <- entrena %>% group_by(Hour) %>%
  summarise(media = mean(y_sqrt), .groups = "drop")
g_hora <- ggplot() +
  geom_point(data = perfil_obs, aes(Hour, media), colour = "#D7301F", size = 2) +
  geom_line(data = data.frame(malla_h, ajuste = stats::predict(m_h, malla_h)),
            aes(Hour, ajuste), linewidth = 1, colour = "#2C7FB8") +
  labs(title = paste0("Spline natural para la hora (df = ", df_h_opt, ")"),
       subtitle = "Puntos rojos: media observada de sqrt(y) por hora",
       x = "Hora del día", y = "sqrt(bicicletas/hora)") +
  tema_proyecto()
guardar_figura(g_hora, "04_spline_hora")

# 4. Modelo aditivo final y comparación con el modelo lineal
covariables <- "Humidity + Wind_speed + visibilidad_km + Solar_Radiation + log_lluvia + log_nieve + estacion + festivo + fin_semana"
f_lineal <- stats::as.formula(paste("y_sqrt ~ Temperature + hora_f +", covariables))
f_poly_ad <- stats::as.formula(paste0("y_sqrt ~ poly(Temperature, ", grado_opt,
                                      ") + hora_f + ", covariables))
f_ns_ad <- stats::as.formula(paste0(
  "y_sqrt ~ ns(Temperature, df = ", df_ns_opt, ", ", bk_temp, ") + ",
  termino_ns_hora(df_h_opt), " + ", covariables))
f_ns_ad_factor <- stats::as.formula(paste0(
  "y_sqrt ~ ns(Temperature, df = ", df_ns_opt, ", ", bk_temp, ") + hora_f + ",
  covariables))
f_bs_ad <- stats::as.formula(paste0(
  "y_sqrt ~ bs(Temperature, df = ", df_bs_opt, ", ", bk_temp, ") + hora_f + ",
  covariables))

formulas_finales <- list(f_lineal, f_poly_ad, f_bs_ad, f_ns_ad_factor, f_ns_ad)
nombres_finales <- c("Lineal (temp lineal + hora factor)",
                     paste0("Polinomio grado ", grado_opt, " + hora factor"),
                     paste0("bs(temp, ", df_bs_opt, ") + hora factor"),
                     paste0("ns(temp, ", df_ns_opt, ") + hora factor"),
                     paste0("ns(temp, ", df_ns_opt, ") + ns(hora, ", df_h_opt, ")"))
cv_finales <- cv_lm_formulas(formulas_finales, entrena, folds,
                             etiquetas = nombres_finales)
modelos_finales <- lapply(formulas_finales, stats::lm, data = entrena)
cv_finales$n_parametros <- vapply(modelos_finales, function(m) length(stats::coef(m)),
                                  numeric(1))
cv_finales$AIC <- vapply(modelos_finales, stats::AIC, numeric(1))
cv_finales$RMSE_prueba_sqrt <- vapply(modelos_finales, function(m)
  rmse(prueba$y_sqrt, stats::predict(m, prueba)), numeric(1))
cv_finales$RMSE_prueba_original <- vapply(modelos_finales, function(m)
  rmse(prueba$y_cont, pmax(stats::predict(m, prueba), 0)^2), numeric(1))
cv_finales$R2_prueba_original <- vapply(modelos_finales, function(m)
  r2(prueba$y_cont, pmax(stats::predict(m, prueba), 0)^2), numeric(1))
guardar_tabla(cv_finales, "04_comparacion_modelos_aditivos")

# Prueba F
anova_lin_ns <- stats::anova(modelos_finales[[1]], modelos_finales[[4]])
guardar_tabla(data.frame(modelo = c("Lineal", "ns(temperatura)"),
                         gl_residual = anova_lin_ns$Res.Df,
                         RSS = anova_lin_ns$RSS, F = anova_lin_ns$F,
                         p_valor = anova_lin_ns$`Pr(>F)`),
              "04_anova_lineal_vs_spline")

guardar_modelo(list(grado_poly = grado_opt, df_bs = df_bs_opt, df_ns = df_ns_opt,
                    df_hora = df_h_opt, modelos = setNames(modelos_finales,
                                                           nombres_finales)),
               "04_modelos_no_lineales")
message("04 terminado.")

