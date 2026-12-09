# 00_funciones_auxiliares.R

# 1. Paquetes requeridos
PAQUETES_REQUERIDOS <- c(
  "here", # rutas relativas reproducibles
  "readr", # lectura robusta del CSV con codificación latin1
  "dplyr", # manipulación de datos
  "tidyr", # reestructuración (pivot_longer)
  "ggplot2", # gráficos
  "glmnet", # Ridge, Lasso, Lasso adaptativo y Garrote no negativo
  "lmtest", # prueba de Breusch-Pagan
  "sandwich", # errores estándar robustos HC3
  "car", # factores de inflación de varianza (VIF / GVIF)
  "MASS", # dataset Boston, Box-Cox y regresión binomial negativa
  "knitr", # tablas del reporte
  "rmarkdown" # compilación del reporte
)

verificar_paquetes <- function(paquetes = PAQUETES_REQUERIDOS) {
  faltantes <- paquetes[!vapply(paquetes, requireNamespace, logical(1),
                                quietly = TRUE)]
  if (length(faltantes) > 0) {
    stop(
      "Faltan paquetes de R: ", paste(faltantes, collapse = ", "), ".\n",
      "Instálalos con:\n  install.packages(c(",
      paste0('"', faltantes, '"', collapse = ", "), "))\n",
      "o ejecuta: source(\"instalar_paquetes.R\")",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

verificar_paquetes()

suppressPackageStartupMessages({
  library(here)
  library(readr)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(glmnet)
  library(lmtest)
  library(sandwich)
  library(car)
  library(splines)
})

# 2. Configuración global de reproducibilidad
SEMILLA <- 2026L # semilla única para todo el proyecto
K_FOLDS <- 10L # número de pliegues de la validación cruzada
PROP_ENTRENA <- 0.70 # proporción del conjunto de entrenamiento
PERCENTIL_ALERTA <- 0.80 # percentil que define la alerta de saturación

options(stringsAsFactors = FALSE, scipen = 999, digits = 6)

# 3. Rutas relativas 
RUTA_RAW <- here::here("data", "raw", "SeoulBikeData.csv")
RUTA_PROCESADO <- here::here("data", "processed", "seoul_bike_procesado.rds")
RUTA_PROC_CSV <- here::here("data", "processed", "seoul_bike_procesado.csv")
DIR_TABLAS <- here::here("outputs", "tables")
DIR_FIGURAS <- here::here("outputs", "figures")
DIR_MODELOS <- here::here("outputs", "models")

crear_directorios <- function() {
  for (d in c(dirname(RUTA_PROCESADO), DIR_TABLAS, DIR_FIGURAS, DIR_MODELOS)) {
    if (!dir.exists(d)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  }
  invisible(TRUE)
}
crear_directorios()

# 4. Utilidades de entrada/salida
seccion <- function(texto) {
  linea <- strrep("=", 78)
  message("\n", linea, "\n", texto, "\n", linea)
}

guardar_tabla <- function(df, nombre, digitos = 6) {
  df <- as.data.frame(df)
  es_num <- vapply(df, is.numeric, logical(1))
  df[es_num] <- lapply(df[es_num], function(x) {
    x <- signif(x, digitos)
    x[!is.na(x) & x == 0] <- 0   # evita imprimir "-0"
    x
  })
  ruta <- file.path(DIR_TABLAS, paste0(nombre, ".csv"))
  readr::write_csv(df, ruta)
  message("  [tabla]  ", basename(ruta))
  invisible(ruta)
}

leer_tabla <- function(nombre) {
  ruta <- file.path(DIR_TABLAS, paste0(nombre, ".csv"))
  if (!file.exists(ruta)) stop("No existe la tabla: ", ruta, call. = FALSE)
  as.data.frame(readr::read_csv(ruta, show_col_types = FALSE))
}

guardar_figura <- function(grafico, nombre, ancho = 8, alto = 5, dpi = 150) {
  ruta <- file.path(DIR_FIGURAS, paste0(nombre, ".png"))
  ggplot2::ggsave(ruta, plot = grafico, width = ancho, height = alto,
                  dpi = dpi, bg = "white")
  message("  [figura] ", basename(ruta))
  invisible(ruta)
}

# Para gráficos de R base 
guardar_figura_base <- function(funcion_grafico, nombre, ancho = 8, alto = 5,
                                dpi = 150) {
  ruta <- file.path(DIR_FIGURAS, paste0(nombre, ".png"))
  grDevices::png(ruta, width = ancho, height = alto, units = "in", res = dpi)
  on.exit(grDevices::dev.off(), add = TRUE)
  funcion_grafico()
  message("  [figura] ", basename(ruta))
  invisible(ruta)
}

guardar_modelo <- function(objeto, nombre) {
  ruta <- file.path(DIR_MODELOS, paste0(nombre, ".rds"))
  saveRDS(objeto, ruta)
  message("  [modelo] ", basename(ruta))
  invisible(ruta)
}

cargar_datos_procesados <- function() {
  if (!file.exists(RUTA_PROCESADO)) {
    stop("No existe ", RUTA_PROCESADO,
         ". Ejecuta primero R/01_ingesta_y_justificacion.R", call. = FALSE)
  }
  readRDS(RUTA_PROCESADO)
}

# Por formato académico (APA 7), el título de cada figura va en el pie del documento (encima de la figura) y no dentro de la imagen
tema_proyecto <- function() {
  titulos <- isTRUE(getOption("seoul.titulos_en_figuras", FALSE))
  tema <- ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold"),
      legend.position = "bottom",
      panel.grid.minor = ggplot2::element_blank()
    )
  if (!titulos) {
    tema <- tema + ggplot2::theme(plot.title = ggplot2::element_blank(),
                                  plot.subtitle = ggplot2::element_blank())
  }
  tema
}

# 5. Métricas de desempeño
rmse <- function(y, yhat) sqrt(mean((y - yhat)^2))
mae <- function(y, yhat) mean(abs(y - yhat))
r2 <- function(y, yhat) 1 - sum((y - yhat)^2) / sum((y - mean(y))^2)

# AUC mediante el estadístico U de Mann-Whitney (equivalente al área ROC)
auc_mann_whitney <- function(prob, y) {
  y <- as.integer(y)
  n1 <- sum(y == 1L); n0 <- sum(y == 0L)
  if (n1 == 0L || n0 == 0L) return(NA_real_)
  rangos <- rank(prob)
  (sum(rangos[y == 1L]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

matriz_confusion <- function(y, prob, umbral = 0.5) {
  pred <- as.integer(prob >= umbral)
  vp <- sum(pred == 1L & y == 1L); vn <- sum(pred == 0L & y == 0L)
  fp <- sum(pred == 1L & y == 0L); fn <- sum(pred == 0L & y == 1L)
  data.frame(
    umbral        = umbral,
    VP = vp, FP = fp, VN = vn, FN = fn,
    exactitud     = (vp + vn) / length(y),
    sensibilidad  = ifelse(vp + fn > 0, vp / (vp + fn), NA_real_),
    especificidad = ifelse(vn + fp > 0, vn / (vn + fp), NA_real_),
    precision     = ifelse(vp + fp > 0, vp / (vp + fp), NA_real_)
  )
}

# 6. Validación cruzada
# Asigna cada observación a uno de k pliegues balanceados y aleatorios.
crear_folds <- function(n, k = K_FOLDS, semilla = SEMILLA) {
  set.seed(semilla)
  sample(rep(seq_len(k), length.out = n))
}

# Validación cruzada k-fold para una lista de fórmulas de lm().
# Devuelve el RMSE medio de validación y su error estándar por fórmula.
cv_lm_formulas <- function(formulas, datos, folds, etiquetas = NULL) {
  if (is.null(etiquetas)) etiquetas <- vapply(formulas, deparse1, character(1))
  k <- max(folds)
  res <- lapply(seq_along(formulas), function(i) {
    errores <- vapply(seq_len(k), function(f) {
      entrena <- datos[folds != f, , drop = FALSE]
      valida  <- datos[folds == f, , drop = FALSE]
      ajuste  <- stats::lm(formulas[[i]], data = entrena)
      y_val   <- stats::model.response(stats::model.frame(formulas[[i]], valida))
      rmse(y_val, stats::predict(ajuste, newdata = valida))
    }, numeric(1))
    data.frame(modelo = etiquetas[i], cv_rmse = mean(errores),
               cv_se = stats::sd(errores) / sqrt(k))
  })
  do.call(rbind, res)
}

# Regla de un error estándar: el modelo más simple cuyo error no excede
regla_1se <- function(cv_rmse, cv_se, complejidad) {
  i_min  <- which.min(cv_rmse)
  limite <- cv_rmse[i_min] + cv_se[i_min]
  candidatos <- which(cv_rmse <= limite)
  candidatos[which.min(complejidad[candidatos])]
}

# 7. Ingeniería de variables
# Codificación cíclica de la hora: hora 23 y hora 0 quedan contiguas.
# Dos armónicos capturan los dos picos diarios (mañana y tarde).
codificacion_ciclica <- function(hora, periodo = 24, armonicos = 2) {
  salida <- list()
  for (a in seq_len(armonicos)) {
    salida[[paste0("hora_sin", a)]] <- sin(2 * pi * a * hora / periodo)
    salida[[paste0("hora_cos", a)]] <- cos(2 * pi * a * hora / periodo)
  }
  as.data.frame(salida)
}

# Escalado con media y desviación del entrenamiento (evita fuga de información)
escalar_con_referencia <- function(X, centro, escala) {
  escala[escala == 0] <- 1
  sweep(sweep(X, 2, centro, "-"), 2, escala, "/")
}

# 8. Diagnósticos de regresión
bp_manual <- function(residuos, X, pesos = NULL) {
  X <- as.matrix(X)
  if (!is.null(pesos)) residuos <- residuos * sqrt(pesos)
  e2  <- residuos^2
  aux <- stats::lm.fit(cbind(1, X), e2)
  r2_aux <- 1 - sum(aux$residuals^2) / sum((e2 - mean(e2))^2)
  gl  <- ncol(X)
  est <- length(e2) * r2_aux
  data.frame(estadistico_LM = est, gl = gl,
             p_valor = stats::pchisq(est, df = gl, lower.tail = FALSE))
}

tabla_vif <- function(modelo) {
  v <- car::vif(modelo)
  if (is.matrix(v)) {
    data.frame(variable = rownames(v), GVIF = v[, "GVIF"], gl = v[, "Df"],
               GVIF_ajustado = v[, "GVIF^(1/(2*Df))"],
               VIF_equivalente = v[, "GVIF^(1/(2*Df))"]^2,
               row.names = NULL)
  } else {
    data.frame(variable = names(v), GVIF = as.numeric(v), gl = 1,
               GVIF_ajustado = sqrt(as.numeric(v)),
               VIF_equivalente = as.numeric(v), row.names = NULL)
  }
}

tabla_coeficientes <- function(modelo, vcov_mat = NULL, nombre_modelo = "") {
  b  <- stats::coef(modelo)
  V  <- if (is.null(vcov_mat)) stats::vcov(modelo) else vcov_mat
  se <- sqrt(diag(V))
  gl <- stats::df.residual(modelo)
  t  <- b / se
  data.frame(modelo = nombre_modelo, termino = names(b), estimacion = b,
             error_estandar = se, estadistico_t = t,
             p_valor = 2 * stats::pt(abs(t), df = gl, lower.tail = FALSE),
             row.names = NULL)
}

# 9. Newton-Raphson desde cero para GLM canónicos (logística y Poisson)
log_verosimilitud_glm <- function(beta, X, y, familia) {
  eta <- drop(X %*% beta)
  if (familia == "binomial") {
    # log(1 + exp(eta)) estable numéricamente
    sum(y * eta - (pmax(eta, 0) + log1p(exp(-abs(eta)))))
  } else {
    sum(y * eta - exp(eta) - lgamma(y + 1))
  }
}

newton_raphson_glm <- function(X, y, familia = c("binomial", "poisson"),
                               tol = 1e-10, max_iter = 100, verbose = FALSE) {
  familia <- match.arg(familia)
  X <- as.matrix(X); y <- as.numeric(y)
  p <- ncol(X)
  beta <- rep(0, p); names(beta) <- colnames(X)
  if (familia == "poisson") {
    # punto inicial: intercepto = log(media) evita desbordes de exp(eta)
    beta[1] <- log(mean(y))
  }
  ll <- log_verosimilitud_glm(beta, X, y, familia)
  historia <- data.frame(iteracion = 0L, log_verosimilitud = ll,
                         norma_gradiente = NA_real_, norma_paso = NA_real_,
                         halvings = 0L)
  convergio <- FALSE
  for (it in seq_len(max_iter)) {
    eta <- drop(X %*% beta)
    mu  <- if (familia == "binomial") stats::plogis(eta) else exp(eta)
    w   <- if (familia == "binomial") mu * (1 - mu) else mu
    gradiente <- drop(crossprod(X, y - mu))                 # score U(beta)
    info      <- crossprod(X, X * w)                        # -H = X'WX
    paso      <- drop(solve(info, gradiente))               # -H^{-1} U
    t_paso <- 1; halvings <- 0L
    repeat {
      beta_nueva <- beta + t_paso * paso
      ll_nueva   <- log_verosimilitud_glm(beta_nueva, X, y, familia)
      if (is.finite(ll_nueva) && ll_nueva >= ll - 1e-12) break
      t_paso <- t_paso / 2; halvings <- halvings + 1L
      if (halvings > 30L) stop("Newton-Raphson: no se logró ascenso.")
    }
    cambio <- max(abs(beta_nueva - beta))
    beta <- beta_nueva
    ll <- ll_nueva
    historia <- rbind(historia, data.frame(
      iteracion = it, log_verosimilitud = ll,
      norma_gradiente = sqrt(sum(gradiente^2)), norma_paso = cambio,
      halvings = halvings))
    if (verbose) message(sprintf("iter %2d  logL = %.6f  |paso| = %.3e",
                                 it, ll, cambio))
    if (cambio < tol) {
      convergio <- TRUE
      break
    }
  }
  # Covarianza en el óptimo
  eta <- drop(X %*% beta)
  mu  <- if (familia == "binomial") stats::plogis(eta) else exp(eta)
  w   <- if (familia == "binomial") mu * (1 - mu) else mu
  info <- crossprod(X, X * w)
  vcov_beta <- solve(info)
  dimnames(vcov_beta) <- list(colnames(X), colnames(X))
  gradiente_final <- drop(crossprod(X, y - mu))
  list(coeficientes = beta,
       errores_estandar = sqrt(diag(vcov_beta)),
       vcov = vcov_beta,
       log_verosimilitud = ll,
       iteraciones = nrow(historia) - 1L,
       convergio = convergio,
       norma_gradiente_final = sqrt(sum(gradiente_final^2)),
       historia = historia,
       ajustados = mu,
       familia = familia)
}

# 10. Diagnóstico de equidispersión para Poisson
# Prueba de regresión de Cameron y Trivedi (1990):
#   H0: Var(y) = mu   vs   H1: Var(y) = mu + alpha * mu^2 (alpha > 0)
# Regresión auxiliar sin intercepto: ((y - mu)^2 - y) / mu = alpha * mu + error
prueba_cameron_trivedi <- function(y, mu) {
  z   <- ((y - mu)^2 - y) / mu
  aux <- stats::lm(z ~ mu - 1)
  s   <- summary(aux)$coefficients
  data.frame(alpha = s[1, 1], error_estandar = s[1, 2], estadistico_t = s[1, 3],
             p_valor_unilateral = stats::pt(s[1, 3], df = aux$df.residual,
                                            lower.tail = FALSE))
}

razon_dispersion <- function(modelo) {
  pearson <- sum(stats::residuals(modelo, type = "pearson")^2)
  data.frame(
    chi2_pearson = pearson,
    gl_residual  = stats::df.residual(modelo),
    phi_pearson  = pearson / stats::df.residual(modelo),
    devianza     = stats::deviance(modelo),
    phi_devianza = stats::deviance(modelo) / stats::df.residual(modelo)
  )
}

message("00_funciones_auxiliares.R cargado (semilla = ", SEMILLA,
        ", raíz del proyecto = ", here::here(), ")")
