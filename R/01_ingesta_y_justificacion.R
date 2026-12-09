# 01_ingesta_y_justificacion.R
source(here::here("R", "00_funciones_auxiliares.R"), encoding = "UTF-8")
seccion("01 | Ingesta y justificación de variables")

# 1. Lectura del archivo crudo
if (!file.exists(RUTA_RAW)) {
  stop(
    "No se encontró ", RUTA_RAW, ".\n",
    "Descarga el dataset desde https://archive.ics.uci.edu/dataset/560/",
    "seoul+bike+sharing+demand y coloca SeoulBikeData.csv en data/raw/.\n",
    "Consulta la sección 'Obtención de los datos' del README.",
    call. = FALSE
  )
}
crudo <- readr::read_csv(
  RUTA_RAW,
  locale = readr::locale(encoding = "latin1"),
  col_types = readr::cols(.default = readr::col_character()),
  show_col_types = FALSE
)
crudo <- as.data.frame(crudo)
message("  Dimensiones del archivo crudo: ", nrow(crudo), " x ", ncol(crudo))

# 2. Estandarización de nombres (validada por patrón, no sólo por posición)
patrones <- c(
  Date = "^Date", Rented_Bike_Count = "^Rented", Hour = "^Hour",
  Temperature = "^Temp", Humidity = "^Humid", Wind_speed = "^Wind",
  Visibility = "^Visib", Dew_point_temperature = "^Dew",
  Solar_Radiation = "^Solar", Rainfall = "^Rain", Snowfall = "^Snow",
  Seasons = "^Season", Holiday = "^Holiday", Functioning_Day = "^Functioning"
)
encabezados <- sub("^﻿", "", names(crudo))  # elimina BOM si existiera
if (ncol(crudo) != length(patrones)) {
  stop("Se esperaban 14 columnas y el archivo tiene ", ncol(crudo), ".",
       call. = FALSE)
}

posiciones <- vapply(patrones, function(pat) {
  idx <- grep(pat, trimws(encabezados), ignore.case = TRUE)
  if (length(idx) != 1L) NA_integer_ else idx
}, integer(1))
if (anyNA(posiciones)) {
  stop("No se identificaron sin ambigüedad las columnas: ",
       paste(names(posiciones)[is.na(posiciones)], collapse = ", "),
       ". Encabezados leídos: ", paste(encabezados, collapse = " | "),
       call. = FALSE)
}
crudo <- crudo[, posiciones]
names(crudo) <- names(patrones)

# 3. Tipos de datos
convertir_fecha <- function(x) {
  f <- as.Date(x, format = "%d/%m/%Y") # formato UCI: dd/mm/aaaa
  faltan <- is.na(f)
  if (any(faltan)) f[faltan] <- as.Date(x[faltan], format = "%Y-%m-%d")
  if (any(is.na(f))) stop("Fechas no reconocidas: ",
                          paste(head(x[is.na(f)]), collapse = ", "))
  f
}

numericas <- c("Rented_Bike_Count", "Hour", "Temperature", "Humidity",
               "Wind_speed", "Visibility", "Dew_point_temperature",
               "Solar_Radiation", "Rainfall", "Snowfall")
datos <- crudo
datos$Date <- convertir_fecha(datos$Date)
datos[numericas] <- lapply(datos[numericas], function(x) as.numeric(trimws(x)))
# Normalización de las variables categóricas (espacios y mayúsculas)
normalizar_texto <- function(x) tools::toTitleCase(tolower(trimws(x)))
datos$Seasons <- normalizar_texto(datos$Seasons)          # Winter, ...
datos$Holiday <- normalizar_texto(datos$Holiday)          # Holiday / No Holiday
datos$Functioning_Day <- normalizar_texto(datos$Functioning_Day)  # Yes / No
stopifnot(all(datos$Seasons %in% c("Winter", "Spring", "Summer", "Autumn")),
          all(datos$Holiday %in% c("Holiday", "No Holiday")),
          all(datos$Functioning_Day %in% c("Yes", "No")))

# 4. Auditoría de calidad

auditoria <- data.frame(
  variable   = names(datos),
  tipo       = vapply(datos, function(x) class(x)[1], character(1)),
  n_faltantes = vapply(datos, function(x) sum(is.na(x)), numeric(1)),
  n_unicos   = vapply(datos, function(x) length(unique(x)), numeric(1)),
  minimo     = vapply(datos, function(x) if (is.numeric(x)) min(x, na.rm = TRUE)
                      else NA_real_, numeric(1)),
  maximo     = vapply(datos, function(x) if (is.numeric(x)) max(x, na.rm = TRUE)
                      else NA_real_, numeric(1)),
  row.names = NULL
)
guardar_tabla(auditoria, "01_auditoria_calidad")

n_duplicados <- sum(duplicated(datos[, c("Date", "Hour")]))
message("  Registros duplicados (fecha, hora): ", n_duplicados)
if (any(auditoria$n_faltantes > 0)) {
  stop("Existen valores faltantes; revisar 01_auditoria_calidad.csv")
}

tabla_operacion <- datos %>%
  group_by(Functioning_Day) %>%
  summarise(n_registros = n(),
            rentas_media = mean(Rented_Bike_Count),
            rentas_max = max(Rented_Bike_Count),
            .groups = "drop")
guardar_tabla(tabla_operacion, "01_dias_operativos")

n_original <- nrow(datos)
datos <- datos %>% filter(Functioning_Day == "Yes")
message("  Registros eliminados por día no operativo: ", n_original - nrow(datos))

# 5. Ingeniería de variables
datos <- datos %>%
  arrange(Date, Hour) %>%
  mutate(
    # calendario 
    mes = factor(as.integer(format(Date, "%m")), levels = 1:12),
    dia_semana = factor(as.integer(format(Date, "%u")), levels = 1:7,
                          labels = c("Lun", "Mar", "Mie", "Jue", "Vie",
                                     "Sab", "Dom")),
    fin_semana = as.integer(as.integer(format(Date, "%u")) >= 6),
    festivo = as.integer(Holiday == "Holiday"),
    estacion = factor(Seasons,
                          levels = c("Winter", "Spring", "Summer", "Autumn")),
    hora_f = factor(Hour, levels = 0:23),
    # transformaciones de clima 
    visibilidad_km = Visibility / 100, # 10 m -> km
    log_lluvia = log1p(Rainfall), # asimetría extrema, muchos ceros
    log_nieve = log1p(Snowfall),
    lluvia_ind = as.integer(Rainfall > 0),
    nieve_ind = as.integer(Snowfall > 0)
  ) %>%
  bind_cols(codificacion_ciclica(.$Hour, periodo = 24, armonicos = 2))

# 6. Variables objetivo (tres versiones del mismo fenómeno)
umbral_alerta <- as.numeric(stats::quantile(datos$Rented_Bike_Count,
                                            probs = PERCENTIL_ALERTA, type = 7))
datos <- datos %>%
  mutate(
    y_cont = as.numeric(Rented_Bike_Count),   # regresión gaussiana
    y_sqrt = sqrt(y_cont), # escala estabilizada
    alerta_saturacion = as.integer(Rented_Bike_Count >= umbral_alerta),
    y_bin = alerta_saturacion, # regresión logística
    y_count = as.integer(Rented_Bike_Count) # regresión Poisson
  )
message("  Umbral de alerta (percentil ", 100 * PERCENTIL_ALERTA, "): ",
        umbral_alerta, " bicicletas/hora; prevalencia = ",
        round(mean(datos$y_bin), 4))

objetivos <- data.frame(
  objetivo = c("y_cont", "y_bin (alerta_saturacion)", "y_count"),
  definicion = c("Rented_Bike_Count como variable continua",
                 paste0("1 si Rented_Bike_Count >= P", 100 * PERCENTIL_ALERTA,
                        " = ", umbral_alerta),
                 "Rented_Bike_Count como entero no negativo"),
  modelo_asociado = c("MCO, WLS, polinomios, splines, Ridge/Lasso/Garrote",
                      "Regresión logística (Newton-Raphson y glm)",
                      "Regresión Poisson / quasi-Poisson / binomial negativa"),
  media = c(mean(datos$y_cont), mean(datos$y_bin), mean(datos$y_count)),
  varianza = c(var(datos$y_cont), var(datos$y_bin), var(datos$y_count)),
  minimo = c(min(datos$y_cont), min(datos$y_bin), min(datos$y_count)),
  maximo = c(max(datos$y_cont), max(datos$y_bin), max(datos$y_count))
)
guardar_tabla(objetivos, "01_variables_objetivo")

# 7. Partición entrenamiento/prueba y pliegues de validación cruzada
set.seed(SEMILLA)
datos$conjunto <- "prueba"
for (est in levels(datos$estacion)) {
  idx <- which(datos$estacion == est)
  elegidos <- sample(idx, size = round(PROP_ENTRENA * length(idx)))
  datos$conjunto[elegidos] <- "entrenamiento"
}
datos$conjunto <- factor(datos$conjunto, levels = c("entrenamiento", "prueba"))
datos$fold <- NA_integer_
es_ent <- datos$conjunto == "entrenamiento"
datos$fold[es_ent] <- crear_folds(sum(es_ent), k = K_FOLDS, semilla = SEMILLA)

particion <- datos %>%
  group_by(conjunto) %>%
  summarise(n = n(), media_y = mean(y_cont), prevalencia_alerta = mean(y_bin),
            .groups = "drop")
guardar_tabla(particion, "01_particion")

# 8. Justificación explícita de cada variable
cor_y <- function(v) round(stats::cor(datos[[v]], datos$y_cont), 3)
justificacion <- data.frame(
  variable = c("Date", "Rented_Bike_Count", "Hour", "Temperature", "Humidity",
               "Wind_speed", "Visibility", "Dew_point_temperature",
               "Solar_Radiation", "Rainfall", "Snowfall", "Seasons",
               "Holiday", "Functioning_Day", "mes", "dia_semana",
               "hora_sin1..hora_cos2"),
  decision = c("Derivada / excluida como predictor",
               "Objetivo (y_cont, y_bin, y_count)",
               "Incluida (factor, spline o codificación cíclica)",
               "Incluida", "Incluida", "Incluida",
               "Transformada (visibilidad_km)",
               "Excluida de MCO/WLS/GLM; usada en PCA y penalización",
               "Incluida",
               "Transformada (log_lluvia = log1p)",
               "Transformada (log_nieve = log1p)",
               "Incluida como factor (estacion); excluida en logística",
               "Transformada (festivo 0/1)",
               "Usada para filtrar y luego excluida",
               "Excluida de los modelos",
               "Resumida en fin_semana (0/1)",
               "Derivadas para la regresión logística"),
  justificacion = c(
    "La fecha como tal no es un predictor numérico útil; de ella se derivan mes, día de la semana y fin de semana, que capturan patrones de calendario.",
    paste0("Fenómeno de interés. Es un conteo horario con media ",
           round(mean(datos$y_cont), 1), " y varianza ",
           round(var(datos$y_cont), 1),
           ": la varianza muy superior a la media anticipa sobredispersión."),
    "La demanda tiene dos picos (08 h y 18 h) que ninguna función lineal capta: se usa como factor (24 niveles) en MCO/Poisson, como spline natural en el script 04 y con senos/cosenos en la logística para evitar separación.",
    paste0("Principal determinante climático (r = ", cor_y("Temperature"),
           ") con relación no lineal (se modela con polinomios y splines)."),
    paste0("Correlación negativa con la demanda (r = ", cor_y("Humidity"),
           "); aporta información distinta a la temperatura."),
    paste0("Efecto débil (r = ", cor_y("Wind_speed"),
           ") pero plausible; se conserva y la penalización decide su peso."),
    "Las unidades originales (10 m) inflan su varianza; se reexpresa en km para que su coeficiente sea interpretable. En el PCA sin escalar se usa en unidades originales a propósito.",
    paste0("Correlación de ", round(stats::cor(datos$Temperature,
                                               datos$Dew_point_temperature), 3),
           " con la temperatura: es casi función determinista de temperatura y humedad. Se excluye de los modelos interpretativos por colinealidad (ver VIF, script 03) y se mantiene en PCA y en la penalización para mostrar cómo la tratan esos métodos."),
    paste0("Proxy de horas de sol (r = ", cor_y("Solar_Radiation"), ")."),
    "Distribución con muchísimos ceros y cola larga; log1p reduce la influencia de aguaceros extremos y conserva el cero.",
    "Igual que la lluvia: cero inflada y asimétrica; log1p conserva el cero. Sólo ocurre en invierno, lo que causa separación en la logística y por ello se excluye ahí.",
    "Captura efectos estacionales no explicados por la temperatura. En invierno nunca se supera el umbral de alerta (separación completa), por lo que no entra en la logística.",
    "Indicador binario de día festivo; afecta el patrón de traslados laborales.",
    "Días sin servicio con renta = 0 (ceros estructurales). Se eliminan esos registros y la columna queda constante, por lo que se descarta.",
    "Es una función exacta de la estación (colinealidad perfecta con 'estacion'); incluir ambos haría singular la matriz de diseño.",
    "Los días laborales se comportan de forma similar entre sí; un indicador fin_semana resume la diferencia con menos parámetros.",
    "Codificación cíclica de la hora (2 armónicos) que respeta la continuidad 23h-0h y evita los 23 coeficientes del factor hora."
  ),
  stringsAsFactors = FALSE
)
guardar_tabla(justificacion, "01_justificacion_variables")

# 9. Estadística descriptiva y figuras exploratorias
vars_desc <- c("y_cont", "Temperature", "Humidity", "Wind_speed",
               "visibilidad_km", "Dew_point_temperature", "Solar_Radiation",
               "Rainfall", "Snowfall")
descriptivos <- do.call(rbind, lapply(vars_desc, function(v) {
  x <- datos[[v]]
  data.frame(variable = v, media = mean(x), mediana = stats::median(x),
             desv_est = stats::sd(x), minimo = min(x), maximo = max(x),
             asimetria = mean((x - mean(x))^3) / stats::sd(x)^3,
             prop_ceros = mean(x == 0))
}))
guardar_tabla(descriptivos, "01_descriptivos")

g_hist <- ggplot(datos, aes(x = y_cont)) +
  geom_histogram(bins = 60, fill = "#2C7FB8", colour = "white") +
  geom_vline(xintercept = umbral_alerta, linetype = "dashed", colour = "#D7301F") +
  annotate("text", x = umbral_alerta, y = Inf, vjust = 1.5, hjust = -0.05,
           label = paste0("P80 = ", umbral_alerta), colour = "#D7301F") +
  labs(title = "Distribución de la demanda horaria de bicicletas",
       x = "Bicicletas rentadas por hora (y_cont)", y = "Frecuencia") +
  tema_proyecto()
guardar_figura(g_hist, "01_histograma_demanda")

g_hora <- ggplot(datos, aes(x = hora_f, y = y_cont)) +
  geom_boxplot(fill = "#A6BDDB", outlier.size = 0.4) +
  labs(title = "Demanda por hora del día", x = "Hora", y = "Bicicletas/hora") +
  tema_proyecto()
guardar_figura(g_hora, "01_demanda_por_hora")

set.seed(SEMILLA)
muestra_graf <- datos[sample(nrow(datos), 3000), ]
g_temp <- ggplot(muestra_graf, aes(x = Temperature, y = y_cont,
                                   colour = estacion)) +
  geom_point(alpha = 0.35, size = 0.8) +
  labs(title = "Demanda vs. temperatura (muestra de 3000 horas)",
       x = "Temperatura (°C)", y = "Bicicletas/hora", colour = "Estación") +
  tema_proyecto()
guardar_figura(g_temp, "01_demanda_vs_temperatura")

g_media_var <- datos %>%
  group_by(hora_f, estacion) %>%
  summarise(media = mean(y_cont), varianza = var(y_cont), .groups = "drop") %>%
  ggplot(aes(x = media, y = varianza)) +
  geom_point(aes(colour = estacion)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  scale_x_log10() + scale_y_log10() +
  labs(title = "Media vs. varianza por celda hora x estación",
       subtitle = "Línea punteada: Var = media (equidispersión de Poisson)",
       x = "Media (escala log)", y = "Varianza (escala log)",
       colour = "Estación") +
  tema_proyecto()
guardar_figura(g_media_var, "01_media_vs_varianza")

# 10. Persistencia del conjunto analítico
attr(datos, "umbral_alerta") <- umbral_alerta
saveRDS(datos, RUTA_PROCESADO)
readr::write_csv(datos, RUTA_PROC_CSV)
message("  Datos procesados guardados: ", nrow(datos), " filas x ",
        ncol(datos), " columnas")
message("01 terminado.")