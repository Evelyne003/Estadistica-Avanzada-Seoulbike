# 02_covarianza_correlacion_pca.R
source(here::here("R", "00_funciones_auxiliares.R"), encoding = "UTF-8")
seccion("02 | Covarianza, correlación y PCA")
datos <- cargar_datos_procesados()

# 1. Selección de variables para PCA
vars_pca <- c("Temperature", "Humidity", "Wind_speed", "Visibility",
              "Dew_point_temperature", "Solar_Radiation", "Rainfall",
              "Snowfall")
X <- as.matrix(datos[, vars_pca])

# 2. Covarianza vs. correlación
S <- stats::cov(X) # depende de las unidades
R <- stats::cor(X) # invariante a cambios de escala/ubicación

# Verificación: R = D^{-1/2} S D^{-1/2}
D_inv <- diag(1 / sqrt(diag(S)))
R_desde_S <- D_inv %*% S %*% D_inv
dimnames(R_desde_S) <- dimnames(R)
stopifnot(isTRUE(all.equal(R, R_desde_S)), isTRUE(all.equal(R, stats::cov2cor(S))))

guardar_tabla(data.frame(variable = rownames(S), S, row.names = NULL,
                         check.names = FALSE), "02_matriz_covarianza")
guardar_tabla(data.frame(variable = rownames(R), R, row.names = NULL,
                         check.names = FALSE), "02_matriz_correlacion")

varianzas <- data.frame(
  variable = vars_pca,
  varianza = diag(S),
  desv_est = sqrt(diag(S)),
  proporcion_varianza_total = diag(S) / sum(diag(S))
) %>% arrange(desc(varianza))
guardar_tabla(varianzas, "02_varianzas_por_variable")

# Demostración de la dependencia de unidades: Visibilidad en 10 m vs. km
cov_unidades <- data.frame(
  medida = c("Cov(Temp, Visibility en 10 m)", "Cov(Temp, Visibility en km)",
             "Cor(Temp, Visibility en 10 m)", "Cor(Temp, Visibility en km)"),
  valor = c(stats::cov(datos$Temperature, datos$Visibility),
            stats::cov(datos$Temperature, datos$visibilidad_km),
            stats::cor(datos$Temperature, datos$Visibility),
            stats::cor(datos$Temperature, datos$visibilidad_km))
)
guardar_tabla(cov_unidades, "02_efecto_unidades")

# Mapa de calor de la correlación
cor_larga <- as.data.frame(as.table(R))
names(cor_larga) <- c("var1", "var2", "correlacion")
g_cor <- ggplot(cor_larga, aes(var1, var2, fill = correlacion)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.2f", correlacion)), size = 3) +
  scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B",
                       limits = c(-1, 1)) +
  labs(title = "Matriz de correlación (Pearson) de variables climáticas",
       x = NULL, y = NULL, fill = "r") +
  tema_proyecto() +
  theme(axis.text.x = element_text(angle = 40, hjust = 1))
guardar_figura(g_cor, "02_mapa_correlacion", ancho = 8, alto = 6.5)

# 3. PCA1 (sin escalar) y PCA2 (escalado)
PCA1 <- stats::prcomp(X, center = TRUE, scale. = FALSE)
PCA2 <- stats::prcomp(X, center = TRUE, scale. = TRUE)

stopifnot(isTRUE(all.equal(unname(eigen(S)$values), unname(PCA1$sdev^2))),
          isTRUE(all.equal(unname(eigen(R)$values), unname(PCA2$sdev^2))))

resumen_pca <- function(pca, nombre) {
  ev <- pca$sdev^2
  data.frame(pca = nombre, componente = paste0("PC", seq_along(ev)),
             eigenvalor = ev, prop_varianza = ev / sum(ev),
             prop_acumulada = cumsum(ev) / sum(ev))
}
varianza_pca <- rbind(resumen_pca(PCA1, "PCA1 (covarianza)"),
                      resumen_pca(PCA2, "PCA2 (correlación)"))
guardar_tabla(varianza_pca, "02_varianza_explicada")

cargas <- function(pca, nombre, k = 3) {
  data.frame(pca = nombre, variable = rownames(pca$rotation),
             pca$rotation[, seq_len(k)], row.names = NULL)
}
cargas_pca <- rbind(cargas(PCA1, "PCA1 (covarianza)"),
                    cargas(PCA2, "PCA2 (correlación)"))
guardar_tabla(cargas_pca, "02_cargas_pca")

ev2 <- PCA2$sdev^2
k_kaiser <- sum(ev2 > 1)
k_80     <- which(cumsum(ev2) / sum(ev2) >= 0.80)[1]
retencion <- data.frame(criterio = c("Kaiser (eigenvalor > 1)",
                                     "Varianza acumulada >= 80%"),
                        componentes = c(k_kaiser, k_80))
guardar_tabla(retencion, "02_retencion_componentes")
message("  PCA2: Kaiser = ", k_kaiser, " componentes; 80% = ", k_80)

# Gráfico de sedimentación comparativo
g_scree <- ggplot(varianza_pca,
                  aes(x = factor(componente, levels = paste0("PC", 1:8)),
                      y = prop_varianza, group = pca, colour = pca)) +
  geom_line(linewidth = 0.9) + geom_point(size = 2) +
  scale_y_continuous(labels = function(x) paste0(round(100 * x), "%")) +
  labs(title = "Varianza explicada: PCA sin escalar vs. escalado",
       x = "Componente", y = "Proporción de varianza", colour = NULL) +
  tema_proyecto()
guardar_figura(g_scree, "02_scree_pca1_vs_pca2")

# Cargas de la PC1 en ambos análisis
g_cargas <- cargas_pca %>%
  ggplot(aes(x = variable, y = PC1, fill = pca)) +
  geom_col(position = "dodge") +
  coord_flip() +
  labs(title = "Cargas de la primera componente",
       subtitle = "PCA1 queda dominada por Visibility (mayor varianza numérica)",
       x = NULL, y = "Carga en PC1", fill = NULL) +
  tema_proyecto()
guardar_figura(g_cargas, "02_cargas_pc1")

# Biplot de PCA2 
set.seed(SEMILLA)
idx <- sample(nrow(X), 2500)
puntuaciones <- data.frame(PCA2$x[idx, 1:2], estacion = datos$estacion[idx])
escala_flecha <- max(abs(PCA2$x[, 1:2])) * 0.8
flechas <- data.frame(variable = rownames(PCA2$rotation),
                      PC1 = PCA2$rotation[, 1] * escala_flecha,
                      PC2 = PCA2$rotation[, 2] * escala_flecha)
g_biplot <- ggplot(puntuaciones, aes(PC1, PC2)) +
  geom_point(aes(colour = estacion), alpha = 0.35, size = 0.8) +
  geom_segment(data = flechas, aes(x = 0, y = 0, xend = PC1, yend = PC2),
               arrow = arrow(length = unit(0.2, "cm")), colour = "black") +
  geom_text(data = flechas, aes(label = variable), size = 3, vjust = -0.5) +
  labs(title = "Biplot de PCA2 (variables estandarizadas)",
       colour = "Estación") +
  tema_proyecto()
guardar_figura(g_biplot, "02_biplot_pca2", ancho = 8, alto = 6.5)

# 4. Relación de las componentes con la demanda
k_usar <- max(k_kaiser, k_80)
cor_pc_y <- data.frame(
  componente = paste0("PC", 1:ncol(PCA2$x)),
  cor_PCA1_con_y = as.numeric(stats::cor(PCA1$x, datos$y_cont)),
  cor_PCA2_con_y = as.numeric(stats::cor(PCA2$x, datos$y_cont))
)
guardar_tabla(cor_pc_y, "02_correlacion_componentes_demanda")

datos_pcr <- data.frame(y_sqrt = datos$y_sqrt, PCA2$x[, 1:k_usar, drop = FALSE])
pcr <- stats::lm(y_sqrt ~ ., data = datos_pcr)
datos_pcr1 <- data.frame(y_sqrt = datos$y_sqrt, PCA1$x[, 1:k_usar, drop = FALSE])
pcr1 <- stats::lm(y_sqrt ~ ., data = datos_pcr1)
pcr_resumen <- data.frame(
  modelo = c(paste0("PCR con ", k_usar, " CP de PCA1"),
             paste0("PCR con ", k_usar, " CP de PCA2")),
  R2 = c(summary(pcr1)$r.squared, summary(pcr)$r.squared),
  R2_ajustado = c(summary(pcr1)$adj.r.squared, summary(pcr)$adj.r.squared)
)
guardar_tabla(pcr_resumen, "02_regresion_componentes")

guardar_modelo(list(PCA1 = PCA1, PCA2 = PCA2, vars = vars_pca,
                    k_kaiser = k_kaiser, k_80 = k_80), "02_pca")
message("02 terminado.")