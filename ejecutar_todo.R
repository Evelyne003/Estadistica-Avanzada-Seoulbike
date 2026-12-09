# =============================================================================
# ejecutar_todo.R
# Ejecuta el flujo completo en orden y, al final, compila el reporte.
# Uso:
#   Rscript ejecutar_todo.R              # scripts 01-06 + reporte HTML
#   Rscript ejecutar_todo.R --sin-reporte  # sólo scripts 01-06
# Desde RStudio: abrir el .Rproj y ejecutar source("ejecutar_todo.R")
# =============================================================================

source(here::here("R", "00_funciones_auxiliares.R"), encoding = "UTF-8")

scripts <- c("01_ingesta_y_justificacion.R",
             "02_covarianza_correlacion_pca.R",
             "03_regresion_clasica_wls.R",
             "04_no_lineal_polinomica_spline.R",
             "05_penalizacion_cv.R",
             "06_glm_newton_logistica_poisson.R")

tiempos <- data.frame(script = scripts, segundos = NA_real_)
for (i in seq_along(scripts)) {
  inicio <- Sys.time()
  source(here::here("R", scripts[i]), encoding = "UTF-8",
         local = new.env(parent = globalenv()))
  tiempos$segundos[i] <- round(as.numeric(difftime(Sys.time(), inicio,
                                                   units = "secs")), 1)
}
print(tiempos, row.names = FALSE)

if (!"--sin-reporte" %in% commandArgs(trailingOnly = TRUE)) {
  seccion("Compilando reports/reporte_final_escom.Rmd")
  # reejecutar = FALSE: los scripts ya corrieron; el reporte sólo lee salidas.
  rmarkdown::render(here::here("reports", "reporte_final_escom.Rmd"),
                    params = list(reejecutar = FALSE),
                    envir = new.env(parent = globalenv()),
                    quiet = TRUE)
  message("Reporte: ", here::here("reports", "reporte_final_escom.pdf"))
}
message("Flujo completo terminado.")
