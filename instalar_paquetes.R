# =============================================================================
# instalar_paquetes.R
# Instala desde CRAN los paquetes del proyecto que aún no estén instalados.
# Uso (desde la raíz del proyecto):  source("instalar_paquetes.R")
#                    o en PowerShell: Rscript instalar_paquetes.R
# =============================================================================

paquetes <- c("here", "readr", "dplyr", "tidyr", "ggplot2", "glmnet",
              "lmtest", "sandwich", "car", "MASS", "knitr", "rmarkdown")

faltantes <- paquetes[!vapply(paquetes, requireNamespace, logical(1),
                              quietly = TRUE)]

if (length(faltantes) == 0) {
  message("Todos los paquetes ya están instalados.")
} else {
  message("Instalando: ", paste(faltantes, collapse = ", "))
  # En Windows se instalan binarios precompilados (no requiere Rtools).
  install.packages(faltantes, repos = "https://cloud.r-project.org",
                   dependencies = TRUE)
}

if (getRversion() < "4.2.0") {
  warning("Se recomienda R >= 4.2.0 (UTF-8 nativo en Windows). Versión actual: ",
          getRversion())
}

# --- LaTeX para compilar el reporte PDF ---------------------------------------
# Si no existe una distribución de LaTeX, se instala TinyTeX (ligera, ~250 MB).
if (!requireNamespace("tinytex", quietly = TRUE)) {
  install.packages("tinytex", repos = "https://cloud.r-project.org")
}
if (!tinytex::is_tinytex() && Sys.which("pdflatex") == "") {
  message("Instalando TinyTeX (sólo la primera vez)...")
  tinytex::install_tinytex()
}
# Paquetes LaTeX que usa el reporte (tlmgr omite los ya instalados).
if (tinytex::is_tinytex()) {
  tinytex::tlmgr_install(c(
    "babel-spanish", "hyphen-spanish", "float", "booktabs", "caption",
    "fancyhdr", "fvextra", "upquote", "lineno", "xstring", "newunicodechar",
    "pgf", "setspace", "framed", "xurl", "bookmark", "lm", "microtype"))
}

if (!rmarkdown::pandoc_available()) {
  warning("No se encontró pandoc. Instala RStudio (lo incluye) o pandoc ",
          "desde https://pandoc.org para compilar el reporte.")
}

invisible(lapply(paquetes, function(p) {
  message(sprintf("  %-10s %s", p, as.character(utils::packageVersion(p))))
}))
