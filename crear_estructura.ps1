# =============================================================================
# crear_estructura.ps1
# Estructura del repositorio, descarga del dataset, ejecución y Git.
# Ejecutar en PowerShell desde la carpeta PADRE donde quieres el proyecto:
#   powershell -ExecutionPolicy Bypass -File .\crear_estructura.ps1
# (o copiar y pegar bloque por bloque en la consola).
# =============================================================================

$ErrorActionPreference = "Stop"

# -----------------------------------------------------------------------------
# 1. Carpeta raíz y subcarpetas
# -----------------------------------------------------------------------------
$proyecto = "estadistica-avanzada-seoul-bike"
if ((Split-Path -Leaf (Get-Location)) -ne $proyecto) {
    New-Item -ItemType Directory -Force -Path $proyecto | Out-Null
    Set-Location $proyecto
}

$carpetas = @(
    "R",
    "data\raw",
    "data\processed",
    "outputs\tables",
    "outputs\figures",
    "outputs\models",
    "reports"
)
foreach ($c in $carpetas) {
    New-Item -ItemType Directory -Force -Path $c | Out-Null
}

# -----------------------------------------------------------------------------
# 2. Archivos (se crean vacíos SOLO si no existen; después pega su contenido)
# -----------------------------------------------------------------------------
$archivos = @(
    ".here",
    ".gitignore",
    ".gitattributes",
    "README.md",
    "estadistica-avanzada-seoul-bike.Rproj",
    "instalar_paquetes.R",
    "ejecutar_todo.R",
    "R\00_funciones_auxiliares.R",
    "R\01_ingesta_y_justificacion.R",
    "R\02_covarianza_correlacion_pca.R",
    "R\03_regresion_clasica_wls.R",
    "R\04_no_lineal_polinomica_spline.R",
    "R\05_penalizacion_cv.R",
    "R\06_glm_newton_logistica_poisson.R",
    "reports\reporte_final_escom.Rmd",
    "data\raw\.gitkeep",
    "data\processed\.gitkeep",
    "outputs\tables\.gitkeep",
    "outputs\figures\.gitkeep",
    "outputs\models\.gitkeep"
)
foreach ($a in $archivos) {
    if (-not (Test-Path $a)) {
        New-Item -ItemType File -Path $a | Out-Null
    }
}
Write-Host "Estructura lista. Si creaste archivos vacíos, pega ahora su contenido" `
           "(guárdalos con codificación UTF-8)." -ForegroundColor Green

# -----------------------------------------------------------------------------
# 3. Descarga del dataset desde UCI (id 560, licencia CC BY 4.0)
# -----------------------------------------------------------------------------
$csv = "data\raw\SeoulBikeData.csv"
if (-not (Test-Path $csv)) {
    $url = "https://archive.ics.uci.edu/static/public/560/seoul+bike+sharing+demand.zip"
    $zip = Join-Path $env:TEMP "seoul_bike.zip"
    $tmp = Join-Path $env:TEMP "seoul_bike_unzip"
    try {
        Invoke-WebRequest -Uri $url -OutFile $zip -UseBasicParsing
        if (Test-Path $tmp) { Remove-Item -Recurse -Force $tmp }
        Expand-Archive -Path $zip -DestinationPath $tmp -Force
        $origen = Get-ChildItem -Path $tmp -Recurse -Filter "*.csv" | Select-Object -First 1
        Copy-Item $origen.FullName $csv
        Write-Host "Dataset copiado a $csv" -ForegroundColor Green
    } catch {
        Write-Warning ("No se pudo descargar automáticamente. Descarga el ZIP desde " +
                       "https://archive.ics.uci.edu/dataset/560/seoul+bike+sharing+demand " +
                       "y copia SeoulBikeData.csv a data\raw\")
    }
}

# -----------------------------------------------------------------------------
# 4. Localizar Rscript (no siempre está en el PATH de Windows)
# -----------------------------------------------------------------------------
$rscript = (Get-Command Rscript.exe -ErrorAction SilentlyContinue).Source
if (-not $rscript) {
    $rscript = (Get-ChildItem "C:\Program Files\R\R-*\bin\Rscript.exe" -ErrorAction SilentlyContinue |
                Sort-Object FullName -Descending | Select-Object -First 1).FullName
}
if (-not $rscript) { throw "No se encontró Rscript.exe. Instala R >= 4.2 desde https://cran.r-project.org" }
Write-Host "Usando $rscript"

# -----------------------------------------------------------------------------
# 5. Paquetes, flujo completo y reporte
# -----------------------------------------------------------------------------
& $rscript instalar_paquetes.R
& $rscript ejecutar_todo.R          # scripts 01-06 + reports\reporte_final_escom.pdf
# Alternativa: compilar sólo el reporte (vuelve a ejecutar 01-06 internamente)
# & $rscript -e "rmarkdown::render(here::here('reports','reporte_final_escom.Rmd'))"

# -----------------------------------------------------------------------------
# 6. Git: inicialización y commits por etapa
# -----------------------------------------------------------------------------
if (-not (Test-Path ".git")) {
    git init
    git branch -M main
}
if (-not (git config user.name))  { git config user.name  "Rojas Vasquez Evelyne" }
if (-not (git config user.email)) {
    Write-Warning "Configura tu correo antes de continuar: git config user.email tu_correo@alumno.ipn.mx"
}

git add .gitignore .gitattributes .here README.md estadistica-avanzada-seoul-bike.Rproj `
        instalar_paquetes.R ejecutar_todo.R crear_estructura.ps1 `
        data\raw\.gitkeep data\processed\.gitkeep `
        outputs\tables\.gitkeep outputs\figures\.gitkeep outputs\models\.gitkeep
git commit -m "chore: estructura del repositorio, README y configuración de reproducibilidad"

git add data\raw\SeoulBikeData.csv R\00_funciones_auxiliares.R R\01_ingesta_y_justificacion.R
git commit -m "feat(01): ingesta, auditoría, variables objetivo y justificación de variables"

git add R\02_covarianza_correlacion_pca.R
git commit -m "feat(02): covarianza vs correlación y PCA sin escalar vs escalado"

git add R\03_regresion_clasica_wls.R
git commit -m "feat(03): regresión simple y múltiple, VIF vs Boston, Breusch-Pagan, Box-Cox y WLS"

git add R\04_no_lineal_polinomica_spline.R
git commit -m "feat(04): regresión polinómica y splines bs/ns con CV k-fold y regla 1-SE"

git add R\05_penalizacion_cv.R
git commit -m "feat(05): Ridge, Garrote no negativo, Lasso y Lasso adaptativo con CV"

git add R\06_glm_newton_logistica_poisson.R
git commit -m "feat(06): Newton-Raphson desde cero para logística y Poisson, equidispersión"

git add reports\reporte_final_escom.Rmd reports\reporte_final_escom.pdf outputs\tables outputs\figures
git commit -m "docs: reporte técnico final en PDF (R Markdown) con tablas y figuras"

git log --oneline
git status
