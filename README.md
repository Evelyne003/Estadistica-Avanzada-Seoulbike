# Modelado estadístico de la demanda horaria de bicicletas compartidas en Seúl

**Proyecto final · Estadística Avanzada**
Licenciatura en Ciencia de Datos · Escuela Superior de Cómputo (ESCOM) · Instituto Politécnico Nacional
Autora: Rojas Vasquez Evelyne

Repositorio reproducible en R que analiza el conjunto *Seoul Bike Sharing Demand*
(UCI Machine Learning Repository) con los métodos del curso: covarianza y correlación,
PCA, regresión simple y múltiple, colinealidad (VIF), heterocedasticidad (Breusch-Pagan),
Mínimos Cuadrados Ponderados, regresión polinómica y *splines* con validación cruzada,
regresión penalizada (Ridge, Garrote no negativo, Lasso y Lasso adaptativo) y Modelos
Lineales Generalizados estimados con un algoritmo de **Newton-Raphson programado desde
cero** (regresión logística y Poisson).

---

## Índice

1. [Pregunta de investigación y variables objetivo](#1-pregunta-de-investigación-y-variables-objetivo)
2. [Estructura del repositorio](#2-estructura-del-repositorio)
3. [Requisitos de software](#3-requisitos-de-software)
4. [Instalación de paquetes de R](#4-instalación-de-paquetes-de-r)
5. [Obtención y ubicación de los datos](#5-obtención-y-ubicación-de-los-datos)
6. [Orden de ejecución](#6-orden-de-ejecución)
7. [Documentación de cada script](#7-documentación-de-cada-script)
8. [Fundamentos de los métodos](#8-fundamentos-de-los-métodos)
9. [Catálogo de salidas](#9-catálogo-de-salidas)
10. [Resultados principales](#10-resultados-principales)
11. [Reproducibilidad](#11-reproducibilidad)
12. [Flujo de trabajo con Git](#12-flujo-de-trabajo-con-git)
13. [Solución de problemas frecuentes](#13-solución-de-problemas-frecuentes)
14. [Referencias](#14-referencias)
15. [Licencia y atribución de datos](#15-licencia-y-atribución-de-datos)

---

## 1. Pregunta de investigación y variables objetivo

Pregunta: ¿cómo dependen las rentas horarias de bicicletas de las condiciones
meteorológicas y del calendario, y qué modelo estadístico describe mejor ese fenómeno
según el tipo de respuesta que se quiera analizar?

Un mismo fenómeno de las bicicletas rentadas en una hora, se estudia desde tres ópticas:

| Variable | Definición | Tipo | Modelos |
|---|---|---|---|
| `y_cont` | `Rented_Bike_Count` | Continua | MCO, WLS, polinomios, *splines*, Ridge, Lasso, Garrote |
| `y_bin` (`alerta_saturacion`) | 1 si `Rented_Bike_Count` ≥ percentil 80 (1,220 bicicletas/hora) | Binaria | Regresión logística (Newton-Raphson y `glm`) |
| `y_count` | `Rented_Bike_Count` como entero | Conteo | Poisson, quasi-Poisson, binomial negativa |

Además se usa `y_sqrt = sqrt(y_cont)` como escala de trabajo en los scripts 04 y 05;
su elección se justifica en el script 03 (Box-Cox, Breusch-Pagan y error de prueba).

---

## 2. Estructura del repositorio

```text
estadistica-avanzada-seoul-bike/
├── .gitignore                         # qué se versiona y qué no
├── .gitattributes                     # finales de línea (Windows/Unix)
├── .here                              # marca la raíz para here::here()
├── estadistica-avanzada-seoul-bike.Rproj
├── README.md                          # este documento
├── crear_estructura.ps1               # estructura, descarga de datos, ejecución y Git
├── instalar_paquetes.R                # instala los paquetes que falten
├── ejecutar_todo.R                    # corre 01-06 y compila el reporte
├── R/
│   ├── 00_funciones_auxiliares.R      # configuración global y funciones
│   ├── 01_ingesta_y_justificacion.R   # limpieza, variables, objetivos, partición
│   ├── 02_covarianza_correlacion_pca.R
│   ├── 03_regresion_clasica_wls.R
│   ├── 04_no_lineal_polinomica_spline.R
│   ├── 05_penalizacion_cv.R
│   └── 06_glm_newton_logistica_poisson.R
├── data/
│   ├── raw/SeoulBikeData.csv          # dataset original (no se modifica)
│   └── processed/                     # generado por el script 01 (no versionado)
├── outputs/
│   ├── tables/                        # 46 tablas CSV (prefijo = número de script)
│   ├── figures/                       # 22 figuras PNG
│   └── models/                        # objetos .rds (no versionados)
└── reports/
    ├── reporte_final_escom.Rmd        # reporte reproducible
    └── reporte_final_escom.pdf        # reporte técnico compilado (PDF)
```

**Convenciones**

* Cada script empieza cargando `R/00_funciones_auxiliares.R`; no depende de objetos
  creados por otro script en memoria, sólo de archivos en disco. Así cada etapa puede
  ejecutarse de forma aislada (siempre que el script 01 se haya ejecutado una vez).
* Todos los archivos de salida llevan como prefijo el número del script que los genera
  (`03_breusch_pagan.csv` proviene de `03_regresion_clasica_wls.R`).
* Todas las rutas son relativas y se construyen con `here::here()`.

---

## 3. Requisitos de software

| Software | Versión recomendada | Notas |
|---|---|---|
| R | ≥ 4.2.0 | Desde 4.2 R usa UTF-8 de forma nativa en Windows (acentos sin problemas) |
| RStudio | ≥ 2023.06 | Opcional, pero incluye pandoc, necesario para compilar el reporte |
| Pandoc | ≥ 2.11 | Incluido en RStudio; si sólo usas R, instálalo desde pandoc.org |
| LaTeX (TinyTeX) | 2023 o posterior | Necesario para el PDF; `instalar_paquetes.R` instala TinyTeX y los paquetes LaTeX si faltan |
| Git | ≥ 2.30 | Para versionar el proyecto |
| Windows PowerShell | 5.1 o PowerShell 7 | Para los comandos de `crear_estructura.ps1` |

---

## 4. Instalación de paquetes de R

Paquetes utilizados y para qué sirve cada uno:

| Paquete | Uso en el proyecto |
|---|---|
| `here` | Rutas relativas desde la raíz del proyecto |
| `readr` | Lectura del CSV con codificación latin1 y escritura de tablas |
| `dplyr`, `tidyr` | Manipulación y reestructuración de datos |
| `ggplot2` | Gráficos |
| `glmnet` | Ridge, Lasso, Lasso adaptativo y Garrote no negativo (`lower.limits = 0`) |
| `lmtest` | Prueba de Breusch-Pagan (`bptest`) |
| `sandwich` | Errores estándar robustos HC3 |
| `car` | VIF y VIF generalizado (GVIF) |
| `MASS` | Dataset `Boston`, transformación Box-Cox y binomial negativa (`glm.nb`) |
| `knitr`, `rmarkdown` | Compilación del reporte |
| `tinytex` | Instalación de LaTeX y compilación del PDF (`pdflatex`) |
| `splines`, `stats` | Base de R: `bs()`, `ns()`, `poly()`, `lm()`, `glm()`, `prcomp()` |

Desde la raíz del proyecto:

```powershell
Rscript instalar_paquetes.R
```

---

## 5. Obtención y ubicación de los datos

* **Fuente:** UCI Machine Learning Repository, dataset 560, *Seoul Bike Sharing Demand*
  (<https://archive.ics.uci.edu/dataset/560/seoul+bike+sharing+demand>), DOI
  10.24432/C5F62R, licencia CC BY 4.0.
* **Contenido:** 8,760 registros horarios (1 de diciembre de 2017 a 30 de noviembre de
  2018) y 14 columnas: `Date`, `Rented Bike Count`, `Hour`, `Temperature(°C)`,
  `Humidity(%)`, `Wind speed (m/s)`, `Visibility (10m)`, `Dew point temperature(°C)`,
  `Solar Radiation (MJ/m2)`, `Rainfall(mm)`, `Snowfall (cm)`, `Seasons`, `Holiday`,
  `Functioning Day`.
* **Ubicación esperada:** `data/raw/SeoulBikeData.csv`
* **Descarga manual:** abrir la página del dataset, presionar *Download*, descomprimir el ZIP y copiar `SeoulBikeData.csv` a `data/raw/`.

**Robustez de la lectura:** el archivo original está codificado en latin1 (el símbolo
`°` en los encabezados). El script 01 lo lee con `locale(encoding = "latin1")`, elimina
un posible BOM, localiza cada columna por patrón de texto (no por posición),
acepta fechas `dd/mm/aaaa` o `aaaa-mm-dd` y normaliza mayúsculas en las variables
categóricas. 

---

## 6. Orden de ejecución

```text
00_funciones_auxiliares.R   
          │
01_ingesta_y_justificacion.R ──► data/processed/seoul_bike_procesado.rds
          │
          ├──► 02_covarianza_correlacion_pca.R
          ├──► 03_regresion_clasica_wls.R
          ├──► 04_no_lineal_polinomica_spline.R
          ├──► 05_penalizacion_cv.R
          └──► 06_glm_newton_logistica_poisson.R
                         │
          reports/reporte_final_escom.Rmd  (lee tablas y figuras)
```

Los scripts 02 a 06 sólo dependen del archivo generado por el 01, pero se recomienda
ejecutarlos en orden porque el texto del reporte sigue esa secuencia lógica (por
ejemplo, la escala `sqrt(y)` que usan 04 y 05 se justifica en 03).

### Opción 1: todo con un comando 

```powershell
cd estadistica-avanzada-seoul-bike
Rscript ejecutar_todo.R                 # scripts 01-06 + reporte 
Rscript ejecutar_todo.R --sin-reporte   # sólo scripts 01-06
```

### Opción 2: script por script

```powershell
Rscript R/01_ingesta_y_justificacion.R
Rscript R/02_covarianza_correlacion_pca.R
Rscript R/03_regresion_clasica_wls.R
Rscript R/04_no_lineal_polinomica_spline.R
Rscript R/05_penalizacion_cv.R
Rscript R/06_glm_newton_logistica_poisson.R
```

## 7. Documentación de cada script

### `R/00_funciones_auxiliares.R`: configuración y funciones compartidas

**Configuración global**

| Objeto | Valor | Significado |
|---|---|---|
| `SEMILLA` | 2026 | Semilla única para partición, pliegues de CV y muestras de gráficos |
| `K_FOLDS` | 10 | Pliegues de validación cruzada |
| `PROP_ENTRENA` | 0.70 | Proporción del conjunto de entrenamiento |
| `PERCENTIL_ALERTA` | 0.80 | Percentil que define `y_bin` |
| `RUTA_RAW`, `RUTA_PROCESADO`, `DIR_TABLAS`, `DIR_FIGURAS`, `DIR_MODELOS` | `here::here(...)` | Rutas relativas |

**Funciones**

| Función | Qué hace |
|---|---|
| `verificar_paquetes()` | Se detiene con instrucciones si falta algún paquete |
| `crear_directorios()` | Crea `data/processed` y `outputs/*` si no existen |
| `guardar_tabla()`, `leer_tabla()` | Escriben y leen CSV en `outputs/tables` |
| `guardar_figura()`, `guardar_figura_base()` | Guardan PNG de ggplot2 o de R base |
| `guardar_modelo()`, `cargar_datos_procesados()` | Serializan modelos y cargan datos |
| `rmse()`, `mae()`, `r2()` | Métricas de regresión |
| `auc_mann_whitney()` | AUC mediante el estadístico U de Mann-Whitney |
| `matriz_confusion()` | VP, FP, VN, FN, exactitud, sensibilidad, especificidad, precisión |
| `crear_folds()` | Asigna pliegues aleatorios balanceados |
| `cv_lm_formulas()` | CV k-fold para una lista de fórmulas de `lm()`; devuelve RMSE medio y su error estándar |
| `regla_1se()` | Elige el modelo más simple cuyo error de CV ≤ mínimo + 1 EE |
| `codificacion_ciclica()` | Senos y cosenos de la hora (armónicos) |
| `escalar_con_referencia()` | Estandariza con media y DE del entrenamiento |
| `bp_manual()` | Breusch-Pagan studentizado (Koenker) programado a mano; admite pesos |
| `tabla_vif()` | VIF y GVIF con ajuste `GVIF^(1/(2 gl))` para factores |
| `tabla_coeficientes()` | Coeficientes, EE, t y p con matriz de covarianza opcional (p. ej. HC3) |
| `log_verosimilitud_glm()` | Log-verosimilitud logística (numéricamente estable) y Poisson |
| `newton_raphson_glm()` | **Newton-Raphson desde cero** para GLM con liga canónica |
| `prueba_cameron_trivedi()` | Prueba de regresión de sobredispersión |
| `razon_dispersion()` | χ² de Pearson / gl y devianza / gl |

### `R/01_ingesta_y_justificacion.R`: ingesta y justificación de variables

1. **Lectura** del CSV crudo en latin1, todo como texto.
2. **Estandarización de nombres** validada por patrones (`^Temp`, `^Dew`, ...).
3. **Conversión de tipos** y normalización de categorías.
4. **Auditoría**: faltantes, valores únicos, rangos y duplicados (fecha, hora).
5. **Filtrado de días no operativos**: 295 horas con `Functioning_Day = "No"` tienen
   renta 0 porque el sistema estaba cerrado. Son ceros estructurales (miden oferta, no
   demanda) y se eliminan; quedan 8,465 horas.
6. **Ingeniería de variables**: `mes`, `dia_semana`, `fin_semana`, `festivo`, `estacion`
   (referencia: invierno), `hora_f` (factor), `visibilidad_km`, `log_lluvia`,
   `log_nieve`, indicadores de lluvia y nieve, y `hora_sin1`, `hora_cos1`, `hora_sin2`,
   `hora_cos2`.
7. **Variables objetivo** `y_cont`, `y_sqrt`, `y_bin` (`alerta_saturacion`) y `y_count`.
8. **Partición 70/30 estratificada por estación** y **10 pliegues de CV** sobre el
   entrenamiento, guardados como columnas `conjunto` y `fold` para que todos los
   scripts usen exactamente las mismas particiones.
9. **Tabla de justificación** con la decisión (incluida, transformada, derivada o
   excluida) y su razón para cada variable.
10. Estadística descriptiva y cuatro figuras exploratorias.

Resumen de decisiones sobre variables:

| Variable | Decisión | Razón |
|---|---|---|
| `Functioning_Day` | Filtrar y excluir | Ceros estructurales; tras filtrar es constante |
| `Date` | Derivar | Se transforma en mes, día de la semana y fin de semana |
| `Hour` | Factor / spline / cíclica | Perfil bimodal; codificación cíclica en la logística para evitar separación |
| `Temperature` | Incluir | Principal determinante; no lineal (scripts 04) |
| `Dew_point_temperature` | Excluir en MCO/WLS/GLM | VIF ≈ 113; casi función de temperatura y humedad. Se conserva en PCA y penalización para demostrar el problema |
| `Visibility` | Reescalar a km | Unidades de 10 m inflan la varianza (ver PCA1) |
| `Rainfall`, `Snowfall` | `log1p` | Muchos ceros y cola larga |
| `Seasons` | Factor | Efectos estacionales; excluida en la logística (invierno sin eventos) |
| `mes` | Excluir de modelos | Es función exacta de la estación (colinealidad perfecta) |

### `R/02_covarianza_correlacion_pca.R`: covarianza, correlación y PCA

* Usa las 8 variables meteorológicas **en unidades originales** (incluido el punto de
  rocío, porque PCA es precisamente una herramienta para variables colineales).
* Calcula $S$ y $R$, verifica $R = D^{-1/2} S D^{-1/2}$ y muestra que cambiar la
  visibilidad de 10 m a km divide la covarianza entre 100 sin alterar la correlación.
* **PCA1** = `prcomp(scale. = FALSE)` (descompone $S$): la PC1 explica 99.8 % de la
  varianza porque es la visibilidad, la variable con mayor varianza numérica.
* **PCA2** = `prcomp(scale. = TRUE)` (descompone $R$): estructura real; criterio de
  Kaiser (3 componentes) y 80 % de varianza acumulada (5 componentes).
* El último eigenvalor de PCA2 (≈ 0.005) revela una dependencia lineal casi exacta
  (temperatura, humedad y punto de rocío).
* Gráfico de sedimentación, cargas de la PC1, biplot y regresión ilustrativa sobre
  componentes (PCR).

### `R/03_regresion_clasica_wls.R`: regresión clásica y WLS

* **Simple** `y_cont ~ Temperature`; se verifica $\hat\beta_1 = \mathrm{Cov}(x,y)/\mathrm{Var}(x)$
  y $R^2 = r_{xy}^2$.
* **Múltiple** con y sin punto de rocío; VIF/GVIF (`car::vif`).
* **Contraste con Boston** (`MASS::Boston`, `medv ~ .`): colinealidad moderada
  (`tax`, `rad`; VIF máximo ≈ 9) frente a la casi estructural de Seúl (VIF ≈ 113).
* **Breusch-Pagan** (Koenker) con `lmtest::bptest()` y con `bp_manual()`; el script
  verifica que ambos coinciden.
* **Box-Cox** (`MASS::boxcox`) y comparación de transformaciones (ninguna, raíz,
  Box-Cox óptima, logaritmo) por Breusch-Pagan y RMSE de prueba en escala original.
  Se elige `sqrt(y)`.
* **WLS/FGLS**: $\log \hat e_i^2 = X_i\gamma$ ⇒ $w_i = 1/\exp(X_i\hat\gamma)$.
* **Errores HC3** (`sandwich::vcovHC`) como alternativa robusta.
* Desempeño en prueba (RMSE, MAE, $R^2$ y número de predicciones negativas).

### `R/04_no_lineal_polinomica_spline.R`: polinomios y *splines* con CV

* Respuesta `y_sqrt`. CV de 10 pliegues (los del script 01) con la **regla 1-SE**.
* Polinomios ortogonales `poly(Temperature, d)`, d = 1, …, 10, más pruebas F anidadas.
* B-splines cúbicos `bs(Temperature, df)`, df = 3, …, 20.
* *Splines* naturales `ns(Temperature, df)`, df = 1, …, 20.
* *Spline* natural para la hora con nodos **equiespaciados** (la hora sólo tiene 24
  valores enteros; los cuantiles repetirían nodos), df = 3, …, 20, comparado con el
  factor de 24 niveles.
* Los nodos frontera se fijan en el rango completo de cada predictor para que ningún
  pliegue de validación extrapole.
* Modelos aditivos completos (lineal, polinomio, bs, ns, ns + ns(hora)) comparados por
  CV, AIC y error de prueba; prueba F lineal vs. *spline*.

### `R/05_penalizacion_cv.R`: Ridge, Garrote, Lasso y Lasso adaptativo

* Matriz de diseño con 36 columnas (incluye punto de rocío a propósito; excluye `mes`
  por colinealidad perfecta con la estación), estandarizada con media y DE del
  entrenamiento.
* `cv.glmnet` con `foldid` = pliegues del script 01 para los cuatro métodos.
* **Ridge**: `alpha = 0`.
* **Lasso**: `alpha = 1`.
* **Lasso adaptativo**: `penalty.factor` $= 1/\lvert\hat\beta^{Ridge}_j\rvert^{\gamma}$, $\gamma = 1$.
* **Garrote no negativo**: $z_{ij} = x_{ij}\hat\beta_j^{MCO}$, Lasso con
  `lower.limits = 0` y `standardize = FALSE`; $\hat\beta_j = \hat c_j\hat\beta_j^{MCO}$.
  El script verifica que las predicciones reconstruidas coinciden con las de `glmnet`.
* Resultados con `lambda.min` y `lambda.1se`: coeficientes, variables anuladas,
  número de coeficientes distintos de cero y error de prueba.

### `R/06_glm_newton_logistica_poisson.R`: Newton-Raphson, logística y Poisson

* **Diagnóstico de separación**: invierno, horas con nieve y varias horas de madrugada
  no tienen ningún evento de alerta ⇒ se excluyen estación, nieve y factor hora de la
  logística; la hora entra con 2 armónicos cíclicos.
* **Newton-Raphson** (`newton_raphson_glm`) vs. `glm(family = binomial)`: coeficientes,
  errores estándar, log-verosimilitud e historia de convergencia. El script se detiene
  si la diferencia máxima de coeficientes supera $10^{-6}$.
* La advertencia de `glm()` *fitted probabilities numerically 0 or 1* (horas con lluvia
  intensa) se captura y se documenta: no es separación, el máximo es finito.
* Razones de momios con IC 95 %, matriz de confusión (umbral 0.5 y umbral =
  prevalencia), AUC, *log-loss* y curva ROC.
* **Poisson** con Newton-Raphson y `glm(family = poisson)`.
* **Equidispersión**: razón de dispersión de Pearson y prueba de Cameron-Trivedi.
* **Alternativas**: quasi-Poisson y binomial negativa (`MASS::glm.nb`), comparadas por
  AIC, BIC, prueba de razón de verosimilitud y error de prueba.

### `reports/reporte_final_escom.Rmd`

Reporte técnico en **PDF** (`pdf_document` con `pdflatex`) con formato académico:

* **Portada** institucional (IPN, ESCOM, título, alumna, profesor, materia, grupo,
  carrera y fecha), **resumen** con palabras clave, **índice general, índice de figuras e
  índice de tablas**; páginas numeradas en romano (preliminares) y arábigo (cuerpo).
* Secciones: Introducción, Objetivos, Justificación y motivación, Marco teórico,
  Metodología (con diagrama de flujo en TikZ), Implementación en R (con fragmentos del
  código real extraídos de los scripts), Funcionamiento y resultados, Discusión,
  Conclusiones, Referencias (APA 7) y Anexo de reproducibilidad.
* **Tablas y figuras en estilo APA 7**: número en negritas y título en cursivas en la
  parte superior; debajo, la nota *"Elaboración propia..."*. Cada tabla y figura se
  cita e interpreta en el texto.
* Las funciones `tabla_tex()` y `figura_tex()` (en el bloque `setup` del Rmd) generan el
  LaTeX de cada tabla y figura; las tablas anchas se reducen automáticamente al ancho
  de la página y la tabla larga de justificación usa `longtable`.
* **Todos los números del texto se calculan en línea a partir de las tablas**, por lo
  que el reporte se mantiene coherente si cambian los datos o la semilla.
* Los títulos internos de las figuras ggplot2 se ocultan (el título va en el pie APA).
  Para conservarlos en los PNG: `options(seoul.titulos_en_figuras = TRUE)`.

---

## 8. Fundamentos de los métodos

**Covarianza y correlación.** $S = \frac{1}{n-1}(X-\bar X)^\top(X-\bar X)$ depende de
las unidades; $R = D^{-1/2}SD^{-1/2}$, con $D = \mathrm{diag}(S)$, es adimensional.

**PCA.** Las componentes son los eigenvectores de $S$ (PCA1) o de $R$ (PCA2); la
varianza de cada componente es su eigenvalor. Con variables en escalas distintas, el
PCA sobre $S$ queda dominado por la variable de mayor varianza numérica.

**MCO y VIF.** $\hat\beta = (X^\top X)^{-1}X^\top y$ y
$\mathrm{VIF}_j = 1/(1-R_j^2)$, donde $R_j^2$ es el $R^2$ de regresar $x_j$ sobre los
demás predictores. Para factores se usa el GVIF de Fox y Monette (1992).

**Breusch-Pagan (Koenker).** Se regresa $\hat e_i^2$ sobre $X$ y se usa
$LM = nR^2_{aux} \sim \chi^2_p$ bajo homocedasticidad.

**WLS/FGLS.** Si $\mathrm{Var}(e_i) = \sigma^2 h_i$,
$\hat\beta_{WLS} = (X^\top W X)^{-1}X^\top W y$ con $W = \mathrm{diag}(1/\hat h_i)$.

**Polinomios y *splines*.** Bases $\{1, x, \dots, x^d\}$ (ortogonalizadas), B-splines
cúbicos con nodos en cuantiles y *splines* naturales (lineales en las colas). El
número de grados de libertad controla el compromiso sesgo-varianza y se elige por CV.

**Regla de un error estándar.** Entre los modelos con
$\mathrm{CV}(m) \le \min \mathrm{CV} + \mathrm{EE}_{\min}$ se elige el de menor
complejidad (Hastie et al., 2009).

**Regresión penalizada.**

* Ridge: $\min_\beta \lVert y - X\beta\rVert^2 + \lambda\sum_j\beta_j^2$
* Lasso: $\min_\beta \lVert y - X\beta\rVert^2 + \lambda\sum_j\lvert\beta_j\rvert$
* Lasso adaptativo: $\min_\beta \lVert y - X\beta\rVert^2 + \lambda\sum_j w_j\lvert\beta_j\rvert$, $w_j = 1/\lvert\tilde\beta_j\rvert^\gamma$
* Garrote no negativo: $\min_c \lVert y - \sum_j c_j\hat\beta^{MCO}_j x_j\rVert^2$ s.a. $c_j \ge 0$, $\sum_j c_j \le s$

**Newton-Raphson para GLM con liga canónica.**
$U(\beta) = X^\top(y-\mu)$, $H(\beta) = -X^\top W X$, y
$\beta^{(t+1)} = \beta^{(t)} + (X^\top W X)^{-1}X^\top(y-\mu)$, con
$W = \mathrm{diag}\{\mu_i(1-\mu_i)\}$ (logística) o $W = \mathrm{diag}\{\mu_i\}$
(Poisson). $\widehat{\mathrm{Var}}(\hat\beta) = (X^\top \hat W X)^{-1}$. Con liga
canónica coincide con el *Fisher scoring* (IRLS) de `glm()`.

**Equidispersión.** Poisson exige $\mathrm{Var}(Y\mid X) = \mu$. Si
$\hat\phi = \chi^2_{Pearson}/gl \gg 1$, hay sobredispersión; la prueba de Cameron y
Trivedi (1990) contrasta $\mathrm{Var} = \mu + \alpha\mu^2$ con $\alpha > 0$.

---

## 9. Catálogo de salidas

### Tablas (`outputs/tables/`)

| Script | Archivos |
|---|---|
| 01 | `auditoria_calidad`, `dias_operativos`, `variables_objetivo`, `particion`, `justificacion_variables`, `descriptivos` |
| 02 | `matriz_covarianza`, `matriz_correlacion`, `varianzas_por_variable`, `efecto_unidades`, `varianza_explicada`, `cargas_pca`, `retencion_componentes`, `correlacion_componentes_demanda`, `regresion_componentes` |
| 03 | `coeficientes_simple`, `pendiente_por_covarianza`, `vif_seoul`, `coeficientes_multiple`, `efecto_colinealidad_coeficientes`, `vif_boston`, `contraste_boston`, `boxcox`, `comparacion_transformaciones`, `breusch_pagan`, `mco_vs_hc3_vs_wls`, `desempeno_prueba` |
| 04 | `anova_polinomios`, `cv_temperatura`, `seleccion_parametros_temperatura`, `cv_hora`, `comparacion_modelos_aditivos`, `anova_lineal_vs_spline` |
| 05 | `coeficientes_estandarizados`, `coeficientes_clima_escala_original`, `resumen_penalizacion`, `variables_eliminadas` |
| 06 | `diagnostico_separacion`, `logistica_probabilidades_extremas`, `logistica_nr_vs_glm`, `logistica_historia_nr`, `logistica_clasificacion_prueba`, `verificacion_nr_vs_glm`, `equidispersion`, `poisson_quasi_binneg_coeficientes`, `comparacion_modelos_conteo` |

### Figuras (`outputs/figures/`)

| Script | Archivos |
|---|---|
| 01 | `histograma_demanda`, `demanda_por_hora`, `demanda_vs_temperatura`, `media_vs_varianza` |
| 02 | `mapa_correlacion`, `scree_pca1_vs_pca2`, `cargas_pc1`, `biplot_pca2` |
| 03 | `regresion_simple`, `vif_comparacion`, `residuos_vs_ajustados_mco`, `boxcox`, `residuos_wls` |
| 04 | `cv_temperatura`, `curvas_temperatura`, `spline_hora` |
| 05 | `curvas_cv`, `trayectorias_coeficientes`, `comparacion_coeficientes` |
| 06 | `convergencia_newton_logistica`, `roc_logistica`, `equidispersion_funcion_varianza` |

### Modelos (`outputs/models/`, no versionados)

`02_pca.rds`, `03_modelos_clasicos.rds`, `04_modelos_no_lineales.rds`,
`05_modelos_penalizados.rds`, `06_glm.rds`.

---

## 10. Resultados principales

Valores obtenidos con `SEMILLA = 2026` y R 4.3.3 (pueden variar en el último decimal
con otras versiones de los paquetes):

| Etapa | Resultado |
|---|---|
| Datos | 8,465 horas operativas; umbral de alerta P80 = 1,220 bicicletas/hora |
| PCA | PCA1: PC1 = 99.8 % (artefacto de escala). PCA2: Kaiser = 3, 80 % = 5 componentes; último eigenvalor ≈ 0.005 |
| Colinealidad | VIF del punto de rocío ≈ 113 (Boston: VIF máximo ≈ 9); sin él, VIF máximo ≈ 5.6 |
| Breusch-Pagan | LM ≈ 1,597 (p < 0.0001) en escala original; ≈ 1,002 con `sqrt(y)`; ≈ 466 con WLS |
| Box-Cox | λ óptimo ≈ 0.24; `sqrt(y)` da el menor RMSE de prueba en escala original |
| No lineal | Regla 1-SE: polinomio grado 3 en temperatura, `ns(hora)` con df = 9; RMSE de prueba 328.9 → 297.7 |
| Penalización | Con `lambda.1se`: Lasso 32, Lasso adaptativo 28 y Garrote 28 coeficientes; los tres anulan el punto de rocío |
| Logística | Newton-Raphson = `glm` (diferencia ≈ 1e-13) en 11 iteraciones; AUC de prueba ≈ 0.913 |
| Poisson | φ de Pearson ≈ 115 (sobredispersión severa); la binomial negativa reduce el AIC de ≈ 691,046 a ≈ 81,165 |

---

## 11. Reproducibilidad

* **Semilla única** (`SEMILLA = 2026`) para la partición, los pliegues de CV y las
  muestras de los gráficos; `set.seed()` se llama antes de cada paso aleatorio.
* **Pliegues fijos**: se crean una vez en el script 01 y se guardan en los datos, así
  que polinomios, *splines* y los cuatro métodos penalizados se comparan con las mismas
  particiones.
* **Sin fuga de información**: la estandarización (script 05) usa sólo la media y la DE
  del entrenamiento; el conjunto de prueba nunca se usa para elegir parámetros.
* **Rutas relativas** con `here::here()` (raíz marcada por `.here` y el `.Rproj`).
* **Verificaciones automáticas** con `stopifnot()`: $R = $ `cov2cor(S)`, eigenvalores =
  varianzas de PCA, Breusch-Pagan manual = `lmtest`, Garrote reconstruido = `glmnet`,
  Newton-Raphson = `glm`. Si alguna falla, el flujo se detiene.
* El reporte imprime la versión de R y de cada paquete.
* Para congelar versiones de paquetes se puede usar `renv` (opcional):
  `install.packages("renv"); renv::init(); renv::snapshot()`.

---


## 12. Solución de problemas frecuentes

| Síntoma | Causa y solución |
|---|---|
| `Faltan paquetes de R: ...` | Ejecutar `Rscript instalar_paquetes.R` |
| `No se encontró .../data/raw/SeoulBikeData.csv` | Descargar el dataset (sección 5) y respetar el nombre exacto |
| `No se identificaron sin ambigüedad las columnas` | El CSV no es el original de UCI; volver a descargarlo |
| `here()` apunta a otra carpeta | Abrir el `.Rproj` o ejecutar desde la raíz; verificar que exista `.here` |
| Acentos ilegibles en consola o gráficos | Usar R ≥ 4.2; en RStudio: *Tools → Global Options → Code → Saving → UTF-8* |
| `pandoc version 1.12.3 or higher is required` | Compilar desde RStudio o instalar pandoc |
| `LaTeX failed to compile` / `pdflatex not found` | Ejecutar `Rscript instalar_paquetes.R` (instala TinyTeX); con internet, TinyTeX descarga solo los paquetes LaTeX que falten |
| `! LaTeX Error: File 'xxx.sty' not found` | `tinytex::tlmgr_install("xxx")` y volver a compilar |
| `Rscript` no se reconoce en PowerShell | Usar la ruta completa (sección 6) o agregar `C:\Program Files\R\R-x.y.z\bin` al PATH |
| La ejecución de `.ps1` está bloqueada | `powershell -ExecutionPolicy Bypass -File .\crear_estructura.ps1` |
| `warning: LF will be replaced by CRLF` | Inofensivo; `.gitattributes` normaliza los finales de línea |

---

## Referencias

Alduchov, O. A., & Eskridge, R. E. (1996). Improved Magnus form approximation of saturation vapor pressure. *Journal of Applied Meteorology, 35*(4), 601–609. https://doi.org/10.1175/1520-0450(1996)035<0601:IMFAOS>2.0.CO;2

Box, G. E. P., & Cox, D. R. (1964). An analysis of transformations. *Journal of the Royal Statistical Society: Series B (Methodological), 26*(2), 211–252. https://doi.org/10.1111/j.2517-6161.1964.tb00553.x

Breiman, L. (1995). Better subset regression using the nonnegative garrote. *Technometrics, 37*(4), 373–384. https://doi.org/10.1080/00401706.1995.10484371

Breusch, T. S., & Pagan, A. R. (1979). A simple test for heteroscedasticity and random coefficient variation. *Econometrica, 47*(5), 1287–1294. https://doi.org/10.2307/1911963

Cameron, A. C., & Trivedi, P. K. (1990). Regression-based tests for overdispersion in the Poisson model. *Journal of Econometrics, 46*(3), 347–364. https://doi.org/10.1016/0304-4076(90)90014-K

Fox, J., & Monette, G. (1992). Generalized collinearity diagnostics. *Journal of the American Statistical Association, 87*(417), 178–183. https://doi.org/10.1080/01621459.1992.10475190

Friedman, J., Hastie, T., & Tibshirani, R. (2010). Regularization paths for generalized linear models via coordinate descent. *Journal of Statistical Software, 33*(1), 1–22. https://doi.org/10.18637/jss.v033.i01

Harrison, D., & Rubinfeld, D. L. (1978). Hedonic housing prices and the demand for clean air. *Journal of Environmental Economics and Management, 5*(1), 81–102. https://doi.org/10.1016/0095-0696(78)90006-2

Hastie, T., Tibshirani, R., & Friedman, J. (2009). *The elements of statistical learning: Data mining, inference, and prediction* (2nd ed.). Springer. https://doi.org/10.1007/978-0-387-84858-7

Hoerl, A. E., & Kennard, R. W. (1970). Ridge regression: Biased estimation for nonorthogonal problems. *Technometrics, 12*(1), 55–67. https://doi.org/10.1080/00401706.1970.10488634

James, G., Witten, D., Hastie, T., & Tibshirani, R. (2021). *An introduction to statistical learning: With applications in R* (2nd ed.). Springer. https://doi.org/10.1007/978-1-0716-1418-1

Jolliffe, I. T., & Cadima, J. (2016). Principal component analysis: A review and recent developments. *Philosophical Transactions of the Royal Society A, 374*(2065), 20150202. https://doi.org/10.1098/rsta.2015.0202

Koenker, R. (1981). A note on studentizing a test for heteroscedasticity. *Journal of Econometrics, 17*(1), 107–112. https://doi.org/10.1016/0304-4076(81)90062-2

Long, J. S., & Ervin, L. H. (2000). Using heteroscedasticity consistent standard errors in the linear regression model. *The American Statistician, 54*(3), 217–224. https://doi.org/10.1080/00031305.2000.10474549

McCullagh, P., & Nelder, J. A. (1989). *Generalized linear models* (2nd ed.). Chapman and Hall. https://doi.org/10.1007/978-1-4899-3242-6

Sathishkumar, V. E., & Cho, Y. (2020). *Seoul Bike Sharing Demand* [Dataset]. UCI Machine Learning Repository. https://doi.org/10.24432/C5F62R

Sathishkumar, V. E., Park, J., & Cho, Y. (2020). Using data mining techniques for bike sharing demand prediction in metropolitan city. *Computer Communications, 153*, 353–366. https://doi.org/10.1016/j.comcom.2020.02.007

Tibshirani, R. (1996). Regression shrinkage and selection via the lasso. *Journal of the Royal Statistical Society: Series B (Methodological), 58*(1), 267–288. https://doi.org/10.1111/j.2517-6161.1996.tb02080.x

Zou, H. (2006). The adaptive lasso and its oracle properties. *Journal of the American Statistical Association, 101*(476), 1418–1429. https://doi.org/10.1198/016214506000000735

---

## Licencia y atribución de datos

El dataset *Seoul Bike Sharing Demand* se distribuye bajo licencia
[Creative Commons Attribution 4.0 International (CC BY 4.0)](https://creativecommons.org/licenses/by/4.0/);
se redistribuye en `data/raw/` sin modificaciones y con la atribución de la sección 14.
El código de este repositorio es material académico del curso Estadística Avanzada de
ESCOM-IPN.