# DendroFlex

> Herramientas flexibles para análisis dendroclimático en R, complementarias a [`dplR`](https://github.com/AndyBunn/dplR).

**Autores:** Nicolás Carrasco-Ilabaca & Manuel Suazo-Álvarez
**Laboratorio de Dendrocronología y Cambio Global, Universidad Austral de Chile.**

`DendroFlex` reúne funciones para:

* Visualización de series de ancho de anillo por edad (cruda y acumulada).
* Construcción y graficado de cronologías (estándar, residual, con IC bootstrap).
* Análisis de respuesta clima-crecimiento con ventana móvil y *prewhitening* AR.
* Estimación bootstrap de intervalos de confianza para correlaciones.
* Análisis de sensibilidad temporal de la respuesta climática.
* Extracción de variables climáticas desde los productos grillados [CR2MET v2.0 y v2.5](https://www.cr2.cl/datos-productos-grillados/).

## Instalación

```r
# install.packages("remotes")
remotes::install_github("PelayoFlex/DendroFlex")
```

Dependencias en `Imports`: `dplR`, `dplyr`, `tidyr`, `tibble`, `ggplot2`,
`purrr`, `reshape2`, `scales`, `stringr`, `rlang`, `stats`.

Dependencias opcionales (`Suggests`): `forecast` (para *prewhitening* AR),
`ncdf4` y `lubridate` (para `cr2met_ext()`).

## Funciones exportadas

| Función | Propósito |
|---|---|
| `series_crec_0()` | Series alineadas desde el primer anillo medido |
| `series_crec_acum()` | Crecimiento acumulado por serie |
| `plot_crono()` | Graficar cronología (std / res / IC) |
| `critical_r()` | Valor crítico de r de Pearson |
| `respo_clim()` | Matriz de correlación clima-crecimiento |
| `respo_batch()` | Aplicar `respo_clim()` a múltiples variables |
| `respo_sen_clim()` | Análisis de sensibilidad por subperíodos |
| `plot_respo_clim()` | Heatmap meses x deltas |
| `plot_respo_bar()` | Gráfico de barras (un delta fijo) |
| `plot_multi_respo()` | Heatmap comparativo entre variables |
| `plot_respo_sen()` | Heatmap comparativo entre períodos |
| `plot_respo_serie()` | Cronología vs serie climática reconstruida de un par (mes, delta) |
| `cr2met_ext()` | Extracción de series CR2MET v2.0 / v2.5 |

## Ejemplo mínimo

```r
library(dplR)
library(DendroFlex)

data(co021)

# Detrending y cronología
rwi <- detrend(co021, method = "ModNegExp")
crn <- chron(rwi, prewhiten = TRUE)

# Cronología con spline 31 años
plot_crono(crn, res = TRUE, nyrs = 31, title = "Mt. Goliath")

# Respuesta clima-crecimiento (clim = año + 12 meses)
resp <- respo_clim(
  clim          = tmean_matrix,
  crono         = crn,
  max_delta     = 3,
  type          = "avg",
  prewhite_clim = TRUE,
  bootstrap     = TRUE,
  n_boot        = 500
)

plot_respo_clim(resp, variable = "Tmean",
                periodo = c("p_Ago", "f_May"))
plot_respo_bar(resp, delta = 0, variable = "Tmean")
```

## Convenciones de la matriz climática

`respo_clim()` espera matrices con **13 columnas**: año + 12 valores
mensuales (Ene-Dic). Los nombres de los meses en la matriz extendida usan
el sufijo `p_` (año previo), sin prefijo (año actual) y `f_` (año
siguiente):

```
p_Ene, p_Feb, ..., p_Dic, Ene, Feb, ..., Dic, f_Ene, f_Feb, ..., f_Dic
```

## Convenciones de delta

Cada `Δ` indica meses agregados **hacia atrás** desde el mes ancla.

* `Δ = 0` → ese mes individual.
* `Δ = 3` → suma/promedio de los últimos 4 meses (incluyendo el ancla).

## Estructura

```
DendroFlex/
├── DESCRIPTION
├── NAMESPACE
├── LICENSE
├── README.md
├── R/
│   ├── DendroFlex-package.R
│   ├── utils.R              # %||%, critical_r(), helpers internos
│   ├── series_crec_0.R
│   ├── series_crec_acum.R
│   ├── plot_crono.R
│   ├── respo_clim.R
│   ├── respo_batch.R
│   ├── respo_sen_clim.R
│   ├── plot_respo_clim.R
│   ├── plot_respo_bar.R
│   ├── plot_multi_respo.R
│   ├── plot_respo_sen.R
│   └── cr2met_ext.R
```

Para regenerar `man/` y `NAMESPACE`:

```r
devtools::document()
devtools::check()
```

## Licencia

MIT © 2026 Nicolás Carrasco-Ilabaca, Manuel Suazo-Álvarez.
