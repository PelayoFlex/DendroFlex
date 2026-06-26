# DendroFlex 0.1.1 (en desarrollo)

* Nueva función [plot_respo_serie()]: grafica la cronología frente a la
  serie climática reconstruida para un par (mes, delta) cualquiera
  presente en una salida de [respo_clim()], con eje secundario, factor
  de escala automático y rótulo de ventana inferido (tipo `"SOND"`,
  `"pSOND_EF"`). Soporta modo interactivo (pregunta mes/delta por
  consola) o programático.
* **Cambio incompatible**: `bar_corrplot()` renombrado a
  `plot_respo_bar()` para uniformar la familia `plot_respo_*`. Misma
  firma y comportamiento.

# DendroFlex 0.1.0

Primera versión estandarizada como paquete R.

## Cambios respecto al script original

### Estandarización

* Reorganización en estructura de paquete R (`R/`, `DESCRIPTION`,
  `NAMESPACE`) con documentación `roxygen2`.
* Eliminadas las llamadas `library()` / `require()` dentro de funciones;
  se reemplazan por `requireNamespace()` y namespacing explícito.
* Reemplazo de `aes_string()` (deprecado en `ggplot2 >= 3.0`) por
  `aes(.data[[...]])`.
* `TRUE`/`FALSE` en lugar de `T`/`F`.
* Validación de argumentos uniforme con `match.arg()` y mensajes de error
  claros.
* Operador `%||%` reexportado desde `rlang` (antes asumido sin definir).

### Correcciones puntuales

* `respo_clim()`:
  * Las filas en que **todos** los valores de la ventana mensual son `NA`
    ahora devuelven `NA` (antes `rowSums(.., na.rm = TRUE)` devolvía `0`,
    contaminando la correlación en los años de borde).
  * Documentación explícita del comportamiento de `top_bottom_df` (10 más
    positivas + 10 más negativas, **no** ordenadas por `|r|`).
* `plot_crono()`:
  * Con `res = TRUE`, se eliminan todas las filas con `NA` en la columna
    residual (antes se removía solo la primera, lo que fallaba con AR de
    orden alto).
* `bar_corrplot()` y `plot_respo_clim()`:
  * Validación del orden cronológico del argumento `periodo`. Ya no se
    permite el "wrap-around" silencioso cuando se pasa el rango invertido.
* `plot_respo_sen()`:
  * Validación de la columna `Mes`.
* `cr2met_ext()`:
  * Refactorizado en helpers internos (`.cr2met_v20`, `.cr2met_v25`,
    `.cr2met_to_monthly_matrix`).
  * `lubridate::%m+%` y `lubridate::months()` explícitamente namespaced.

### Sin cambios de comportamiento

* La lógica numérica de `critical_r()`, `respo_sen_clim()`,
  `plot_multi_respo()` y `respo_batch()` se mantiene equivalente.
