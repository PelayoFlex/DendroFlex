# Operador null-coalescente (uso interno).
# Importado desde rlang para `respo_batch()`. No se exporta:
# si el usuario lo necesita, ya está disponible vía base R 4.4+
# o cargando rlang/purrr.
#' @importFrom rlang %||%
NULL


#' Valor crítico de la correlación de Pearson
#'
#' Calcula el valor crítico `r` de Pearson para un tamaño muestral y nivel de
#' significancia dados, a partir de la equivalencia
#' \eqn{t = r \sqrt{(n-2)/(1-r^2)}} con \eqn{n-2} grados de libertad.
#'
#' @param alpha Nivel de significancia (dos colas). Por defecto `0.05`.
#' @param n Tamaño muestral (\eqn{n \ge 3}).
#'
#' @return Valor crítico de `r` (numeric escalar) tal que `|r| >= r_crit`
#'   implica significancia al nivel `alpha`.
#'
#' @examples
#' critical_r(alpha = 0.05, n = 50)
#' critical_r(alpha = 0.01, n = 73)
#'
#' @export
critical_r <- function(alpha = 0.05, n) {
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("`alpha` debe ser un escalar en (0, 1).", call. = FALSE)
  }
  if (!is.numeric(n) || length(n) != 1 || n < 3) {
    stop("`n` debe ser un entero >= 3.", call. = FALSE)
  }
  df <- n - 2
  t_val <- stats::qt(1 - alpha / 2, df)
  t_val / sqrt(t_val^2 + df)
}


# Sufijo cronológico para nombres de meses (interno)
.month_abbr_es <- function() {
  c("Ene","Feb","Mar","Abr","May","Jun","Jul","Ago","Sep","Oct","Nov","Dic")
}

# Orden cronológico completo previo/actual/siguiente (interno)
.full_month_order <- function() {
  ab <- .month_abbr_es()
  c(paste0("p_", ab), ab, paste0("f_", ab))
}
