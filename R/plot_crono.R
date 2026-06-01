#' Graficar cronologías estándar, residual o con intervalos de confianza
#'
#' Construye o recibe una cronología y la grafica junto con el tamaño
#' muestral (`samp.depth`) en eje secundario y un suavizado spline
#' (\code{[dplR::caps]}). Permite alternar entre cronología estándar,
#' residual y con intervalos de confianza bootstrap.
#'
#' @details
#' El argumento `data` acepta:
#' * un objeto `crn` o `data.frame` que ya contenga las columnas `std` y
#'   `samp.depth` (e.g., salida de [dplR::chron()] o [dplR::chron.ci()]);
#' * un `data.frame` de tipo `rwl` con series destendenciadas, en cuyo caso
#'   la cronología se construye internamente con [dplR::chron()] si
#'   `ci = FALSE` o con [dplR::chron.ci()] si `ci = TRUE`.
#'
#' Cuando `res = TRUE`, las filas con `NA` en la cronología residual se
#' eliminan (más robusto que asumir un solo `NA` inicial).
#'
#' @param data Objeto `crn`, `data.frame` con `std`/`samp.depth`, o `rwl`.
#' @param ci `logical(1)`. Si `TRUE`, calcula la cronología con intervalo de
#'   confianza vía [dplR::chron.ci()] (sólo si `data` es un `rwl`).
#' @param res `logical(1)`. Si `TRUE`, usa la cronología residual (`res`).
#' @param nyrs `integer(1)`. Frecuencia de corte (años) del spline
#'   [dplR::caps()] superpuesto. Por defecto `25`.
#' @param R `integer(1)`. Número de réplicas bootstrap para `chron.ci()`.
#'   Sólo se usa si `ci = TRUE` y `data` es un `rwl`. Por defecto `499`.
#' @param title,subtitle `character(1)`. Títulos del gráfico (opcional).
#' @param plot `logical(1)`. Si `TRUE` imprime el gráfico.
#'
#' @return Lista invisible con `crn` (`data.frame` de la cronología
#'   resultante, con columna `year`) y `plot` (`ggplot`).
#'
#' @examples
#' \dontrun{
#' library(dplR)
#' data(co021)
#' co021.rwi <- detrend(co021, method = "ModNegExp")
#' crn <- chron(co021.rwi, prewhiten = TRUE)
#' plot_crono(crn, res = TRUE, nyrs = 31, title = "Mt. Goliath")
#' plot_crono(co021.rwi, ci = TRUE, R = 200)
#' }
#'
#' @importFrom ggplot2 ggplot aes geom_area geom_ribbon geom_hline geom_line
#'   labs scale_y_continuous scale_x_continuous sec_axis theme_bw theme
#'   element_text
#' @importFrom rlang .data
#' @export
plot_crono <- function(data,
                       ci = FALSE,
                       res = FALSE,
                       nyrs = 25,
                       R = 499,
                       title = NULL,
                       subtitle = NULL,
                       plot = TRUE) {

  if (!requireNamespace("dplR", quietly = TRUE)) {
    stop("Se requiere el paquete 'dplR'. Instale con install.packages('dplR').",
         call. = FALSE)
  }

  # 1. Construir cronología si corresponde
  has_chron_cols <- all(c("std", "samp.depth") %in% names(data))
  if (has_chron_cols) {
    crn <- as.data.frame(data)
  } else if (is.data.frame(data)) {
    crn <- if (isTRUE(ci)) {
      dplR::chron.ci(data, R = R)
    } else {
      dplR::chron(data, prewhiten = isTRUE(res))
    }
    crn <- as.data.frame(crn)
  } else {
    stop("`data` debe ser un data.frame 'rwl' o un objeto 'crn' con columnas 'std' y 'samp.depth'.",
         call. = FALSE)
  }

  # 2. Eje x (años)
  yrs <- tryCatch(stats::time(crn), error = function(e) NULL)
  if (is.null(yrs)) yrs <- suppressWarnings(as.numeric(rownames(crn)))
  crn$year <- as.numeric(yrs)

  # 3. Columna a graficar
  ycol <- if (isTRUE(res)) "res" else "std"
  if (!ycol %in% names(crn)) {
    stop(sprintf("La columna '%s' no existe en la cronología.", ycol),
         call. = FALSE)
  }

  # 4. Filtrar NA en la columna residual (robusto a múltiples NA por AR de orden alto)
  if (isTRUE(res)) {
    crn <- crn[!is.na(crn[[ycol]]), , drop = FALSE]
  }

  # 5. Factor de escala para eje secundario (samp.depth)
  max_y     <- max(crn[[ycol]], na.rm = TRUE)
  max_depth <- max(crn$samp.depth, na.rm = TRUE)
  factor_dep <- max_y / max_depth

  # 6. Validar intervalos de confianza si corresponde
  if (isTRUE(ci) && !all(c("lowerCI", "upperCI") %in% names(crn))) {
    stop("Para `ci = TRUE` la cronología debe contener las columnas 'lowerCI' y 'upperCI' (use dplR::chron.ci o pase data como rwl).",
         call. = FALSE)
  }

  # 7. Gráfico
  p <- ggplot2::ggplot(crn, ggplot2::aes(x = .data$year)) +
    ggplot2::geom_area(
      ggplot2::aes(y = .data$samp.depth * factor_dep),
      fill = "lightcyan4", alpha = 0.2
    )

  if (isTRUE(ci)) {
    p <- p + ggplot2::geom_ribbon(
      ggplot2::aes(ymin = .data$lowerCI, ymax = .data$upperCI),
      fill = "steelblue3", alpha = 0.6
    )
  }

  spline_vals <- dplR::caps(crn[[ycol]], nyrs = nyrs)

  p <- p +
    ggplot2::geom_hline(yintercept = 1, linetype = "dashed") +
    ggplot2::geom_line(
      ggplot2::aes(y = .data[[ycol]]),
      color = "grey4"
    ) +
    ggplot2::geom_line(
      ggplot2::aes(y = spline_vals),
      color = "red4", linewidth = 1
    ) +
    ggplot2::labs(
      title    = title,
      subtitle = subtitle,
      x        = "Año",
      y        = "RWI",
      caption  = if (isTRUE(res)) "Cronología residual" else "Cronología estándar"
    ) +
    ggplot2::scale_y_continuous(
      limits   = c(0, max_y * 1.05),
      sec.axis = ggplot2::sec_axis(~ . / factor_dep, name = "N° de series")
    ) +
    ggplot2::scale_x_continuous(
      limits   = range(crn$year, na.rm = TRUE),
      n.breaks = 10
    ) +
    ggplot2::theme_bw() +
    ggplot2::theme(plot.subtitle = ggplot2::element_text(face = "italic"))

  if (isTRUE(plot)) print(p)
  invisible(list(crn = crn, plot = p))
}
