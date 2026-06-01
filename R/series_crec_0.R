#' Series alineadas desde la médula
#'
#' Alinea cada serie de un objeto `rwl` desde su primer valor no-`NA`,
#' tratándolo como edad cambial 1. Calcula y grafica la media (línea roja),
#' las series individuales (gris) y el tamaño muestral por edad (línea
#' negra, eje secundario).
#'
#' Útil para visualizar el patrón biológico de crecimiento radial por edad
#' cuando se dispone de muestras con la médula presente.
#'
#' @section Precondición:
#' La función asume que **cada serie comienza en la médula** (edad cambial 1).
#' Pasar series con offset de médula no corregido genera un alineamiento
#' falso: la "edad" del gráfico será la posición de la primera medición, no
#' la edad biológica real. Filtre o reescriba sus series antes de llamar
#' a `series_crec_0()` si no todas tienen médula.
#'
#' @param rwl Un `data.frame` o objeto de clase `rwl` (\pkg{dplR}) con años
#'   en filas y series en columnas (anchos de anillo en milímetros).
#' @param spp `character(1)`. Nombre de la especie para el subtítulo. Opcional.
#' @param sitio `character(1)`. Nombre del sitio para el subtítulo. Opcional.
#' @param plot `logical(1)`. Si `TRUE` (por defecto) imprime el gráfico.
#'
#' @return Una lista (invisible) con:
#' \describe{
#'   \item{`data`}{`tibble` con `year` (edad), `media_crecimiento`,
#'   `sd_crecimiento`, `max_crecimiento`, `min_crecimiento` y `n_series`.}
#'   \item{`plot`}{Objeto `ggplot`.}
#' }
#'
#' @examples
#' \dontrun{
#' library(dplR)
#' data(co021)
#' out <- series_crec_0(co021, spp = "Pinus aristata", sitio = "Mt. Goliath")
#' out$data
#' }
#'
#' @importFrom dplyr group_by summarize first select all_of
#' @importFrom tidyr pivot_longer
#' @importFrom ggplot2 ggplot aes geom_line labs scale_y_continuous
#'   scale_x_continuous sec_axis theme_minimal theme element_text
#' @importFrom rlang .data
#' @export
series_crec_0 <- function(rwl, spp = NULL, sitio = NULL, plot = TRUE) {

  if (!is.data.frame(rwl)) {
    stop("`rwl` debe ser un data.frame o un objeto de clase 'rwl'.",
         call. = FALSE)
  }
  if (ncol(rwl) < 1) stop("`rwl` no contiene series.", call. = FALSE)

  series_names <- colnames(rwl)
  max_age <- max(colSums(!is.na(rwl)))

  # Matriz alineada desde la edad 1
  mat <- matrix(NA_real_, nrow = max_age, ncol = ncol(rwl))
  colnames(mat) <- series_names
  for (i in seq_along(rwl)) {
    vals <- stats::na.omit(rwl[[i]])
    if (length(vals) > 0) mat[seq_along(vals), i] <- vals
  }

  df <- as.data.frame(mat)
  df$year <- seq_len(nrow(df))
  df$n_series <- rowSums(!is.na(df[, series_names, drop = FALSE]))

  long <- df |>
    tidyr::pivot_longer(
      cols      = dplyr::all_of(series_names),
      names_to  = "serie",
      values_to = "crecimiento"
    ) |>
    dplyr::group_by(.data$year) |>
    dplyr::summarize(
      media_crecimiento = mean(.data$crecimiento, na.rm = TRUE),
      sd_crecimiento    = stats::sd(.data$crecimiento, na.rm = TRUE),
      max_crecimiento   = suppressWarnings(max(.data$crecimiento, na.rm = TRUE)),
      min_crecimiento   = suppressWarnings(min(.data$crecimiento, na.rm = TRUE)),
      n_series          = dplyr::first(.data$n_series),
      .groups = "drop"
    )

  max_crec      <- max(long$max_crecimiento, na.rm = TRUE)
  max_n         <- max(long$n_series, na.rm = TRUE)
  factor_escala <- max_crec / max_n

  indiv <- df |>
    dplyr::select(dplyr::all_of(c("year", series_names))) |>
    tidyr::pivot_longer(
      cols      = -"year",
      names_to  = "serie",
      values_to = "crecimiento"
    )

  subtitle <- paste0(
    if (!is.null(spp))   spp                  else "",
    if (!is.null(sitio)) paste0(" – ", sitio) else ""
  )

  p <- ggplot2::ggplot() +
    ggplot2::geom_line(
      data = indiv,
      ggplot2::aes(x = .data$year, y = .data$crecimiento, group = .data$serie),
      color = "gray60", linewidth = 0.2
    ) +
    ggplot2::geom_line(
      data = long,
      ggplot2::aes(x = .data$year, y = .data$media_crecimiento),
      color = "red", linewidth = 0.7
    ) +
    ggplot2::geom_line(
      data = long,
      ggplot2::aes(x = .data$year, y = .data$n_series * factor_escala),
      color = "black", linewidth = 0.3
    ) +
    ggplot2::labs(
      title    = "Crecimiento radial a través de la edad",
      subtitle = subtitle,
      x        = "Edad [años]",
      y        = "Ancho de anillo [mm]"
    ) +
    ggplot2::scale_y_continuous(
      limits   = c(0, max_crec),
      breaks   = scales::pretty_breaks(n = 6),
      sec.axis = ggplot2::sec_axis(
        ~ . / factor_escala,
        name   = "N° muestras",
        breaks = scales::pretty_breaks(n = 6)
      )
    ) +
    ggplot2::scale_x_continuous(n.breaks = 10) +
    ggplot2::theme_minimal() +
    ggplot2::theme(plot.subtitle = ggplot2::element_text(face = "italic"))

  if (isTRUE(plot)) print(p)
  invisible(list(data = long, plot = p))
}
