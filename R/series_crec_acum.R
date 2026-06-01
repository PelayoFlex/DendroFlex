#' Crecimiento radial acumulado por serie
#'
#' Alinea cada serie desde la médula (como [series_crec_0()]) y calcula la
#' suma acumulada por edad, manteniendo `NA` después del último valor
#' observado. La curva media se ajusta con [ggplot2::geom_smooth()]
#' solamente en las edades con tamaño muestral superior a un umbral.
#'
#' @section Precondición:
#' Como en [series_crec_0()], cada serie debe partir desde la médula
#' (edad cambial 1). Series con offset no corregido producen
#' acumulados sesgados.
#'
#' @inheritParams series_crec_0
#' @param cutoff_frac `numeric(1)` en (0, 1). Fracción del tamaño muestral
#'   máximo bajo la cual la curva suavizada no se traza. Por defecto `0.10`
#'   (10\%), evitando que pocos individuos dominen el ajuste suavizado en
#'   las edades extremas.
#'
#' @return Lista invisible con `data` (`tibble` resumido) y `plot` (`ggplot`).
#'
#' @examples
#' \dontrun{
#' library(dplR)
#' data(co021)
#' series_crec_acum(co021, spp = "Pinus aristata")
#' }
#'
#' @importFrom dplyr group_by summarize first select all_of mutate filter
#' @importFrom tidyr pivot_longer
#' @importFrom ggplot2 ggplot aes geom_line geom_smooth labs
#'   scale_y_continuous scale_x_continuous sec_axis theme_minimal theme
#'   element_text
#' @importFrom rlang .data
#' @export
series_crec_acum <- function(rwl,
                             spp = NULL,
                             sitio = NULL,
                             cutoff_frac = 0.10,
                             plot = TRUE) {

  if (!is.data.frame(rwl)) {
    stop("`rwl` debe ser un data.frame o un objeto de clase 'rwl'.",
         call. = FALSE)
  }
  if (!is.numeric(cutoff_frac) || cutoff_frac <= 0 || cutoff_frac >= 1) {
    stop("`cutoff_frac` debe estar en el rango (0, 1).", call. = FALSE)
  }

  series_names <- colnames(rwl)
  max_age <- max(colSums(!is.na(rwl)))

  # Matriz alineada desde edad 1
  mat <- matrix(NA_real_, nrow = max_age, ncol = ncol(rwl))
  colnames(mat) <- series_names
  for (i in seq_along(rwl)) {
    vals <- stats::na.omit(rwl[[i]])
    if (length(vals) > 0) mat[seq_along(vals), i] <- vals
  }
  df <- as.data.frame(mat)
  df$year <- seq_len(nrow(df))
  df$n_series <- rowSums(!is.na(df[, series_names, drop = FALSE]))

  # Acumulado preservando NA en las posiciones vacías
  df_acc <- df
  for (col in series_names) {
    x     <- df[[col]]
    valid <- !is.na(x)
    out   <- rep(NA_real_, length(x))
    out[valid] <- cumsum(x[valid])
    df_acc[[col]] <- out
  }

  long_acc <- df_acc |>
    tidyr::pivot_longer(
      cols      = dplyr::all_of(series_names),
      names_to  = "serie",
      values_to = "crecimiento"
    ) |>
    dplyr::group_by(.data$year) |>
    dplyr::summarize(
      media_crecimiento = mean(.data$crecimiento, na.rm = TRUE),
      max_crecimiento   = suppressWarnings(max(.data$crecimiento, na.rm = TRUE)),
      n_series          = dplyr::first(.data$n_series),
      .groups = "drop"
    )

  total_series <- max(long_acc$n_series, na.rm = TRUE)
  cutoff       <- total_series * cutoff_frac

  max_media  <- max(long_acc$max_crecimiento, na.rm = TRUE)
  factor_esc <- max_media / total_series
  b_media    <- scales::pretty_breaks(n = 6)(c(0, max_media))
  b_n        <- scales::pretty_breaks(n = 6)(c(0, total_series))

  indiv_acc <- df_acc |>
    dplyr::select(dplyr::all_of(c("year", series_names))) |>
    tidyr::pivot_longer(
      cols      = -"year",
      names_to  = "serie",
      values_to = "crecimiento"
    )

  smooth_df <- indiv_acc |>
    dplyr::group_by(.data$year) |>
    dplyr::mutate(n_series_year = sum(!is.na(.data$crecimiento))) |>
    dplyr::filter(.data$n_series_year > cutoff)

  subtitle <- paste0(
    if (!is.null(spp))   spp                  else "",
    if (!is.null(sitio)) paste0(" – ", sitio) else ""
  )

  p <- ggplot2::ggplot() +
    ggplot2::geom_line(
      data = indiv_acc,
      ggplot2::aes(x = .data$year, y = .data$crecimiento, group = .data$serie),
      color = "gray60", linewidth = 0.2, na.rm = TRUE
    ) +
    ggplot2::geom_line(
      data = long_acc,
      ggplot2::aes(x = .data$year, y = .data$n_series * factor_esc),
      color = "black", linewidth = 0.3
    ) +
    ggplot2::geom_smooth(
      data = smooth_df,
      ggplot2::aes(x = .data$year, y = .data$crecimiento),
      color = "royalblue4", linewidth = 0.9, na.rm = TRUE,
      formula = y ~ x, method = "loess", se = FALSE
    ) +
    ggplot2::labs(
      title    = "Crecimiento radial acumulado a través de la edad",
      subtitle = subtitle,
      x        = "Edad [años]",
      y        = "Ancho de anillo acumulado [mm]"
    ) +
    ggplot2::scale_y_continuous(
      limits   = c(0, max_media),
      breaks   = b_media,
      sec.axis = ggplot2::sec_axis(
        ~ . / factor_esc, name = "N° muestras", breaks = b_n
      )
    ) +
    ggplot2::scale_x_continuous(n.breaks = 10) +
    ggplot2::theme_minimal() +
    ggplot2::theme(plot.subtitle = ggplot2::element_text(face = "italic"))

  if (isTRUE(plot)) print(p)
  invisible(list(data = long_acc, plot = p))
}
