#' Heatmap de sensibilidad clima-crecimiento entre subperíodos
#'
#' Visualiza la matriz devuelta por [respo_sen_clim()] como un heatmap
#' mes x período. Las celdas muestran el valor numérico de la correlación.
#'
#' @param matriz_comparacion `data.frame` devuelto por [respo_sen_clim()],
#'   con una columna `Mes` y una columna numérica por período.
#' @param titulo_variable `character(1)`. Texto descriptivo de la variable
#'   climática (se concatena al título).
#' @param start_month,end_month `character(1)` opcionales. Nombres de mes
#'   (`p_*`, `*`, `f_*`) para acotar las filas mostradas.
#'
#' @return Objeto `ggplot`.
#'
#' @examples
#' \dontrun{
#' tabla <- respo_sen_clim(tmean_df, crono_peh_sss, periodos)
#' plot_respo_sen(tabla, titulo_variable = "Tmean",
#'                start_month = "p_Ago", end_month = "f_May")
#' }
#'
#' @importFrom tidyr pivot_longer
#' @importFrom dplyr mutate
#' @importFrom ggplot2 ggplot aes geom_tile geom_text scale_fill_distiller
#'   labs theme_minimal theme element_text element_blank
#' @importFrom rlang .data
#' @export
plot_respo_sen <- function(matriz_comparacion,
                           titulo_variable,
                           start_month = NULL,
                           end_month   = NULL) {

  if (!"Mes" %in% colnames(matriz_comparacion)) {
    stop("`matriz_comparacion` debe contener una columna 'Mes' (salida de respo_sen_clim()).",
         call. = FALSE)
  }

  matriz_a_plotear <- matriz_comparacion

  if (!is.null(start_month) && !is.null(end_month)) {
    start_idx <- which(matriz_a_plotear$Mes == start_month)
    end_idx   <- which(matriz_a_plotear$Mes == end_month)
    if (length(start_idx) > 0 && length(end_idx) > 0 && start_idx <= end_idx) {
      matriz_a_plotear <- matriz_a_plotear[start_idx:end_idx, , drop = FALSE]
    } else {
      warning("Meses de inicio/fin no encontrados o en orden incorrecto. Se mostrarán todos los meses.",
              call. = FALSE)
    }
  }

  data_long <- matriz_a_plotear |>
    tidyr::pivot_longer(
      cols      = -"Mes",
      names_to  = "Periodo",
      values_to = "Correlacion"
    ) |>
    dplyr::mutate(
      Mes     = factor(.data$Mes,     levels = unique(matriz_a_plotear$Mes)),
      Periodo = factor(.data$Periodo, levels = colnames(matriz_a_plotear)[-1])
    )

  max_abs <- max(abs(data_long$Correlacion), na.rm = TRUE)
  if (!is.finite(max_abs) || max_abs == 0) max_abs <- 1

  ggplot2::ggplot(data_long, ggplot2::aes(x = .data$Periodo,
                                          y = .data$Mes,
                                          fill = .data$Correlacion)) +
    ggplot2::geom_tile(color = "white", linewidth = 0.5) +
    ggplot2::geom_text(
      ggplot2::aes(label = round(.data$Correlacion, 2)),
      color = "black", size = 3.5
    ) +
    ggplot2::scale_fill_distiller(
      palette   = "RdBu",
      direction = -1,
      limit     = c(-1, 1) * max_abs,
      name      = "Correlación (r)"
    ) +
    ggplot2::labs(
      title = paste("Sensibilidad", titulo_variable),
      x = NULL, y = NULL
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
      panel.grid  = ggplot2::element_blank(),
      plot.title  = ggplot2::element_text(face = "bold")
    )
}
