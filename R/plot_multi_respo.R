#' Heatmap comparativo de correlaciones entre múltiples variables climáticas
#'
#' Toma una lista nombrada de salidas de [respo_clim()] y construye un
#' heatmap mes x variable para un delta fijo, anotando significancia
#' paramétrica con asteriscos.
#'
#' @param results_list `list` nombrada con salidas de [respo_clim()] (una
#'   por variable). Los nombres se usan como rotulación del eje X.
#' @param delta `integer(1) >= 0`. Delta a graficar.
#' @param start_month,end_month `character(1)`. Nombres de mes del rango a
#'   mostrar (e.g., `"p_Ago"`, `"f_May"`).
#' @param color_limits `numeric(2)`. Límites de la escala de color.
#' @param titulo `character(1)`. Título del gráfico.
#' @param paleta,pal_dir Paleta de \pkg{RColorBrewer} y su dirección.
#'
#' @return Objeto `ggplot`.
#'
#' @details
#' Niveles de significancia fijos: `*` p < 0.05, `**` p < 0.01,
#' `***` p < 0.001. Los rótulos con p < 0.05 se imprimen en negrita.
#'
#' @examples
#' \dontrun{
#' list_corr <- list(
#'   Tmean = resp_tmean,
#'   Tmin  = resp_tmin,
#'   Tmax  = resp_tmax
#' )
#' plot_multi_respo(list_corr, delta = 0,
#'                  start_month = "p_Ago", end_month = "f_May")
#' }
#'
#' @importFrom purrr map_dfr
#' @importFrom dplyr mutate filter case_when
#' @importFrom ggplot2 ggplot aes geom_tile geom_text scale_fill_distiller
#'   labs theme_minimal theme element_text element_blank
#' @importFrom stats pt
#' @importFrom rlang .data
#' @export
plot_multi_respo <- function(results_list,
                             delta        = 0,
                             start_month  = "p_Ene",
                             end_month    = "f_Dic",
                             color_limits = c(-1, 1),
                             titulo       = "Correlación clima-crecimiento",
                             paleta       = "RdBu",
                             pal_dir      = 1) {

  if (!is.list(results_list) || is.null(names(results_list))) {
    stop("`results_list` debe ser una lista nombrada con salidas de respo_clim().",
         call. = FALSE)
  }

  col_delta <- paste0("Δ", delta)

  df_full <- purrr::map_dfr(
    results_list, .id = "variable",
    function(res) {
      if (!col_delta %in% colnames(res$r)) {
        stop(sprintf("El delta %d no se encuentra en la salida de la variable.", delta),
             call. = FALSE)
      }
      r_vals <- res$r[, col_delta]
      n      <- res$info$n
      t_stat <- ifelse(abs(r_vals) < 1,
                       abs(r_vals) * sqrt((n - 2) / (1 - r_vals^2)),
                       NA_real_)
      p_vals <- 2 * (1 - stats::pt(t_stat, df = n - 2))
      data.frame(mes = rownames(res$r), r = r_vals, p = p_vals)
    }
  )

  alpha_weak        <- 0.05
  alpha_strong      <- 0.01
  alpha_very_strong <- 0.001

  df_plot <- df_full |>
    dplyr::mutate(
      sig_label = dplyr::case_when(
        .data$p < alpha_very_strong ~ paste0(sprintf("%.2f", .data$r), "***"),
        .data$p < alpha_strong      ~ paste0(sprintf("%.2f", .data$r), "**"),
        .data$p < alpha_weak        ~ paste0(sprintf("%.2f", .data$r), "*"),
        !is.na(.data$r)             ~ sprintf("%.2f", .data$r),
        TRUE                        ~ ""
      ),
      font_style = ifelse(!is.na(.data$p) & .data$p < alpha_weak, "bold", "plain")
    )

  full_month_order <- .full_month_order()
  start_idx <- which(full_month_order == start_month)
  end_idx   <- which(full_month_order == end_month)
  if (length(start_idx) == 0 || length(end_idx) == 0) {
    stop("`start_month` o `end_month` no son válidos.", call. = FALSE)
  }
  if (start_idx > end_idx) {
    stop("`start_month` debe ser cronológicamente anterior o igual a `end_month`.",
         call. = FALSE)
  }
  month_subset_ordered <- full_month_order[start_idx:end_idx]
  df_plot$mes <- factor(df_plot$mes, levels = rev(month_subset_ordered))
  df_plot <- dplyr::filter(df_plot, !is.na(.data$mes))

  ggplot2::ggplot(df_plot, ggplot2::aes(x = .data$variable,
                                        y = .data$mes,
                                        fill = .data$r)) +
    ggplot2::geom_tile(color = "white", linewidth = 0.5) +
    ggplot2::scale_fill_distiller(
      palette   = paleta,
      limits    = color_limits,
      name      = expression(r),
      direction = pal_dir
    ) +
    ggplot2::geom_text(
      ggplot2::aes(label = .data$sig_label, fontface = .data$font_style),
      color = "black", size = 3.5
    ) +
    ggplot2::labs(
      title    = titulo,
      subtitle = paste("Correlaciones para delta (Δ) =", delta),
      caption  = "* p < 0.05 | ** p < 0.01 | *** p < 0.001",
      x = "", y = ""
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      axis.text.x   = ggplot2::element_text(angle = 45, hjust = 1),
      axis.ticks    = ggplot2::element_blank(),
      panel.grid    = ggplot2::element_blank(),
      plot.title    = ggplot2::element_text(face = "bold", hjust = 0.5),
      plot.subtitle = ggplot2::element_text(hjust = 0.5),
      plot.caption  = ggplot2::element_text(hjust = 1, face = "italic")
    )
}
