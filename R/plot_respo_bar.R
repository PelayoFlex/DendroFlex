#' Gráfico de barras de la respuesta clima-crecimiento para un delta fijo
#'
#' Visualiza las correlaciones de [respo_clim()] en formato de barras para
#' un único delta. Si la salida contiene IC bootstrap, los superpone como
#' barras de error. Las líneas horizontales discontinuas indican los
#' valores críticos paramétricos al 95\% y 99\%.
#'
#' @param respo Salida de [respo_clim()].
#' @param delta `integer(1) >= 0`. Delta (meses agregados hacia atrás) a
#'   graficar. Debe existir en `respo$r`.
#' @param periodo `character(2)` opcional. Vector con dos nombres de mes
#'   válidos (`p_*`, `*`, `f_*`) para acotar el rango mostrado. Debe estar
#'   en orden cronológico.
#' @param variable `character(1)`. Nombre de la variable (leyenda).
#' @param sitio `character(1)`. Nombre del sitio (título).
#' @param ylim `numeric(2)`. Límites del eje Y. Por defecto `c(-1, 1)`.
#' @param color `character(1)`. Color de las barras.
#' @param save `logical(1)`. Si `TRUE`, guarda el gráfico con
#'   [ggplot2::ggsave()] en `file`.
#' @param file `character(1)`. Ruta de salida del gráfico (necesario si
#'   `save = TRUE`).
#'
#' @return Objeto `ggplot` (invisible si `save = TRUE`).
#'
#' @examples
#' \dontrun{
#' plot_respo_bar(resp, delta = 0, periodo = c("p_Ago","f_May"),
#'                variable = "Tmean", sitio = "PEH")
#' }
#'
#' @importFrom dplyr select mutate filter left_join
#' @importFrom tibble rownames_to_column
#' @importFrom ggplot2 ggplot aes geom_col geom_errorbar geom_hline
#'   scale_fill_manual coord_cartesian labs theme_minimal theme element_text
#'   ggsave
#' @importFrom rlang .data
#' @export
plot_respo_bar <- function(respo,
                           delta    = 0,
                           periodo  = NULL,
                           variable = "Variable",
                           sitio    = NULL,
                           ylim     = c(-1, 1),
                           color    = "steelblue",
                           save     = FALSE,
                           file     = NULL) {

  r          <- respo$r
  n          <- respo$info$n
  tipo       <- respo$info$tipo
  tipo_crono <- respo$info$crono_tipo
  prewhite   <- respo$info$prewhite

  delta_col <- paste0("Δ", delta)
  if (!delta_col %in% colnames(r)) {
    stop(sprintf("El delta %d no se encuentra en `respo$r`. Disponibles: %s",
                 delta, paste(colnames(r), collapse = ", ")),
         call. = FALSE)
  }

  has_bootstrap <- !is.null(respo$ci_lower) && !is.null(respo$ci_upper)

  df_delta <- as.data.frame(r) |>
    tibble::rownames_to_column("mes") |>
    dplyr::select("mes", r = dplyr::all_of(delta_col))

  if (has_bootstrap) {
    ci_low_df <- as.data.frame(respo$ci_lower) |>
      tibble::rownames_to_column("mes") |>
      dplyr::select("mes", ci_lower = dplyr::all_of(delta_col))

    ci_upp_df <- as.data.frame(respo$ci_upper) |>
      tibble::rownames_to_column("mes") |>
      dplyr::select("mes", ci_upper = dplyr::all_of(delta_col))

    df_delta <- df_delta |>
      dplyr::left_join(ci_low_df, by = "mes") |>
      dplyr::left_join(ci_upp_df, by = "mes")
  }

  df_delta <- df_delta |>
    dplyr::mutate(
      mes      = factor(.data$mes, levels = .data$mes),
      variable = variable
    )

  if (!is.null(periodo)) {
    if (length(periodo) != 2 || !is.character(periodo)) {
      stop("`periodo` debe ser un vector character con dos nombres de mes.",
           call. = FALSE)
    }
    all_lv <- levels(df_delta$mes)
    i1 <- match(periodo[1], all_lv)
    i2 <- match(periodo[2], all_lv)
    if (is.na(i1) || is.na(i2)) {
      stop("Alguno de los meses en `periodo` no existe en la matriz de correlaciones.",
           call. = FALSE)
    }
    if (i1 > i2) {
      stop("`periodo[1]` debe ser cronológicamente anterior o igual a `periodo[2]`.",
           call. = FALSE)
    }
    sel_lv <- all_lv[i1:i2]
    df_delta <- df_delta |>
      dplyr::filter(.data$mes %in% sel_lv) |>
      dplyr::mutate(mes = factor(.data$mes, levels = sel_lv))
  }

  alpha_95 <- critical_r(0.05, n)
  alpha_99 <- critical_r(0.01, n)

  caption_text <- paste("Método:", toupper(tipo), "– Nivel 95% / 99%")
  if (has_bootstrap) {
    conf_level <- (1 - respo$info$alpha) * 100
    caption_text <- paste0(caption_text, " | IC ", conf_level, "% por bootstrap")
  }

  p <- ggplot2::ggplot(df_delta, ggplot2::aes(x = .data$mes,
                                              y = .data$r,
                                              fill = .data$variable)) +
    ggplot2::geom_col(alpha = 0.8)

  if (has_bootstrap) {
    p <- p + ggplot2::geom_errorbar(
      ggplot2::aes(ymin = .data$ci_lower, ymax = .data$ci_upper),
      width = 0.25, color = "gray20", na.rm = TRUE
    )
  }

  p <- p +
    ggplot2::scale_fill_manual(
      name   = "",
      values = stats::setNames(color, variable)
    ) +
    ggplot2::geom_hline(yintercept = c(alpha_95, -alpha_95),
                        linetype = "dashed", color = "gray30") +
    ggplot2::geom_hline(yintercept = c(alpha_99, -alpha_99),
                        linetype = "dotdash", color = "gray50") +
    ggplot2::coord_cartesian(ylim = ylim) +
    ggplot2::labs(
      title    = sitio,
      subtitle = paste("Cronología:", tipo_crono,
                       "| Delta =", delta,
                       "| Prewhite:", prewhite),
      y        = "r de Pearson",
      caption  = caption_text,
      x        = NULL
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      axis.text.x     = ggplot2::element_text(angle = 45, hjust = 1),
      legend.position = "bottom"
    )

  if (isTRUE(save)) {
    if (is.null(file)) stop("Si `save = TRUE`, debe indicar `file`.", call. = FALSE)
    ggplot2::ggsave(file, p, width = 9, height = 5)
  }

  p
}
