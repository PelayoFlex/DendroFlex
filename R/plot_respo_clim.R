#' Heatmap de correlaciones meses x deltas
#'
#' Grafica la matriz de correlaciones devuelta por [respo_clim()] como un
#' heatmap (meses en eje Y, deltas en eje X). Los valores significativos al
#' nivel `alpha` se muestran en negrita.
#'
#' @param respo Salida de [respo_clim()].
#' @param variable `character(1)` para el subtítulo (nombre de la variable
#'   climática).
#' @param alpha `numeric(1)` en (0, 1). Nivel de significancia paramétrico.
#' @param periodo `character(2)` opcional. Vector con dos nombres de mes en
#'   notación `p_*` / `*` / `f_*` para acotar el rango (e.g.,
#'   `c("p_Ago", "f_May")`). Si es `NULL`, muestra los 36 meses.
#' @param titulo `character(1)`. Título del gráfico.
#' @param pal,pal_dir Paleta de \pkg{RColorBrewer} para
#'   [ggplot2::scale_fill_distiller()] y su dirección (`1` o `-1`).
#' @param nueva_ventana `logical(1)`. Si `TRUE` abre una ventana gráfica
#'   nueva (sólo en sesiones interactivas).
#'
#' @return Objeto `ggplot`.
#'
#' @examples
#' \dontrun{
#' plot_respo_clim(resp, variable = "Tmean", alpha = 0.05,
#'                 periodo = c("p_Ago", "f_May"))
#' }
#'
#' @importFrom reshape2 melt
#' @importFrom ggplot2 ggplot aes geom_tile geom_text scale_fill_distiller
#'   labs theme_minimal theme element_text element_blank
#' @importFrom stats pt
#' @export
plot_respo_clim <- function(respo,
                            variable      = NULL,
                            alpha         = 0.05,
                            periodo       = NULL,
                            titulo        = "Matriz de correlación clima-crecimiento",
                            pal           = "RdBu",
                            pal_dir       = 1,
                            nueva_ventana = FALSE) {

  r          <- respo$r
  yrs        <- respo$info$years
  n          <- respo$info$n
  crono_type <- respo$info$crono_tipo
  prewhite   <- respo$info$prewhite

  cap_txt <- paste0(
    "Periodo: ", min(yrs), "-", max(yrs),
    "  |  Tipo cronología: ", crono_type,
    "  |  Prewhite clima: ",  prewhite
  )

  # p-values paramétricos
  pval <- matrix(NA_real_, nrow = nrow(r), ncol = ncol(r))
  for (i in seq_len(nrow(r))) {
    for (j in seq_len(ncol(r))) {
      rv <- r[i, j]
      if (!is.na(rv) && abs(rv) < 1) {
        tstat <- abs(rv) * sqrt((n - 2) / (1 - rv^2))
        pval[i, j] <- 2 * (1 - stats::pt(tstat, df = n - 2))
      }
    }
  }

  df <- reshape2::melt(r, varnames = c("mes_label", "delta_ind"),
                       value.name = "r")
  df$p   <- as.vector(pval)
  df$sig <- !is.na(df$p) & df$p < alpha
  df$delta_num   <- as.integer(sub("^Δ", "", as.character(df$delta_ind)))
  df$delta_label <- factor(
    df$delta_num,
    levels = sort(unique(df$delta_num)),
    labels = sprintf("Δ = %d", sort(unique(df$delta_num)))
  )

  full_month_order <- .full_month_order()
  df$mes_label <- factor(df$mes_label, levels = full_month_order)
  df <- df[!is.na(df$mes_label), ]

  if (!is.null(periodo)) {
    if (length(periodo) != 2 || !all(periodo %in% full_month_order)) {
      stop("`periodo` debe ser un vector con dos nombres de mes válidos (ej: c('p_Ago', 'f_May')).",
           call. = FALSE)
    }
    i1 <- which(full_month_order == periodo[1])
    i2 <- which(full_month_order == periodo[2])
    if (i1 > i2) {
      stop("`periodo[1]` debe ser cronológicamente anterior o igual a `periodo[2]`.",
           call. = FALSE)
    }
    levels_to_keep <- full_month_order[i1:i2]
    df <- df[df$mes_label %in% levels_to_keep, ]
    df$mes_label <- droplevels(df$mes_label)
  }

  if (isTRUE(nueva_ventana) && interactive() &&
      requireNamespace("grDevices", quietly = TRUE) &&
      grDevices::dev.interactive()) {
    grDevices::dev.new()
  }

  p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$delta_label,
                                        y = .data$mes_label,
                                        fill = .data$r)) +
    ggplot2::geom_tile(color = "white") +
    ggplot2::scale_fill_distiller(
      palette = pal, limits = c(-1, 1),
      name = expression(r), direction = pal_dir
    ) +
    ggplot2::labs(
      x = NULL, y = NULL,
      title    = titulo,
      subtitle = paste0("Variable: ", variable %||% "—",
                        " | Nivel de significancia: ",
                        round(100 - alpha * 100, 1), "%"),
      caption  = cap_txt
    ) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      axis.text.x  = ggplot2::element_text(angle = 45, hjust = 1),
      axis.ticks   = ggplot2::element_blank(),
      panel.grid   = ggplot2::element_blank(),
      plot.caption = ggplot2::element_text(hjust = 1)
    )

  df_lbl <- df[!is.na(df$r), ]
  p + ggplot2::geom_text(
    data     = df_lbl,
    ggplot2::aes(label = sprintf("%.2f", .data$r)),
    fontface = ifelse(df_lbl$sig, "bold", "plain"),
    size     = 3
  )
}
