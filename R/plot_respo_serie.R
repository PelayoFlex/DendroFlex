# Construye una etiqueta tipo "SOND" desde los meses de la ventana del par
# (mes, delta), respetando transiciones p_ -> año actual -> f_.
# Ejemplos:
#   c("Sep","Oct","Nov","Dic")                      -> "SOND"
#   c("p_Sep","p_Oct","p_Nov","p_Dic","Ene","Feb")  -> "pSOND_EF"
#   c("Dic","f_Ene")                                -> "D_fE"
.build_window_label <- function(meses_window) {
  zone <- ifelse(grepl("^p_", meses_window), "p",
                 ifelse(grepl("^f_", meses_window), "f", ""))
  abbr <- sub("^[pf]_", "", meses_window)
  initials <- c(Ene = "E", Feb = "F", Mar = "M", Abr = "A",
                May = "M", Jun = "J", Jul = "J", Ago = "A",
                Sep = "S", Oct = "O", Nov = "N", Dic = "D")
  letras <- initials[abbr]
  out <- ""
  prev_zone <- NA_character_
  for (i in seq_along(letras)) {
    if (!identical(zone[i], prev_zone)) {
      if (i > 1L) out <- paste0(out, "_")
      if (nzchar(zone[i])) out <- paste0(out, zone[i])
    }
    out <- paste0(out, letras[i])
    prev_zone <- zone[i]
  }
  out
}


#' Graficar cronología y serie climática reconstruida desde una respo
#'
#' Toma la salida de [respo_clim()], reconstruye la serie climática
#' agregada para un par (`mes`, `delta`) cualquiera presente en la respo y
#' la grafica superpuesta a la cronología con eje secundario. Permite
#' visualizar cualquier combinación mes/delta sin tener que buscarla en
#' `respo$top_bottom_df`.
#'
#' @details
#' La serie climática se reconstruye con la misma lógica de [respo_clim()]:
#' agregación por suma o promedio (según `respo$info$tipo`) sobre la
#' ventana mensual definida por (`mes`, `delta`). Si la respo se calculó
#' con `prewhite_clim = TRUE`, se reproduce el `prewhitening` AR para
#' fidelidad con `respo$r`; de lo contrario se usa la serie cruda.
#'
#' Posteriormente la serie se **centra** como anomalía
#' (`pred - mean(pred)`) y se reescala dinámicamente con un factor
#' `c_scale = max(|RWI - 1|) / max(|anomalía|)` para que ambas líneas
#' tengan rango visual comparable. El eje secundario muestra la anomalía
#' en sus unidades originales.
#'
#' El coeficiente de correlación reportado en el subtítulo se calcula
#' sobre los valores efectivamente graficados (no se lee desde
#' `respo$r`).
#'
#' Cuando `mes` o `delta` son `NULL`, la función pregunta el valor por
#' consola (modo interactivo).
#'
#' @param respo Salida de [respo_clim()].
#' @param mes `character(1)`. Mes ancla en la matriz climática extendida
#'   (e.g., `"Dic"`, `"p_Ago"`, `"f_Mar"`). Si es `NULL`, se pregunta por
#'   consola.
#' @param delta `integer(1) >= 0`. Número de meses agregados hacia atrás
#'   desde el mes ancla. Si es `NULL`, se pregunta por consola.
#' @param color_crono,color_clim `character(1)`. Colores de la cronología
#'   y de la serie climática.
#' @param nombre_crono `character(1)`. Rótulo de la cronología en la
#'   leyenda. Por defecto `"Cronología"`.
#' @param nombre_clim `character(1)`. Rótulo de la serie climática. Si es
#'   `NULL`, se construye automáticamente a partir de los meses de la
#'   ventana siguiendo la convención dendro (e.g., `Dic` + Δ=3 → `"SOND"`,
#'   con prefijos `p`/`f` si la ventana cruza zonas).
#' @param unidad_clim `character(1)`. Unidad de la variable climática
#'   (e.g., `"mm"`, `"°C"`). Se inserta en el rótulo del eje secundario.
#' @param titulo `character(1)`. Título del gráfico (opcional).
#' @param linewidth `numeric(1)`. Grosor de las líneas.
#' @param base_size `numeric(1)`. Tamaño base de tipografía.
#'
#' @return Lista invisible con:
#' \describe{
#'   \item{`plot`}{Objeto `ggplot`.}
#'   \item{`data`}{`data.frame` con columnas `year`, `crono`, `clim`
#'   (anomalía centrada).}
#'   \item{`r`}{Coeficiente de correlación de Pearson entre `crono` y `clim`.}
#'   \item{`c_scale`}{Factor de escalado aplicado al eje secundario.}
#'   \item{`mes`, `delta`}{Par utilizado.}
#' }
#'
#' @examples
#' \dontrun{
#' resp <- respo_clim(pp_peh, crono_peh_sss,
#'                    max_delta = 6, type = "sum")
#'
#' # Modo programático
#' plot_respo_serie(resp, mes = "Dic", delta = 3,
#'                  color_clim = "blue3",
#'                  nombre_clim = "PP SOND", unidad_clim = "mm",
#'                  titulo = "PEH — Araucaria araucana")
#'
#' # Modo interactivo (pregunta mes y delta por consola)
#' plot_respo_serie(resp, color_clim = "blue3", unidad_clim = "mm")
#' }
#'
#' @importFrom ggplot2 ggplot aes geom_hline geom_line scale_color_manual
#'   scale_y_continuous scale_x_continuous sec_axis labs theme_minimal
#'   theme element_text element_blank
#' @importFrom stats cor resid setNames
#' @export
plot_respo_serie <- function(respo,
                             mes          = NULL,
                             delta        = NULL,
                             color_crono  = "black",
                             color_clim   = "blue3",
                             nombre_crono = "Cronología",
                             nombre_clim  = NULL,
                             unidad_clim  = "",
                             titulo       = NULL,
                             linewidth    = 0.7,
                             base_size    = 12) {

  if (!is.list(respo) ||
      is.null(respo$clim_rc) || is.null(respo$crono_rc) || is.null(respo$info)) {
    stop("`respo` no parece ser una salida de respo_clim() (faltan clim_rc/crono_rc/info).",
         call. = FALSE)
  }

  meses_disp  <- colnames(respo$clim_rc)
  deltas_disp <- suppressWarnings(as.integer(sub("^Δ", "", colnames(respo$r))))
  max_delta   <- max(deltas_disp, na.rm = TRUE)

  # Prompts interactivos
  if (is.null(mes)) {
    cat("Meses disponibles (p_*, año actual, f_*):\n")
    cat(paste(meses_disp, collapse = " "), "\n")
    mes <- trimws(readline(prompt = "Mes (e.g., 'Dic', 'p_Ago', 'f_Mar'): "))
  }
  if (is.null(delta)) {
    cat(sprintf("Deltas disponibles: 0 a %d\n", max_delta))
    delta <- as.integer(trimws(
      readline(prompt = sprintf("Delta (0-%d): ", max_delta))
    ))
  }

  if (!mes %in% meses_disp) {
    stop("Mes '", mes, "' no existe en la respo.", call. = FALSE)
  }
  if (is.na(delta) || delta < 0 || delta > max_delta) {
    stop(sprintf("Delta inválido. Debe ser un entero entre 0 y %d.", max_delta),
         call. = FALSE)
  }

  idx_col   <- which(meses_disp == mes)
  start_col <- idx_col - delta
  if (start_col < 1) {
    stop(sprintf("La combinación (mes='%s', delta=%d) sale de la matriz climática extendida.",
                 mes, delta), call. = FALSE)
  }

  win <- respo$clim_rc[, start_col:idx_col, drop = FALSE]
  pred_raw <- if (respo$info$tipo == "avg") {
    rowMeans(win, na.rm = TRUE)
  } else {
    rowSums(win, na.rm = TRUE)
  }
  pred_raw[rowSums(!is.na(win)) == 0] <- NA_real_

  # Prewhitening si la respo lo usó
  if (isTRUE(respo$info$prewhite)) {
    if (!requireNamespace("forecast", quietly = TRUE)) {
      stop("La respo usó prewhitening; se requiere `forecast` para reproducirlo.",
           call. = FALSE)
    }
    valid  <- !is.na(pred_raw) & is.finite(pred_raw)
    ic_use <- if (!is.null(respo$info$ic)) respo$info$ic else "aicc"
    fit <- tryCatch(
      forecast::auto.arima(
        pred_raw[valid], max.q = 0, d = 0,
        seasonal = FALSE, allowdrift = FALSE, ic = ic_use
      ),
      error = function(e) NULL
    )
    if (!is.null(fit)) {
      out <- rep(NA_real_, length(pred_raw))
      out[valid] <- as.numeric(stats::resid(fit))
      pred_raw <- out
    }
  }

  anomalia <- pred_raw - mean(pred_raw, na.rm = TRUE)

  df <- data.frame(
    year  = respo$crono_rc$year,
    crono = respo$crono_rc$crono,
    clim  = anomalia
  )

  max_dev_rwi  <- max(abs(df$crono - 1), na.rm = TRUE)
  max_dev_clim <- max(abs(df$clim),       na.rm = TRUE)
  if (!is.finite(max_dev_clim) || max_dev_clim == 0) {
    stop("La serie climática reconstruida es constante o NA. Revisa el par (mes, delta).",
         call. = FALSE)
  }
  c_scale <- max_dev_rwi / max_dev_clim

  r_val <- stats::cor(df$crono, df$clim, use = "pairwise.complete.obs")
  n_pares <- sum(!is.na(df$crono) & !is.na(df$clim))

  if (is.null(nombre_clim)) {
    meses_window <- colnames(respo$clim_rc)[start_col:idx_col]
    nombre_clim  <- .build_window_label(meses_window)
  }

  sec_name <- if (nzchar(unidad_clim)) {
    sprintf("Anomalía %s [%s]", nombre_clim, unidad_clim)
  } else {
    sprintf("Anomalía %s", nombre_clim)
  }

  subt <- sprintf("r = %.2f  |  n = %d", r_val, n_pares)

  p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$year)) +
    ggplot2::geom_hline(yintercept = 1, linetype = 2, color = "gray50") +
    ggplot2::geom_line(
      ggplot2::aes(y = .data$crono, color = nombre_crono),
      linewidth = linewidth
    ) +
    ggplot2::geom_line(
      ggplot2::aes(y = 1 + c_scale * .data$clim, color = nombre_clim),
      linewidth = linewidth
    ) +
    ggplot2::scale_color_manual(
      values = stats::setNames(
        c(color_crono, color_clim),
        c(nombre_crono, nombre_clim)
      )
    ) +
    ggplot2::scale_y_continuous(
      name     = "Cronología RWI",
      sec.axis = ggplot2::sec_axis(~ (. - 1) / c_scale, name = sec_name)
    ) +
    ggplot2::scale_x_continuous(n.breaks = 10) +
    ggplot2::labs(title = titulo, subtitle = subt) +
    ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.subtitle        = ggplot2::element_text(face = "italic", hjust = 0),
      legend.title         = ggplot2::element_blank(),
      legend.position      = "bottom",
      legend.justification = "center",
      axis.title.x         = ggplot2::element_blank(),
      axis.text.y.right    = ggplot2::element_text(colour = color_clim),
      axis.title.y.right   = ggplot2::element_text(colour = color_clim, face = "bold"),
      axis.text.y.left     = ggplot2::element_text(colour = color_crono),
      axis.title.y.left    = ggplot2::element_text(colour = color_crono, face = "bold")
    )

  print(p)
  invisible(list(
    plot    = p,
    data    = df,
    r       = r_val,
    c_scale = c_scale,
    mes     = mes,
    delta   = delta
  ))
}
