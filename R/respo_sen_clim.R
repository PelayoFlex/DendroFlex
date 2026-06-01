#' Análisis de sensibilidad clima-crecimiento por subperíodos
#'
#' Ejecuta [respo_clim()] (`max_delta = 0`) sobre una misma variable
#' climática para distintos subperíodos temporales y devuelve una matriz
#' de correlaciones meses x períodos. Útil para evaluar la estabilidad
#' temporal de la respuesta clima-crecimiento (e.g., previo y posterior a
#' un cambio de régimen, o ventanas móviles para detectar pérdida de
#' acoplamiento).
#'
#' @param variable_clim `data.frame` con columna `agno` (año) y 12 columnas
#'   mensuales en el orden Ene-Dic, **en ese orden**: año en la primera
#'   columna y meses a continuación (igual al formato esperado por
#'   `respo_clim()`).
#' @param cronologia Cronología (objeto `crn` o `data.frame`).
#' @param periodos_list Lista nombrada de vectores de longitud 2 con el
#'   primer y último año de cada subperíodo. Ej:
#'   `list("1950-1990" = c(1950, 1990), "1991-2020" = c(1991, 2020))`.
#' @param crono_res,prewhite_clim,type Argumentos pasados a [respo_clim()].
#'
#' @return `data.frame` con la columna `Mes` (incluye meses previos `p_*` y
#'   siguientes `f_*`) y una columna numérica por subperíodo.
#'
#' @examples
#' \dontrun{
#' periodos <- list(
#'   "1950-1990" = c(1950, 1990),
#'   "1991-2020" = c(1991, 2020)
#' )
#' tabla <- respo_sen_clim(
#'   variable_clim = tmean_df,
#'   cronologia    = crono_peh_sss,
#'   periodos_list = periodos,
#'   crono_res     = TRUE
#' )
#' }
#'
#' @importFrom purrr imap
#' @importFrom dplyr filter
#' @importFrom tibble rownames_to_column
#' @importFrom rlang .data
#' @export
respo_sen_clim <- function(variable_clim,
                           cronologia,
                           periodos_list,
                           crono_res     = FALSE,
                           prewhite_clim = FALSE,
                           type          = c("avg", "sum")) {

  type <- match.arg(type)

  if (!is.list(periodos_list) || is.null(names(periodos_list))) {
    stop("`periodos_list` debe ser una lista nombrada de vectores c(inicio, fin).",
         call. = FALSE)
  }
  if (!"agno" %in% colnames(variable_clim)) {
    stop("`variable_clim` debe contener la columna 'agno' con los años.",
         call. = FALSE)
  }

  lista_correlaciones <- purrr::imap(periodos_list, function(rango, periodo_nombre) {
    if (length(rango) != 2 || !is.numeric(rango)) {
      stop(sprintf("El período '%s' debe ser un vector numérico c(inicio, fin).",
                   periodo_nombre), call. = FALSE)
    }
    inicio <- rango[1]
    fin    <- rango[2]

    clima_filtrado <- dplyr::filter(
      variable_clim,
      .data$agno >= inicio & .data$agno <= fin
    )

    resultado_respo <- respo_clim(
      clim          = clima_filtrado,
      crono         = cronologia,
      max_delta     = 0,
      type          = type,
      prewhite_clim = prewhite_clim,
      crono_res     = crono_res
    )

    correlaciones_df <- as.data.frame(resultado_respo$r)
    colnames(correlaciones_df) <- periodo_nombre
    correlaciones_df
  })

  resultado_final <- do.call(cbind, lista_correlaciones)
  resultado_final <- tibble::rownames_to_column(resultado_final, var = "Mes")
  resultado_final
}
