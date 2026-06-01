#' Ejecutar respo_clim() sobre múltiples variables climáticas
#'
#' Aplica [respo_clim()] a cada elemento de una lista de matrices climáticas
#' y devuelve un `data.frame` en formato largo con todas las correlaciones.
#'
#' @param crono Cronología (objeto `crn` o `data.frame`) pasada a
#'   [respo_clim()].
#' @param clima_set `list` nombrada con las matrices climáticas (cada una
#'   con año + 12 meses). El nombre de cada elemento se usa como
#'   identificador de variable en la salida.
#' @param max_delta `integer(1) >= 0`. Pasado a [respo_clim()].
#' @param set_sum `character`. Vector con los nombres de las variables a
#'   las que se aplica `type = "sum"` (típicamente precipitación, días con
#'   nieve, etc.). El resto usa `type = "avg"`. Por defecto `NULL` (todas
#'   con `"avg"`).
#' @param prewhite_clim,crono_res Pasados a [respo_clim()].
#'
#' @return `data.frame` (`tibble`) en formato largo con columnas:
#'   `month`, `delta`, `r`, `variable`, `type`, `crono`, `prewhite`.
#'
#' @examples
#' \dontrun{
#' respo_batch(
#'   crono     = crono_peh_sss,
#'   clima_set = list(Tmean = tmean_mat, PP = pp_mat),
#'   max_delta = 3,
#'   set_sum   = "PP",
#'   prewhite_clim = TRUE
#' )
#' }
#'
#' @importFrom purrr imap_dfr
#' @importFrom tidyr pivot_longer
#' @importFrom dplyr mutate
#' @importFrom stringr str_remove
#' @export
respo_batch <- function(crono,
                        clima_set,
                        max_delta     = 0,
                        set_sum       = NULL,
                        prewhite_clim = FALSE,
                        crono_res     = FALSE) {

  if (!is.list(clima_set) || is.null(names(clima_set))) {
    stop("`clima_set` debe ser una lista nombrada de matrices/data.frames climáticos.",
         call. = FALSE)
  }
  set_sum <- if (is.null(set_sum)) character(0) else as.character(set_sum)

  purrr::imap_dfr(clima_set, function(clim, varname) {
    type_i <- if (varname %in% set_sum) "sum" else "avg"

    out <- respo_clim(
      clim          = clim,
      crono         = crono,
      max_delta     = max_delta,
      type          = type_i,
      prewhite_clim = prewhite_clim,
      crono_res     = crono_res
    )

    df <- as.data.frame(out$r)
    df$month <- rownames(out$r) %||% as.character(seq_len(nrow(out$r)))

    df |>
      tidyr::pivot_longer(
        cols = -"month", names_to = "delta", values_to = "r"
      ) |>
      dplyr::mutate(
        delta    = as.numeric(stringr::str_remove(.data$delta, "Δ")),
        variable = varname,
        type     = type_i,
        crono    = ifelse(isTRUE(crono_res), "res", "std"),
        prewhite = prewhite_clim
      )
  })
}
