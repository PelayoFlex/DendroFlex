#' Respuesta clima-crecimiento con ventana móvil y prewhitening AR opcional
#'
#' Calcula la matriz de correlación de Pearson entre una cronología y una
#' variable climática mensual, considerando los 12 meses del año previo
#' (`p_*`), los 12 del año actual y los 12 del año siguiente (`f_*`).
#' Adicionalmente puede ampliar la ventana mensual hacia atrás (`max_delta`)
#' agregando los meses por suma o promedio, aplicar `prewhitening` AR sobre
#' la serie climática agregada y estimar intervalos de confianza por
#' bootstrap percentil para las correlaciones significativas.
#'
#' @details
#' La matriz climática extendida `clim_rc` tiene 36 columnas:
#' los 12 meses del año previo (`p_Ene` ... `p_Dic`), los 12 del año actual
#' (`Ene` ... `Dic`) y los 12 del siguiente (`f_Ene` ... `f_Dic`). El
#' parámetro `max_delta` define la cantidad máxima de meses incluidos hacia
#' atrás en la ventana móvil. Por ejemplo, `max_delta = 3` evalúa ventanas
#' de 1, 2, 3 y 4 meses para cada mes ancla.
#'
#' Si `prewhite_clim = TRUE`, se ajusta un modelo ARIMA(p,d,0) (sin término
#' MA, sin estacionalidad ni constante) con [forecast::auto.arima()] y se
#' utilizan los residuos como predictor. Los órdenes se reportan en
#' `prewhite_models`.
#'
#' Si `bootstrap = TRUE`, se calcula un intervalo de confianza por bootstrap
#' percentil con `n_boot` réplicas, **solo** para las correlaciones que
#' superan el valor crítico paramétrico al nivel `alpha`. Esto evita el
#' costo de bootstrapear todas las ventanas/meses cuando la mayoría no son
#' significativas.
#'
#' @param clim `matrix` o `data.frame` con 13 columnas: año + 12 meses de la
#'   variable climática (en el orden Ene-Dic).
#' @param crono Cronología: objeto `crn` (\pkg{dplR}) o `data.frame` con la
#'   columna `std` (o `res`) y los años en una columna (`year`, `agno`,
#'   `yr`, ...) o en `rownames`.
#' @param max_delta `integer(1) >= 0`. Número máximo de meses a agregar
#'   hacia atrás en la ventana móvil. Por defecto `0` (sin ventana).
#' @param type `character(1)`. Tipo de agregación de la ventana: `"sum"`
#'   para sumas (típico de precipitación) o `"avg"` para promedios
#'   (temperatura, humedad, etc.).
#' @param prewhite_clim `logical(1)`. Si `TRUE`, prewhitenea la serie
#'   climática con un AR ajustado por [forecast::auto.arima()].
#' @param crono_res `logical(1)`. Si `TRUE`, usa la cronología residual
#'   (columna `res`) en lugar de la estándar (`std`).
#' @param ic_choice `character(1)`. Criterio de información para
#'   `auto.arima()`: `"aicc"` (por defecto), `"aic"` o `"bic"`.
#' @param bootstrap `logical(1)`. Si `TRUE`, calcula IC bootstrap percentil
#'   para las correlaciones significativas.
#' @param n_boot `integer(1)`. Número de réplicas bootstrap. Por defecto `1000`.
#' @param alpha `numeric(1)`. Nivel de significancia (dos colas) usado para
#'   determinar qué correlaciones requieren IC bootstrap. Por defecto `0.05`.
#'
#' @return Lista con:
#' \describe{
#'   \item{`r`}{Matriz de correlaciones (36 meses x `max_delta + 1` deltas).}
#'   \item{`ci_lower`, `ci_upper`}{Matrices con los límites del IC bootstrap
#'   (solo si `bootstrap = TRUE`).}
#'   \item{`clim_rc`}{Matriz climática extendida (previo/actual/siguiente).}
#'   \item{`crono_rc`}{`data.frame` con `year` y `crono`.}
#'   \item{`info`}{Lista con metadatos (años, n, tipo de cronología,
#'   `prewhite`, agregación, criterio IC, parámetros bootstrap).}
#'   \item{`top_bottom_df`}{`data.frame` con los predictores asociados a las
#'   10 correlaciones más positivas y las 10 más negativas (útil para
#'   inspección rápida; ver Nota).}
#'   \item{`prewhite_models`}{Matriz con los órdenes ARIMA ajustados
#'   (`NULL` si `prewhite_clim = FALSE`).}
#' }
#'
#' @note La sección `top_bottom_df` selecciona 10 correlaciones positivas y
#'   10 negativas extremas con `sort(decreasing = TRUE)` + `head()`/`tail()`.
#'   No se ordenan por `abs(r)` para mantener la interpretación de respuestas
#'   antagónicas (positivas vs negativas). Si necesitas un ranking por
#'   magnitud absoluta, ordena `r` directamente.
#'
#' @examples
#' \dontrun{
#' resp <- respo_clim(
#'   clim          = tmean_matrix,   # año + 12 meses
#'   crono         = crono_peh_sss,
#'   max_delta     = 3,
#'   type          = "avg",
#'   prewhite_clim = TRUE,
#'   bootstrap     = TRUE,
#'   n_boot        = 500
#' )
#' }
#'
#' @importFrom stats cor qt quantile resid setNames complete.cases
#' @export
respo_clim <- function(clim,
                       crono,
                       max_delta     = 0,
                       type          = c("sum", "avg"),
                       prewhite_clim = FALSE,
                       crono_res     = FALSE,
                       ic_choice     = c("aicc", "aic", "bic"),
                       bootstrap     = FALSE,
                       n_boot        = 1000,
                       alpha         = 0.05) {

  type      <- match.arg(type)
  ic_choice <- match.arg(ic_choice)

  if (!is.numeric(max_delta) || length(max_delta) != 1 ||
      max_delta < 0 || max_delta != floor(max_delta)) {
    stop("`max_delta` debe ser un entero escalar >= 0.", call. = FALSE)
  }
  if (!is.numeric(alpha) || alpha <= 0 || alpha >= 1) {
    stop("`alpha` debe ser un escalar en (0, 1).", call. = FALSE)
  }
  if (!is.numeric(n_boot) || n_boot < 100) {
    stop("`n_boot` debe ser numérico y >= 100.", call. = FALSE)
  }

  if (isTRUE(prewhite_clim) && !requireNamespace("forecast", quietly = TRUE)) {
    stop("Se requiere el paquete 'forecast' para `prewhite_clim = TRUE`.",
         call. = FALSE)
  }

  clim_mat <- as.matrix(clim)
  if (ncol(clim_mat) != 13) {
    stop("`clim` debe tener 13 columnas: año + 12 meses climáticos.",
         call. = FALSE)
  }

  if (is.matrix(crono)) crono <- as.data.frame(crono)

  # 1. Extraer cronología y años
  val_tag     <- if (isTRUE(crono_res)) "res" else "std"
  crono_label <- val_tag
  if (isTRUE(crono_res) && "ars" %in% colnames(crono)) {
    crono_label <- "res (arstan)"
  }

  year_col_names <- c("year", "agno", "años", "anos", "yrs", "yr")
  if (inherits(crono, "crn")) {
    dfc <- as.data.frame(crono)
    yrs <- as.integer(rownames(dfc))
  } else {
    dfc <- as.data.frame(crono)
    lower_cols <- tolower(colnames(dfc))
    match_idx  <- which(lower_cols %in% year_col_names)
    if (length(match_idx) >= 1) {
      yrs <- as.integer(dfc[[colnames(dfc)[match_idx[1]]]])
    } else if (!is.null(rownames(dfc)) &&
               suppressWarnings(all(!is.na(as.integer(rownames(dfc)))))) {
      yrs <- as.integer(rownames(dfc))
    } else {
      stop("`crono` debe ser crn o data.frame con columna/rownames de años.",
           call. = FALSE)
    }
  }
  if (!val_tag %in% colnames(dfc)) {
    stop(sprintf("No se encuentra la columna '%s' en la cronología.", val_tag),
         call. = FALSE)
  }

  y_mat   <- data.frame(year = yrs, crono = dfc[[val_tag]])
  df_clim <- data.frame(year = clim_mat[, 1], clim_mat[, -1])
  df_merge <- merge(df_clim, y_mat, by = "year", all = FALSE)
  df_merge <- df_merge[stats::complete.cases(df_merge), ]

  years     <- df_merge$year
  n         <- nrow(df_merge)
  crono_vec <- df_merge$crono
  clim_trim <- as.matrix(df_merge[, 2:13])

  # 2. Matriz climática extendida (previo / actual / siguiente)
  col_abbr        <- .month_abbr_es()
  clim_rc_colnames <- c(paste0("p_", col_abbr), col_abbr, paste0("f_", col_abbr))
  clim_rc <- matrix(NA_real_, n, 36,
                    dimnames = list(as.character(years), clim_rc_colnames))
  clim_rc[2:n,        1:12 ] <- clim_trim[1:(n - 1), ]
  clim_rc[,          13:24 ] <- clim_trim
  clim_rc[1:(n - 1), 25:36 ] <- clim_trim[2:n, ]

  # 3. Bucle principal de correlaciones (+ bootstrap opcional)
  deltas    <- 0:max_delta
  dim_names <- list(colnames(clim_rc), paste0("Δ", deltas))

  n_months <- length(clim_rc_colnames)
  n_delta  <- length(deltas)
  r_mat         <- matrix(NA_real_,      nrow = n_months, ncol = n_delta, dimnames = dim_names)
  ar_models_mat <- matrix(NA_character_, nrow = n_months, ncol = n_delta, dimnames = dim_names)
  ci_lower_mat  <- matrix(NA_real_,      nrow = n_months, ncol = n_delta, dimnames = dim_names)
  ci_upper_mat  <- matrix(NA_real_,      nrow = n_months, ncol = n_delta, dimnames = dim_names)

  for (d in seq_along(deltas)) {
    delta <- deltas[d]
    for (aa in seq_len(ncol(clim_rc))) {
      start_col <- aa - delta
      if (start_col < 1) next

      win <- clim_rc[, start_col:aa, drop = FALSE]
      pred_raw <- if (type == "avg") rowMeans(win, na.rm = TRUE)
                  else                rowSums (win, na.rm = TRUE)

      # Bugfix: rowSums(.., na.rm=TRUE) devuelve 0 cuando todos los valores
      # son NA; forzamos NA explícito para no contaminar la correlación
      # en años con todos los meses faltantes (típico de p_* en el primer
      # año y f_* en el último).
      all_na <- rowSums(!is.na(win)) == 0
      pred_raw[all_na] <- NA_real_

      valid_idx    <- !is.na(pred_raw) & is.finite(pred_raw)
      crono_subset <- crono_vec[valid_idx]
      pred_subset  <- pred_raw [valid_idx]
      n_valid      <- length(crono_subset)
      if (n_valid < 10) next

      final_pred <- if (isTRUE(prewhite_clim)) {
        fit <- tryCatch(
          forecast::auto.arima(
            pred_subset, max.q = 0, d = 0,
            seasonal = FALSE, allowdrift = FALSE, ic = ic_choice
          ),
          error = function(e) NULL
        )
        if (!is.null(fit)) {
          model_orders <- fit$arma
          p_ord <- model_orders[1]
          q_ord <- model_orders[2]
          d_ord <- model_orders[6]
          ar_models_mat[aa, d] <- sprintf("ARIMA(%d,%d,%d)", p_ord, d_ord, q_ord)
          stats::resid(fit)
        } else {
          pred_subset
        }
      } else {
        pred_subset
      }

      r_val <- stats::cor(crono_subset, final_pred,
                          use = "pairwise.complete.obs")
      r_mat[aa, d] <- r_val

      if (isTRUE(bootstrap) && !is.na(r_val)) {
        r_crit <- critical_r(alpha = alpha, n = n_valid)
        if (abs(r_val) >= r_crit) {
          boot_cor <- replicate(n_boot, {
            idx <- sample.int(n_valid, replace = TRUE)
            stats::cor(crono_subset[idx], final_pred[idx])
          })
          ci <- stats::quantile(
            boot_cor, probs = c(alpha / 2, 1 - alpha / 2), na.rm = TRUE
          )
          ci_lower_mat[aa, d] <- ci[1]
          ci_upper_mat[aa, d] <- ci[2]
        }
      }
    }
  }

  # 4. top_bottom_df: predictores asociados a las 10 correlaciones más
  #    positivas y las 10 más negativas (inspección rápida).
  r_vals   <- stats::setNames(
    as.vector(r_mat),
    outer(rownames(r_mat), colnames(r_mat), paste, sep = "_")
  )
  r_sorted   <- sort(r_vals, decreasing = TRUE, na.last = NA)
  top_bottom <- c(utils::head(r_sorted, 10), utils::tail(r_sorted, 10))

  df_tb <- as.data.frame(matrix(NA_real_, nrow = n, ncol = length(top_bottom)))
  rownames(df_tb) <- years

  for (i in seq_along(top_bottom)) {
    nm    <- names(top_bottom)[i]
    parts <- strsplit(nm, "_Δ")[[1]]
    var   <- parts[1]
    d_val <- as.integer(parts[2])
    idx_row   <- which(colnames(clim_rc) == var)
    start_col <- idx_row - d_val
    win <- clim_rc[, start_col:idx_row, drop = FALSE]
    raw <- if (type == "avg") rowMeans(win, na.rm = TRUE)
           else                rowSums (win, na.rm = TRUE)
    raw[rowSums(!is.na(win)) == 0] <- NA_real_

    valid_idx  <- !is.na(raw) & is.finite(raw)
    raw_subset <- raw[valid_idx]

    pred <- if (isTRUE(prewhite_clim) && length(raw_subset) > 10) {
      fit <- tryCatch(
        forecast::auto.arima(
          raw_subset, max.q = 0, d = 0,
          seasonal = FALSE, allowdrift = FALSE, ic = ic_choice
        ),
        error = function(e) NULL
      )
      if (!is.null(fit)) stats::resid(fit) else raw_subset
    } else {
      raw_subset
    }
    df_tb[valid_idx, i] <- pred
  }

  new_names <- vapply(names(top_bottom), function(nm) {
    parts <- strsplit(nm, "_Δ")[[1]]
    var   <- parts[1]
    d_val <- as.integer(parts[2])
    model_str <- ar_models_mat[
      which(rownames(ar_models_mat) == var),
      which(colnames(ar_models_mat) == paste0("Δ", d_val))
    ]
    base_name <- gsub("Δ", "d", nm)
    if (isTRUE(prewhite_clim) && !is.na(model_str)) {
      model_order <- sub("ARIMA", "", model_str)
      paste0(base_name, "_AR", trimws(model_order))
    } else {
      base_name
    }
  }, character(1))
  colnames(df_tb) <- new_names

  top_bottom_df <- cbind(year = years, crono = crono_vec, df_tb)

  list(
    r        = r_mat,
    ci_lower = if (isTRUE(bootstrap)) ci_lower_mat else NULL,
    ci_upper = if (isTRUE(bootstrap)) ci_upper_mat else NULL,
    clim_rc  = clim_rc,
    crono_rc = data.frame(year = years, crono = crono_vec),
    info     = list(
      years      = years,
      n          = n,
      crono_tipo = crono_label,
      prewhite   = prewhite_clim,
      tipo       = type,
      ic         = ic_choice,
      bootstrap  = bootstrap,
      n_boot     = if (isTRUE(bootstrap)) n_boot else NULL,
      alpha      = alpha
    ),
    top_bottom_df   = top_bottom_df,
    prewhite_models = if (isTRUE(prewhite_clim)) ar_models_mat else NULL
  )
}
