#' Extraer series climáticas desde productos grillados CR2MET
#'
#' Extrae datos meteorológicos del producto CR2MET (Center for Climate and
#' Resilience Research, Chile) para una o varias coordenadas. Soporta las
#' versiones 2.0 (mensual, un archivo .nc) y 2.5 (diaria/mensual,
#' subcarpetas por variable). Puede entregar la serie completa o reorganizar
#' los datos como matriz anual con meses en columnas (formato apto para
#' [respo_clim()]).
#'
#' @param coord `data.frame` con la información de los sitios. Debe
#'   contener columnas con nombres reconocibles para sitio, longitud y
#'   latitud. Nombres aceptados (insensibles a mayúsculas):
#'   * sitio: `sitio`, `estacion`, `nombre`, `name`, `id`.
#'   * longitud: `lon`, `long`, `longitud`, `x`.
#'   * latitud: `lat`, `latitud`, `y`.
#' @param path_or_ncfile `character(1)`. Para `version = "2.0"`, ruta al
#'   único archivo `.nc`. Para `version = "2.5"`, ruta a la carpeta
#'   principal que contiene las subcarpetas `pr/` y/o `txn/`.
#' @param variable `character(1)`. Variable meteorológica:
#'   `"pp"` (precipitación), `"tmin"`, `"tmax"` o `"t"` (media de tmin/tmax
#'   en v2.5).
#' @param version `character(1)`. `"2.0"` o `"2.5"`.
#' @param matriz_mes `logical(1)`. Si `TRUE`, reorganiza la salida como
#'   matriz anual con columnas `yrs`, `ene`...`dic` (una matriz por sitio).
#'   En v2.5 (datos diarios) se agrega mensualmente con `sum` para `pp` y
#'   `mean` para temperatura.
#' @param save `logical(1)`. Si `TRUE`, guarda los datos extraídos en
#'   archivos `.csv` en el directorio actual.
#'
#' @return Si `length(sitios) == 1` y `matriz_mes = TRUE`, devuelve un
#'   `data.frame` con la matriz. Si hay varios sitios y `matriz_mes = TRUE`,
#'   una lista nombrada de matrices. Si `matriz_mes = FALSE`, un único
#'   `data.frame` con fechas en `rownames` y una columna por sitio.
#'
#' @examples
#' \dontrun{
#' coord <- data.frame(sitio = "PEH", lon = -71.043622, lat = -38.593807)
#'
#' # v2.0 (mensual)
#' pp_peh <- cr2met_ext(
#'   coord          = coord,
#'   path_or_ncfile = "cr2met/CR2MET_pr_v2.0_mon_1979_2019_005deg.nc",
#'   variable       = "pp",
#'   version        = "2.0",
#'   matriz_mes     = TRUE
#' )
#'
#' # v2.5 (diaria -> agregada a mes)
#' tmax_peh <- cr2met_ext(
#'   coord          = coord,
#'   path_or_ncfile = "cr2met/CR2MET_v2.5",
#'   variable       = "tmax",
#'   version        = "2.5",
#'   matriz_mes     = TRUE
#' )
#' }
#'
#' @importFrom dplyr group_by summarise rename mutate any_of select
#' @importFrom tidyr pivot_wider
#' @importFrom tibble rownames_to_column
#' @importFrom rlang sym .data ":="
#' @importFrom utils write.csv
#' @export
cr2met_ext <- function(coord,
                       path_or_ncfile,
                       variable    = c("pp", "t", "tmin", "tmax"),
                       version     = c("2.0", "2.5"),
                       matriz_mes  = FALSE,
                       save        = FALSE) {

  if (!requireNamespace("ncdf4", quietly = TRUE)) {
    stop("Se requiere el paquete 'ncdf4'. Instale con install.packages('ncdf4').",
         call. = FALSE)
  }
  if (!requireNamespace("lubridate", quietly = TRUE)) {
    stop("Se requiere el paquete 'lubridate'.", call. = FALSE)
  }

  version  <- match.arg(version)
  variable <- match.arg(variable)

  # --- Detección flexible de columnas de coordenadas ---
  nombres_coord_lower <- tolower(names(coord))
  posibles_lon     <- c("lon", "long", "longitud", "x")
  posibles_lat     <- c("lat", "latitud", "y")
  posibles_nombres <- c("sitio", "estacion", "nombre", "name", "id")

  idx_lon    <- which(nombres_coord_lower %in% posibles_lon)
  idx_lat    <- which(nombres_coord_lower %in% posibles_lat)
  idx_nombre <- which(nombres_coord_lower %in% posibles_nombres)

  if (length(idx_lon) != 1) {
    stop("No se encontró una (y sólo una) columna de longitud. Use: lon, long, longitud o x.",
         call. = FALSE)
  }
  if (length(idx_lat) != 1) {
    stop("No se encontró una (y sólo una) columna de latitud. Use: lat, latitud o y.",
         call. = FALSE)
  }
  if (length(idx_nombre) != 1) {
    stop("No se encontró una (y sólo una) columna para el nombre del sitio. Use: sitio, estacion, nombre, name o id.",
         call. = FALSE)
  }

  coord_lon      <- coord[[idx_lon]]
  coord_lat      <- coord[[idx_lat]]
  nombres_sitios <- as.character(coord[[idx_nombre]])

  if (version == "2.0") {
    data_sitios <- .cr2met_v20(path_or_ncfile, variable,
                               coord_lon, coord_lat, nombres_sitios)
  } else {
    data_sitios <- .cr2met_v25(path_or_ncfile, variable,
                               coord_lon, coord_lat, nombres_sitios)
  }

  # --- Reorganizar como matriz mensual ---
  if (isTRUE(matriz_mes)) {
    message("Transformando datos a formato de matriz anual por sitio...")
    lista_matrices <- lapply(nombres_sitios, function(sitio_actual) {
      .cr2met_to_monthly_matrix(data_sitios, sitio_actual, variable)
    })
    names(lista_matrices) <- nombres_sitios

    data_final <- if (length(nombres_sitios) == 1) {
      lista_matrices[[1]]
    } else {
      lista_matrices
    }
  } else {
    data_final <- data_sitios
    if (length(nombres_sitios) == 1) colnames(data_final) <- variable
  }

  # --- Guardado opcional ---
  if (isTRUE(save)) {
    version_tag <- gsub("\\.", "_", version)
    if (isTRUE(matriz_mes)) {
      message("Guardando matrices en archivos CSV separados...")
      for (nombre_sitio in nombres_sitios) {
        matriz_sitio <- if (length(nombres_sitios) == 1) {
          data_final
        } else {
          data_final[[nombre_sitio]]
        }
        file_name <- paste(variable, nombre_sitio, version_tag, "matriz.csv",
                           sep = "_")
        message(" -> Guardando: ", file_name)
        utils::write.csv(matriz_sitio, file_name,
                         quote = FALSE, row.names = FALSE)
      }
    } else {
      file_name <- paste(variable, "sitios", version_tag, "serie.csv",
                         sep = "_")
      message("Guardando datos en: ", file_name)
      utils::write.csv(data_final, file_name,
                       quote = FALSE, row.names = TRUE)
    }
  }

  message("Proceso finalizado.")
  data_final
}


# --- Helper interno: CR2MET v2.0 (un único archivo .nc, datos mensuales) -----
.cr2met_v20 <- function(path_or_ncfile, variable,
                        coord_lon, coord_lat, nombres_sitios) {

  if (!file.exists(path_or_ncfile)) {
    stop("Archivo NetCDF no encontrado: ", path_or_ncfile, call. = FALSE)
  }
  nc_data <- ncdf4::nc_open(path_or_ncfile)
  on.exit(ncdf4::nc_close(nc_data), add = TRUE)

  data_lon   <- ncdf4::ncvar_get(nc_data, "lon")
  data_lat   <- ncdf4::ncvar_get(nc_data, "lat")
  time_vals  <- ncdf4::ncvar_get(nc_data, "time")
  time_units <- ncdf4::ncatt_get(nc_data, "time", "units")$value

  var_map_v2 <- list(pp = "pr", tmin = "tmin", tmax = "tmax", t = "t2m")
  nc_var_name <- var_map_v2[[variable]]
  if (is.null(nc_var_name) || !nc_var_name %in% names(nc_data$var)) {
    stop(sprintf("La variable '%s' (esperada como '%s') no se encontró en el NetCDF.",
                 variable, nc_var_name), call. = FALSE)
  }
  data_met <- ncdf4::ncvar_get(nc_data, nc_var_name)

  date_parts  <- strsplit(time_units, " ")[[1]]
  by_unit     <- date_parts[1]
  origin_date <- as.Date(date_parts[3])
  # CR2MET v2.0 mensual: el primer paso de tiempo corresponde al inicio
  # del mes siguiente al origen declarado en `units`.
  y <- as.integer(format(origin_date, "%Y"))
  m <- as.integer(format(origin_date, "%m")) + 1L
  if (m > 12L) { y <- y + 1L; m <- m - 12L }
  start_date_corrected <- as.Date(sprintf("%04d-%02d-01", y, m))
  date <- seq.Date(from = start_date_corrected,
                   by   = by_unit,
                   length.out = length(time_vals))

  data_sitios <- as.data.frame(
    matrix(NA_real_, nrow = dim(data_met)[3], ncol = length(nombres_sitios))
  )
  colnames(data_sitios) <- nombres_sitios
  rownames(data_sitios) <- as.character(date)

  for (i in seq_along(coord_lon)) {
    idx_lon <- which.min(abs(data_lon - coord_lon[i]))
    idx_lat <- which.min(abs(data_lat - coord_lat[i]))
    data_sitios[, i] <- data_met[idx_lon, idx_lat, ]
  }
  data_sitios
}


# --- Helper interno: CR2MET v2.5 (carpeta con sub-archivos .nc, diarios) -----
.cr2met_v25 <- function(path_or_ncfile, variable,
                        coord_lon, coord_lat, nombres_sitios) {

  sub_dir_name <- if (variable == "pp") "pr"
                  else if (variable %in% c("t", "tmin", "tmax")) "txn"
                  else stop("Variable no soportada en v2.5: ", variable, call. = FALSE)

  full_path <- file.path(path_or_ncfile, sub_dir_name)
  if (!dir.exists(full_path)) {
    stop("Directorio de datos no encontrado: ", full_path, call. = FALSE)
  }

  nc_files <- sort(list.files(full_path, pattern = "\\.nc$", full.names = TRUE))
  if (length(nc_files) == 0) {
    stop("No se encontraron archivos .nc en: ", full_path, call. = FALSE)
  }

  message("Calculando índices de coordenadas...")
  first_nc <- ncdf4::nc_open(nc_files[1])
  data_lon <- ncdf4::ncvar_get(first_nc, "lon")
  data_lat <- ncdf4::ncvar_get(first_nc, "lat")
  ncdf4::nc_close(first_nc)

  indices_lon <- vapply(coord_lon, function(lon) which.min(abs(data_lon - lon)),
                        integer(1))
  indices_lat <- vapply(coord_lat, function(lat) which.min(abs(data_lat - lat)),
                        integer(1))

  message(sprintf("Procesando %d archivos para la variable '%s'...",
                  length(nc_files), variable))

  results_list <- lapply(nc_files, function(file) {
    nc <- ncdf4::nc_open(file)
    on.exit(ncdf4::nc_close(nc), add = TRUE)

    nc_var_names <- switch(
      variable,
      "t"  = c("tmin", "tmax"),
      "pp" = "pr",
      variable
    )

    monthly_data_list <- lapply(seq_along(coord_lon), function(i) {
      start_coords <- c(indices_lon[i], indices_lat[i], 1)
      count_coords <- c(1, 1, -1)
      if (length(nc_var_names) > 1) {
        d_tmin <- ncdf4::ncvar_get(nc, nc_var_names[1],
                                   start = start_coords, count = count_coords)
        d_tmax <- ncdf4::ncvar_get(nc, nc_var_names[2],
                                   start = start_coords, count = count_coords)
        (d_tmin + d_tmax) / 2
      } else {
        ncdf4::ncvar_get(nc, nc_var_names,
                         start = start_coords, count = count_coords)
      }
    })
    monthly_data_matrix <- do.call(cbind, monthly_data_list)

    time_vals         <- ncdf4::ncvar_get(nc, "time")
    time_units_string <- ncdf4::ncatt_get(nc, "time", "units")$value
    base_date         <- as.Date(sub("days since ", "", time_units_string))
    dates             <- base_date + time_vals
    list(dates = dates, data = monthly_data_matrix)
  })

  message("Combinando resultados...")
  all_dates <- do.call(c, lapply(results_list, `[[`, "dates"))
  all_data  <- do.call(rbind, lapply(results_list, `[[`, "data"))

  data_sitios <- as.data.frame(all_data)
  colnames(data_sitios) <- nombres_sitios
  rownames(data_sitios) <- as.character(all_dates)
  data_sitios
}


# --- Helper interno: reordenar a matriz anual yrs + ene..dic ------------------
.cr2met_to_monthly_matrix <- function(data_sitios, sitio_actual, variable) {
  datos_un_sitio <- data_sitios[, sitio_actual, drop = FALSE]
  data_long <- datos_un_sitio |>
    tibble::rownames_to_column(var = "fecha") |>
    dplyr::mutate(
      fecha = as.Date(.data$fecha),
      agno  = lubridate::year(.data$fecha),
      mes   = lubridate::month(.data$fecha)
    )

  is_daily <- if (nrow(data_long) > 1) {
    as.numeric(data_long$fecha[2] - data_long$fecha[1]) == 1
  } else {
    FALSE
  }

  if (is_daily) {
    agg_fun <- if (variable == "pp") sum else mean
    data_to_pivot <- data_long |>
      dplyr::group_by(.data$agno, .data$mes) |>
      dplyr::summarise(
        "{sitio_actual}" := agg_fun(.data[[sitio_actual]], na.rm = TRUE),
        .groups = "drop"
      )
  } else {
    data_to_pivot <- data_long |>
      dplyr::select("agno", "mes", !!rlang::sym(sitio_actual))
  }

  data_wide <- data_to_pivot |>
    tidyr::pivot_wider(names_from = "mes",
                       values_from = !!rlang::sym(sitio_actual))

  data_renamed <- data_wide |>
    dplyr::rename(
      yrs = dplyr::any_of("agno"),
      ene = dplyr::any_of("1"),  feb = dplyr::any_of("2"),
      mar = dplyr::any_of("3"),  abr = dplyr::any_of("4"),
      may = dplyr::any_of("5"),  jun = dplyr::any_of("6"),
      jul = dplyr::any_of("7"),  ago = dplyr::any_of("8"),
      sep = dplyr::any_of("9"),  oct = dplyr::any_of("10"),
      nov = dplyr::any_of("11"), dic = dplyr::any_of("12")
    )

  nombres_meses_ordenados <- c("yrs", "ene", "feb", "mar", "abr",
                               "may", "jun", "jul", "ago",
                               "sep", "oct", "nov", "dic")

  for (col_name in nombres_meses_ordenados) {
    if (!col_name %in% names(data_renamed)) data_renamed[[col_name]] <- NA
  }
  data_renamed[, intersect(nombres_meses_ordenados, names(data_renamed))]
}
