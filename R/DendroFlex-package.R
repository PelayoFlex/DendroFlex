#' DendroFlex: Flexible Tools for Dendroclimatic Analysis
#'
#' Conjunto de funciones complementarias a [dplR][dplR::dplR-package] para el
#' análisis exploratorio de series dendrocronológicas, construcción y
#' visualización de cronologías, evaluación de la respuesta clima-crecimiento
#' (con `prewhitening` AR y bootstrap), análisis de sensibilidad temporal, y
#' extracción de variables climáticas desde productos grillados CR2MET
#' (versiones 2.0 y 2.5).
#'
#' @section Funciones principales:
#'
#' Exploración de series y cronologías:
#' * [series_crec_0()] — series alineadas desde la primera medición.
#' * [series_crec_acum()] — crecimiento acumulado por serie.
#' * [plot_crono()] — graficar cronologías estándar, residual o con IC bootstrap.
#'
#' Respuesta clima-crecimiento:
#' * [respo_clim()] — matriz de correlación clima-crecimiento con ventana
#'   móvil y `prewhitening` AR opcional.
#' * [respo_batch()] — corre `respo_clim()` sobre múltiples variables climáticas.
#' * [respo_sen_clim()] — análisis de sensibilidad por subperíodos.
#' * [critical_r()] — valor crítico de r de Pearson para un tamaño muestral.
#'
#' Visualización de correlaciones:
#' * [plot_respo_clim()] — heatmap meses x deltas.
#' * [plot_respo_bar()] — gráfico de barras por mes con un delta fijo.
#' * [plot_multi_respo()] — heatmap comparativo entre variables.
#' * [plot_respo_sen()] — heatmap comparativo entre períodos.
#' * [plot_respo_serie()] — cronología vs serie climática reconstruida de
#'   un par (mes, delta) elegido.
#'
#' Datos climáticos:
#' * [cr2met_ext()] — extracción y agregación mensual desde CR2MET.
#'
#' @keywords internal
"_PACKAGE"
