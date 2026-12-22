#' Construir trayectoria ADTR textual
#'
#' Ordena la matriz transformacional en una secuencia interpretativa ADTR.
#'
#' @param matriz_transformacional Data frame producido por
#'   `construir_matriz_transformacional_textual_ds()`.
#' @return Data frame de trayectoria ADTR.
#' @export
#'
#' @examples
#' mt <- data.frame(origen = "evidencia", operador = "confirma", destino = "transformacion",
#'   fase_adtr = "validacion", evidencia = "evidencia confirma transformacion")
#' construir_trayectoria_adtr_textual_ds(mt)
construir_trayectoria_adtr_textual_ds <- function(matriz_transformacional) {
  mt <- matriz_transformacional
  if (!is.data.frame(mt) || !nrow(mt)) {
    return(.adtr_textual_df_vacio(c("paso", "fase_adtr", "origen", "operador", "destino", "lectura", "evidencia")))
  }
  po <- suppressWarnings(as.numeric(.adtr_textual_col(mt, "posicion_origen", NA_real_)))
  pr <- suppressWarnings(as.numeric(.adtr_textual_col(mt, "posicion_relacion", NA_real_)))
  po[is.na(po)] <- Inf
  pr[is.na(pr)] <- Inf
  mt <- mt[order(po, pr), , drop = FALSE]
  mt$paso <- seq_len(nrow(mt))
  mt$lectura <- paste0(
    "En fase ", mt$fase_adtr, ", ", mt$origen,
    " ", mt$operador, " ", mt$destino, "."
  )
  mt[, c("paso", "fase_adtr", "origen", "operador", "destino", "lectura", "evidencia"), drop = FALSE]
}
