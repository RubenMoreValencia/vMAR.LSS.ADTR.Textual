#' Resumir objeto ADTR textual
#'
#' Devuelve una sintesis legible de un objeto `adtr_textual_ds`.
#'
#' @param adtr Objeto construido por `construir_adtr_textual_ds()`.
#' @return Lista resumen.
#' @export
#'
#' @examples
#' rel <- data.frame(origen = "evidencia", relacion = "confirma", destino = "transformacion")
#' adtr <- construir_adtr_textual_ds(rel)
#' resumir_adtr_textual_ds(adtr)
resumir_adtr_textual_ds <- function(adtr) {
  if (!inherits(adtr, "adtr_textual_ds") && !is.list(adtr)) {
    stop("El objeto no parece ser un ADTR textual valido.", call. = FALSE)
  }
  list(
    arquitectura = adtr$arquitectura,
    intencion = adtr$intencion,
    n_relaciones_udtmt = nrow(adtr$relaciones_udtmt),
    n_puntos_referenciales = nrow(adtr$puntos_referenciales),
    n_transformaciones = nrow(adtr$matriz_transformacional),
    regimen_dominante = adtr$regimen_dominante,
    lectura_adtr = adtr$lectura_adtr,
    metricas = adtr$metricas_adtr
  )
}

#' Trazar ADTR textual
#'
#' Devuelve una tabla de trazabilidad origen-operador-destino-evidencia.
#'
#' @param adtr Objeto construido por `construir_adtr_textual_ds()`.
#' @return Data frame de trazabilidad.
#' @export
#'
#' @examples
#' rel <- data.frame(origen = "evidencia", relacion = "confirma", destino = "transformacion")
#' adtr <- construir_adtr_textual_ds(rel)
#' trazar_adtr_textual_ds(adtr)
trazar_adtr_textual_ds <- function(adtr) {
  if (is.null(adtr$trazabilidad)) return(data.frame())
  adtr$trazabilidad
}
