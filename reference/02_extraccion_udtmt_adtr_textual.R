#' Extraer relaciones UDT-MT para ADTR textual
#'
#' Extrae y valida una matriz relacional desde un objeto producido por
#' `UDTMT.DSNeuralRNAS::crear_udtmt_ds()` o desde un data frame de relaciones.
#'
#' @param u Objeto UDT-MT o data frame con columnas de relaciones.
#' @return Data frame con relaciones ordenadas y columnas minimas.
#' @export
#'
#' @examples
#' rel <- data.frame(
#'   origen = "evidencia",
#'   relacion = "confirma",
#'   destino = "transformacion",
#'   tipo_relacion = "sostiene",
#'   evidencia = "evidencia confirma transformacion",
#'   stringsAsFactors = FALSE
#' )
#' extraer_relaciones_udtmt_adtr_textual_ds(rel)
extraer_relaciones_udtmt_adtr_textual_ds <- function(u) {
  if (is.data.frame(u)) {
    rel <- u
  } else {
    if (!requireNamespace("UDTMT.DSNeuralRNAS", quietly = TRUE)) {
      stop("Se requiere UDTMT.DSNeuralRNAS para extraer relaciones desde un objeto UDT-MT.", call. = FALSE)
    }
    resumen <- UDTMT.DSNeuralRNAS::resumir_relaciones_udtmt_ds(u)
    rel <- resumen$relaciones
  }

  if (!is.data.frame(rel)) {
    stop("No se encontro una matriz de relaciones valida.", call. = FALSE)
  }

  minimas <- c("origen", "relacion", "destino")
  faltantes <- setdiff(minimas, names(rel))
  if (length(faltantes)) {
    stop("Faltan columnas minimas en relaciones: ", paste(faltantes, collapse = ", "), call. = FALSE)
  }

  rel$origen <- .adtr_textual_chr(rel$origen)
  rel$relacion <- .adtr_textual_chr(rel$relacion)
  rel$destino <- .adtr_textual_chr(rel$destino)

  rel <- rel[nzchar(rel$origen) & nzchar(rel$relacion) & nzchar(rel$destino), , drop = FALSE]

  if (!"id_relacion" %in% names(rel)) {
    rel$id_relacion <- paste0("R", seq_len(nrow(rel)))
  }
  if (!"tipo_relacion" %in% names(rel)) rel$tipo_relacion <- "relacion_semantica"
  if (!"evidencia" %in% names(rel)) rel$evidencia <- paste(rel$origen, rel$relacion, rel$destino)
  if (!"confianza" %in% names(rel)) rel$confianza <- "media"
  if (!"posicion_origen" %in% names(rel)) rel$posicion_origen <- seq_len(nrow(rel))
  if (!"posicion_relacion" %in% names(rel)) rel$posicion_relacion <- seq_len(nrow(rel))
  if (!"posicion_destino" %in% names(rel)) rel$posicion_destino <- seq_len(nrow(rel))

  .adtr_textual_ordenar_relaciones(rel)
}
