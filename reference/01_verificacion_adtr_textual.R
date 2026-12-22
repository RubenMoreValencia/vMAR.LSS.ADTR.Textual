#' Verificar dependencias de ADTR textual
#'
#' Comprueba si las dependencias requeridas para construir ADTR textual
#' estan disponibles en la sesion de R.
#'
#' @return Data frame con paquete y estado de disponibilidad.
#' @export
#'
#' @examples
#' verificar_adtr_textual_ds()
verificar_adtr_textual_ds <- function() {
  paquetes <- c("Lexico.DSNeuralRNAS", "PLN.DSNeuralRNAS", "UDTMT.DSNeuralRNAS")
  data.frame(
    paquete = paquetes,
    disponible = vapply(paquetes, requireNamespace, logical(1), quietly = TRUE),
    stringsAsFactors = FALSE
  )
}
