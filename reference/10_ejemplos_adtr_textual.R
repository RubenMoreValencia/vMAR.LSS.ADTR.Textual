#' Ejecutar ejemplos ADTR textual
#'
#' Ejecuta ejemplos reproducibles usando relaciones ya construidas. No requiere
#' crear un objeto UDT-MT para validar la capa ADTR textual.
#'
#' @return Lista de objetos ADTR textuales.
#' @export
#'
#' @examples
#' ejemplos <- ejecutar_ejemplos_adtr_textual_ds()
#' length(ejemplos)
ejecutar_ejemplos_adtr_textual_ds <- function() {
  rel1 <- data.frame(
    origen = c("evidencia", "transformacion"),
    relacion = c("confirma", "modula"),
    destino = c("transformacion", "estable"),
    tipo_relacion = c("sostiene", "modula"),
    evidencia = c("evidencia confirma transformacion", "transformacion modula estable"),
    posicion_origen = c(2, 5),
    posicion_relacion = c(3, 6),
    posicion_destino = c(5, 6),
    confianza = c("media", "media"),
    stringsAsFactors = FALSE
  )

  rel2 <- data.frame(
    origen = c("perdida", "control", "revision", "estrategia", "ajuste", "ajuste", "evidencia", "transformacion"),
    relacion = c("aumenta", "falla", "activa", "modula", "reduce", "mejora", "confirma", "modula"),
    destino = c("control", "estado_falla", "estrategia", "nueva", "error", "trayectoria", "transformacion", "estable"),
    tipo_relacion = c("causa_apoya", "relacion_semantica", "activa", "modula", "transforma", "sostiene", "sostiene", "modula"),
    evidencia = c(
      "perdida aumenta porque el control",
      "control falla estado_falla",
      "revision activa una nueva estrategia",
      "estrategia modula nueva",
      "ajuste reduce el error",
      "ajuste mejora la trayectoria",
      "evidencia confirma transformacion",
      "transformacion modula estable"
    ),
    posicion_origen = c(2, 6, 11, 15, 17, 17, 26, 29),
    posicion_relacion = c(3, 7, 12, 14, 18, 22, 27, 30),
    posicion_destino = c(6, NA, 15, 14, 20, 24, 29, 30),
    confianza = rep("media", 8),
    stringsAsFactors = FALSE
  )

  list(
    minimo_validacion = construir_adtr_textual_ds(rel1),
    texto_integrado = construir_adtr_textual_ds(rel2)
  )
}
