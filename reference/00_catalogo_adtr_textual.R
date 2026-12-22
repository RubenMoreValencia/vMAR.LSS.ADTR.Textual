#' Catalogo de la arquitectura ADTR textual
#'
#' Devuelve una descripcion estructurada de la libreria, su proposito,
#' dependencias, flujo conceptual y funciones principales.
#'
#' @return Lista con metadatos de la arquitectura ADTR textual.
#' @export
#'
#' @examples
#' catalogo_adtr_textual_ds()
catalogo_adtr_textual_ds <- function() {
  list(
    paquete = "ADTRTextual.DSNeuralRNAS",
    version = "0.1.9",
    arquitectura = "ADTR Textual DSNeuralRNAS",
    proposito = paste(
      "Convertir relaciones UDT-MT en puntos referenciales,",
      "matriz transformacional, trayectoria ADTR, regimen textual,",
      "metricas y lectura trazable."
    ),
    dependencias = c(
      "Lexico.DSNeuralRNAS",
      "PLN.DSNeuralRNAS",
      "UDTMT.DSNeuralRNAS"
    ),
    flujo = c(
      "texto",
      "lexico",
      "pln",
      "udtmt",
      "relaciones_semanticas",
      "puntos_referenciales",
      "matriz_transformacional",
      "trayectoria_adtr",
      "regimen_textual",
      "lectura_adtr"
    ),
    prefijo = "*_adtr_textual_ds",
    funciones_principales = c(
      "verificar_adtr_textual_ds",
      "extraer_relaciones_udtmt_adtr_textual_ds",
      "construir_puntos_referenciales_textuales_ds",
      "construir_matriz_transformacional_textual_ds",
      "construir_trayectoria_adtr_textual_ds",
      "identificar_regimen_textual_adtr_ds",
      "calcular_metricas_adtr_textual_ds",
      "construir_adtr_textual_ds",
      "resumir_adtr_textual_ds",
      "trazar_adtr_textual_ds",
      "construir_semantica_pregunta_adtr_textual_ds",
      "construir_semantica_fuente_adtr_textual_ds",
      "construir_semantica_respuesta_adtr_textual_ds",
      "comparar_pregunta_respuesta_adtr_textual_ds",
      "analizar_fuente_respuesta_adtr_textual_ds",
      "clasificar_suficiencia_respuesta_adtr_textual_ds",
      "comparar_niveles_respuestas_adtr_textual_ds",
      "recomendar_mejora_respuesta_adtr_textual_ds",
      "construir_respuesta_mejorada_adtr_textual_ds",
      "filtrar_relaciones_por_intencion_adtr_textual_ds",
      "analizar_fuente_textual_adtr_ds"
    )
  )
}

# Actualizacion dinamica de catalogo v0.1.9: se agregan funciones de fuente textual
# conservando compatibilidad con versiones previas.
