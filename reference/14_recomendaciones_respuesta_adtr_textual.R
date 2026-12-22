#' Recomendar mejoras para una respuesta ADTR textual
#'
#' Evalua una respuesta frente a una pregunta y genera recomendaciones de mejora
#' semantica. La funcion identifica focos no cubiertos, operadores esperados no
#' cubiertos y fases ADTR ausentes. Sirve para orientar una respuesta incompleta,
#' parcial o suficiente hacia una respuesta mas amplia, trazable y coherente con
#' la consulta. La recomendacion no incorpora reglas nuevas por si misma; solo
#' describe brechas y sugerencias de ampliacion.
#'
#' @param pregunta Texto de pregunta u objeto `pregunta_adtr_textual_ds`.
#' @param respuesta Respuesta como texto, matriz relacional u objeto ADTR textual.
#' @param diccionarios Diccionarios PLN/UDTMT opcionales si la respuesta es texto.
#' @param fases_objetivo Fases ADTR deseadas para una respuesta amplia. Por
#' defecto usa problematizacion, degradacion, activacion_correctiva,
#' transformacion_operativa, mejora, validacion y estabilizacion.
#' @return Lista con diagnostico, brechas y recomendaciones.
#' @export
#'
#' @examples
#' rel <- data.frame(
#'   origen = c("evidencia", "transformacion"),
#'   relacion = c("confirma", "modula"),
#'   destino = c("transformacion", "estable"),
#'   stringsAsFactors = FALSE
#' )
#' recomendar_mejora_respuesta_adtr_textual_ds(
#'   "Que evidencia confirma la transformacion estable?",
#'   rel
#' )
recomendar_mejora_respuesta_adtr_textual_ds <- function(pregunta,
                                                        respuesta,
                                                        diccionarios = NULL,
                                                        fases_objetivo = c(
                                                          "problematizacion",
                                                          "degradacion",
                                                          "activacion_correctiva",
                                                          "transformacion_operativa",
                                                          "mejora",
                                                          "validacion",
                                                          "estabilizacion"
                                                        )) {
  suf <- clasificar_suficiencia_respuesta_adtr_textual_ds(
    pregunta = pregunta,
    respuesta = respuesta,
    diccionarios = diccionarios
  )

  comp <- suf$comparacion
  pregunta_adtr <- suf$pregunta
  respuesta_adtr <- suf$respuesta_adtr
  mt <- respuesta_adtr$matriz_transformacional

  focos_pregunta <- .adtr_textual_norm(pregunta_adtr$focos_referenciales)
  focos_pregunta <- unique(focos_pregunta[nzchar(focos_pregunta)])
  focos_cubiertos <- .adtr_textual_norm(comp$focos_cubiertos)
  focos_cubiertos <- unique(focos_cubiertos[nzchar(focos_cubiertos)])
  focos_faltantes <- setdiff(focos_pregunta, focos_cubiertos)

  operadores_esperados <- .adtr_textual_norm(pregunta_adtr$operadores_esperados)
  operadores_esperados <- unique(operadores_esperados[nzchar(operadores_esperados)])
  operadores_cubiertos <- .adtr_textual_norm(comp$operadores_cubiertos)
  operadores_cubiertos <- unique(operadores_cubiertos[nzchar(operadores_cubiertos)])
  operadores_faltantes <- setdiff(operadores_esperados, operadores_cubiertos)

  fases_presentes <- character()
  if (is.data.frame(mt) && nrow(mt) && "fase_adtr" %in% names(mt)) {
    fases_presentes <- unique(.adtr_textual_norm(mt$fase_adtr))
    fases_presentes <- fases_presentes[nzchar(fases_presentes)]
  }
  fases_objetivo <- unique(.adtr_textual_norm(fases_objetivo))
  fases_objetivo <- fases_objetivo[nzchar(fases_objetivo)]
  fases_faltantes <- setdiff(fases_objetivo, fases_presentes)

  sugerencias <- character()

  if (length(focos_faltantes)) {
    sugerencias <- c(
      sugerencias,
      paste0(
        "Incorporar los focos referenciales no cubiertos: ",
        paste(focos_faltantes, collapse = ", "),
        "."
      )
    )
  }

  if (length(operadores_faltantes)) {
    sugerencias <- c(
      sugerencias,
      paste0(
        "Agregar relaciones con operadores pertinentes para la intencion ",
        pregunta_adtr$intencion,
        ": ", paste(operadores_faltantes, collapse = ", "),
        "."
      )
    )
  }

  if (length(fases_faltantes)) {
    sugerencias <- c(
      sugerencias,
      paste0(
        "Ampliar la trayectoria ADTR incorporando fases ausentes: ",
        paste(fases_faltantes, collapse = ", "),
        "."
      )
    )
  }

  if (isFALSE(suf$tiene_validacion)) {
    sugerencias <- c(
      sugerencias,
      "Incluir una relacion de validacion, por ejemplo evidencia --confirma--> transformacion."
    )
  }

  if (isFALSE(suf$tiene_estabilizacion)) {
    sugerencias <- c(
      sugerencias,
      "Incluir una relacion de estabilizacion o modulacion final, por ejemplo transformacion --modula--> estable."
    )
  }

  if (!length(sugerencias)) {
    sugerencias <- "La respuesta cubre la consulta y presenta desarrollo ADTR suficiente; no se identifican brechas principales."
  }

  prioridad <- if (suf$nivel_respuesta == "incompleta") {
    "alta"
  } else if (suf$nivel_respuesta %in% c("parcial", "suficiente") && suf$indice_desarrollo_adtr < 0.70) {
    "media"
  } else {
    "baja"
  }

  lectura <- paste0(
    "La respuesta fue clasificada como ", suf$nivel_respuesta,
    ". Su coherencia con la pregunta es ", round(comp$indice_coherencia, 3),
    " y su desarrollo ADTR es ", round(suf$indice_desarrollo_adtr, 3),
    ". La prioridad de mejora es ", prioridad, ". "
  )
  if (suf$nivel_respuesta == "suficiente" && suf$indice_desarrollo_adtr < 0.70) {
    lectura <- paste0(
      lectura,
      "La respuesta cubre la consulta central, pero puede ampliarse con fases previas o complementarias de la trayectoria."
    )
  } else if (suf$nivel_respuesta == "incompleta") {
    lectura <- paste0(
      lectura,
      "La respuesta necesita cubrir primero los focos centrales de la pregunta."
    )
  } else if (suf$nivel_respuesta == "amplia") {
    lectura <- paste0(
      lectura,
      "La respuesta ya desarrolla una trayectoria amplia; solo requiere ajustes finos si la fuente lo demanda."
    )
  } else {
    lectura <- paste0(
      lectura,
      "La respuesta requiere completar evidencia, operadores o fases ADTR."
    )
  }

  out <- list(
    arquitectura = "ADTRTextual DSNeuralRNAS",
    tipo = "recomendacion_mejora_respuesta_adtr_textual",
    pregunta = pregunta_adtr,
    suficiencia = suf,
    nivel_respuesta = suf$nivel_respuesta,
    indice_coherencia = comp$indice_coherencia,
    indice_desarrollo_adtr = suf$indice_desarrollo_adtr,
    indice_suficiencia_adtr = suf$indice_suficiencia_adtr,
    prioridad_mejora = prioridad,
    focos_faltantes = focos_faltantes,
    operadores_faltantes = operadores_faltantes,
    fases_presentes = fases_presentes,
    fases_faltantes = fases_faltantes,
    tiene_validacion = suf$tiene_validacion,
    tiene_estabilizacion = suf$tiene_estabilizacion,
    sugerencias = sugerencias,
    lectura = lectura
  )
  class(out) <- c("recomendacion_mejora_respuesta_adtr_textual_ds", class(out))
  out
}
