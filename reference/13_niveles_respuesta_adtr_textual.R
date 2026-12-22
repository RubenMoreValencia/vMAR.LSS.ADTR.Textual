#' Clasificar suficiencia de una respuesta ADTR textual
#'
#' Evalua una respuesta frente a una pregunta y clasifica su nivel como
#' `incompleta`, `parcial`, `suficiente` o `amplia`. La clasificacion no se
#' basa solo en coincidencia de palabras: combina cobertura de focos,
#' cobertura de operadores, numero de transformaciones y diversidad de fases
#' ADTR. Esta funcion permite comparar respuestas breves, suficientes y
#' desarrolladas frente a una misma consulta.
#'
#' @param pregunta Texto de pregunta u objeto `pregunta_adtr_textual_ds`.
#' @param respuesta Respuesta como texto, matriz relacional u objeto ADTR textual.
#' @param diccionarios Diccionarios PLN/UDTMT opcionales si la respuesta es texto.
#' @return Lista con comparacion, nivel, metricas y lectura.
#' @export
#'
#' @examples
#' rel <- data.frame(
#'   origen = c("evidencia", "transformacion"),
#'   relacion = c("confirma", "modula"),
#'   destino = c("transformacion", "estable"),
#'   stringsAsFactors = FALSE
#' )
#' clasificar_suficiencia_respuesta_adtr_textual_ds(
#'   "Que evidencia confirma la transformacion estable?",
#'   rel
#' )
clasificar_suficiencia_respuesta_adtr_textual_ds <- function(pregunta,
                                                             respuesta,
                                                             diccionarios = NULL) {
  if (is.character(pregunta)) {
    pregunta_adtr <- construir_semantica_pregunta_adtr_textual_ds(pregunta)
  } else {
    pregunta_adtr <- pregunta
  }

  respuesta_adtr <- construir_semantica_respuesta_adtr_textual_ds(
    respuesta,
    pregunta = if (is.character(pregunta)) pregunta else pregunta_adtr$pregunta,
    diccionarios = diccionarios
  )

  comp <- comparar_pregunta_respuesta_adtr_textual_ds(pregunta_adtr, respuesta_adtr)
  mt <- respuesta_adtr$matriz_transformacional

  n_transformaciones <- if (is.data.frame(mt)) nrow(mt) else 0L
  fases <- if (is.data.frame(mt) && "fase_adtr" %in% names(mt)) unique(mt$fase_adtr) else character()
  fases <- fases[!is.na(fases) & nzchar(fases)]
  n_fases <- length(fases)

  tiene_validacion <- if (is.data.frame(mt) && nrow(mt)) {
    any(.adtr_textual_norm(c(mt$operador, mt$tipo_transformacion_adtr, mt$fase_adtr)) %in%
          c("confirma", "valida", "validacion"), na.rm = TRUE)
  } else {
    FALSE
  }

  tiene_estabilizacion <- if (is.data.frame(mt) && nrow(mt)) {
    any(.adtr_textual_norm(c(mt$destino, mt$tipo_transformacion_adtr, mt$fase_adtr)) %in%
          c("estable", "estabilizacion", "transformacion_estabilizada"), na.rm = TRUE)
  } else {
    FALSE
  }

  indice_desarrollo_adtr <- min(
    1,
    (min(n_transformaciones, 8L) / 8) * 0.45 +
      (min(n_fases, 6L) / 6) * 0.35 +
      ifelse(tiene_validacion, 0.10, 0) +
      ifelse(tiene_estabilizacion, 0.10, 0)
  )

  indice_suficiencia_adtr <- round(
    0.60 * comp$indice_coherencia + 0.40 * indice_desarrollo_adtr,
    3
  )

  nivel <- if (comp$cobertura_focos < 0.50 || comp$indice_coherencia < 0.40) {
    "incompleta"
  } else if (comp$cobertura_focos < 0.90) {
    "parcial"
  } else if (n_transformaciones >= 5L && n_fases >= 4L && tiene_validacion &&
             indice_desarrollo_adtr >= 0.70) {
    "amplia"
  } else if (comp$cobertura_focos >= 0.90 &&
             (comp$cobertura_operadores >= 0.30 || tiene_validacion || tiene_estabilizacion)) {
    "suficiente"
  } else {
    "parcial"
  }

  lectura_nivel <- switch(
    nivel,
    incompleta = "La respuesta es incompleta: no cubre los focos centrales de la pregunta.",
    parcial = "La respuesta es parcial: cubre algunos elementos, pero requiere mayor evidencia o desarrollo transformacional.",
    suficiente = "La respuesta es suficiente: cubre los focos centrales y sostiene una relacion ADTR pertinente para la consulta.",
    amplia = "La respuesta es amplia: ademas de cubrir la consulta, desarrolla una trayectoria ADTR con varias fases transformacionales.",
    "La respuesta requiere revision semantica adicional."
  )

  lectura <- paste0(
    lectura_nivel,
    " Coherencia interna: ", round(comp$indice_coherencia, 3),
    "; cobertura de focos: ", round(comp$cobertura_focos, 3),
    "; cobertura de operadores: ", round(comp$cobertura_operadores, 3),
    "; transformaciones: ", n_transformaciones,
    "; fases ADTR: ", n_fases,
    "; indice de desarrollo ADTR: ", round(indice_desarrollo_adtr, 3),
    "; indice de suficiencia ADTR: ", indice_suficiencia_adtr, "."
  )

  out <- list(
    arquitectura = "ADTRTextual DSNeuralRNAS",
    tipo = "clasificacion_suficiencia_respuesta_adtr_textual",
    pregunta = pregunta_adtr,
    respuesta_adtr = respuesta_adtr,
    comparacion = comp,
    nivel_respuesta = nivel,
    n_transformaciones = n_transformaciones,
    n_fases = n_fases,
    fases = fases,
    tiene_validacion = tiene_validacion,
    tiene_estabilizacion = tiene_estabilizacion,
    indice_desarrollo_adtr = indice_desarrollo_adtr,
    indice_suficiencia_adtr = indice_suficiencia_adtr,
    lectura = lectura
  )
  class(out) <- c("suficiencia_respuesta_adtr_textual_ds", class(out))
  out
}

#' Comparar niveles de varias respuestas ADTR textuales
#'
#' Compara un conjunto de respuestas candidatas frente a una misma pregunta.
#' Devuelve una tabla resumen con el nivel asignado a cada respuesta, su
#' coherencia, cobertura de focos, cobertura de operadores y numero de fases.
#'
#' @param pregunta Texto de pregunta u objeto `pregunta_adtr_textual_ds`.
#' @param respuestas Lista de respuestas. Cada respuesta puede ser texto, matriz
#' relacional u objeto ADTR textual.
#' @param diccionarios Diccionarios PLN/UDTMT opcionales.
#' @return Lista con resultados completos y tabla resumen.
#' @export
comparar_niveles_respuestas_adtr_textual_ds <- function(pregunta,
                                                        respuestas,
                                                        diccionarios = NULL) {
  if (!is.list(respuestas)) {
    stop("respuestas debe ser una lista de respuestas candidatas.", call. = FALSE)
  }
  nombres <- names(respuestas)
  if (is.null(nombres) || any(!nzchar(nombres))) {
    nombres <- paste0("respuesta_", seq_along(respuestas))
  }

  resultados <- lapply(
    seq_along(respuestas),
    function(i) clasificar_suficiencia_respuesta_adtr_textual_ds(
      pregunta = pregunta,
      respuesta = respuestas[[i]],
      diccionarios = diccionarios
    )
  )
  names(resultados) <- nombres

  resumen <- do.call(
    rbind,
    lapply(seq_along(resultados), function(i) {
      x <- resultados[[i]]
      data.frame(
        respuesta = nombres[[i]],
        nivel_respuesta = x$nivel_respuesta,
        indice_coherencia = x$comparacion$indice_coherencia,
        coherencia = x$comparacion$coherencia,
        cobertura_focos = x$comparacion$cobertura_focos,
        cobertura_operadores = x$comparacion$cobertura_operadores,
        n_transformaciones = x$n_transformaciones,
        n_fases = x$n_fases,
        indice_desarrollo_adtr = x$indice_desarrollo_adtr,
        indice_suficiencia_adtr = x$indice_suficiencia_adtr,
        tiene_validacion = x$tiene_validacion,
        tiene_estabilizacion = x$tiene_estabilizacion,
        stringsAsFactors = FALSE
      )
    })
  )
  rownames(resumen) <- NULL

  mejor_desarrollo <- resumen$respuesta[which.max(resumen$indice_desarrollo_adtr)]
  mejor_suficiencia <- resumen$respuesta[which.max(resumen$indice_suficiencia_adtr)]

  lectura <- paste0(
    "Se compararon ", length(resultados),
    " respuestas frente a la misma pregunta ADTR. Niveles observados: ",
    paste(unique(resumen$nivel_respuesta), collapse = ", "),
    ". La respuesta con mayor desarrollo ADTR es: ", mejor_desarrollo,
    ". La respuesta con mayor suficiencia integral es: ", mejor_suficiencia,
    ". La coherencia mide ajuste a la pregunta; el desarrollo ADTR mide amplitud de trayectoria."
  )

  out <- list(
    arquitectura = "ADTRTextual DSNeuralRNAS",
    tipo = "comparacion_niveles_respuestas_adtr_textual",
    pregunta = if (is.character(pregunta)) construir_semantica_pregunta_adtr_textual_ds(pregunta) else pregunta,
    resultados = resultados,
    resumen = resumen,
    mejor_desarrollo = mejor_desarrollo,
    mejor_suficiencia = mejor_suficiencia,
    lectura = lectura
  )
  class(out) <- c("comparacion_niveles_respuestas_adtr_textual_ds", class(out))
  out
}
