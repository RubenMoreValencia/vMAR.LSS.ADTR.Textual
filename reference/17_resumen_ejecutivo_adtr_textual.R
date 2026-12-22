#' Formatear relacion ADTR para lectura ejecutiva
#'
#' Funcion interna que resume una relacion como origen --relacion--> destino.
#'
#' @param rel Data frame relacional.
#' @param max_n Numero maximo de relaciones a incluir.
#' @return Vector de texto.
.adtr_textual_formatear_relaciones_ejecutivas <- function(rel, max_n = 10L) {
  if (!is.data.frame(rel) || !nrow(rel)) return(character())
  n <- min(nrow(rel), max_n)
  origen <- .adtr_textual_chr(.adtr_textual_col(rel, "origen", ""))[seq_len(n)]
  relacion <- .adtr_textual_chr(.adtr_textual_col(rel, "relacion", .adtr_textual_col(rel, "operador", "")))[seq_len(n)]
  destino <- .adtr_textual_chr(.adtr_textual_col(rel, "destino", ""))[seq_len(n)]
  out <- paste0(origen, " --", relacion, "--> ", destino)
  out[nzchar(gsub("[- >]", "", out))]
}

#' Resumir analisis de fuente textual ADTR
#'
#' Construye una salida ejecutiva desde un objeto producido por
#' `analizar_fuente_textual_adtr_ds()`. Su proposito es presentar, en una
#' sola estructura, la pregunta, la intencion ADTR, el regimen de la fuente,
#' las relaciones nucleares, las relaciones complementarias, la pertinencia de
#' la fuente focalizada, el nivel de respuesta, la respuesta mejorada y una
#' lectura interpretativa final.
#'
#' Esta funcion no reemplaza el analisis completo. Lo resume para reportes,
#' clases, libros, validacion de ejemplos o futuras aplicaciones Shiny donde se
#' necesite una lectura directa y trazable.
#'
#' @param analisis Objeto de clase `analisis_fuente_textual_adtr_ds`, producido
#'   por `analizar_fuente_textual_adtr_ds()`.
#' @param incluir_respuesta_mejorada Logico. Si es `TRUE`, agrega la respuesta
#'   mejorada al resumen textual.
#' @param max_relaciones Numero maximo de relaciones nucleares o
#'   complementarias a mostrar en la tabla ejecutiva.
#' @return Lista de clase `resumen_analisis_fuente_textual_adtr_ds` con tabla,
#'   lectura, relaciones nucleares, complementarias y respuesta mejorada.
#' @export
#'
#' @examples
#' rel <- data.frame(
#'   origen = c("evidencia", "transformacion"),
#'   relacion = c("confirma", "modula"),
#'   destino = c("transformacion", "estable"),
#'   stringsAsFactors = FALSE
#' )
#' adtr <- construir_adtr_textual_ds(rel)
#' analisis <- list(
#'   pregunta = construir_semantica_pregunta_adtr_textual_ds(
#'     "Que evidencia confirma la transformacion estable?"
#'   ),
#'   fuente_adtr = adtr,
#'   relaciones_nucleares = rel,
#'   relaciones_complementarias = rel[0, ],
#'   comparacion_fuente_focalizada = list(pertinencia = "alta", indice_pertinencia = 1),
#'   suficiencia_respuesta = list(nivel_respuesta = "suficiente", indice_suficiencia_adtr = 0.8),
#'   respuesta_mejorada = list(respuesta_mejorada = "La evidencia confirma la transformacion estable."),
#'   lectura = "Analisis ADTR de ejemplo."
#' )
#' class(analisis) <- c("analisis_fuente_textual_adtr_ds", class(analisis))
#' resumir_analisis_fuente_textual_adtr_ds(analisis)
resumir_analisis_fuente_textual_adtr_ds <- function(analisis,
                                                    incluir_respuesta_mejorada = TRUE,
                                                    max_relaciones = 8L) {
  if (!inherits(analisis, "analisis_fuente_textual_adtr_ds") && !is.list(analisis)) {
    stop("El objeto de entrada debe ser un analisis de fuente textual ADTR.", call. = FALSE)
  }

  pregunta_obj <- analisis$pregunta
  pregunta_txt <- if (is.list(pregunta_obj) && !is.null(pregunta_obj$pregunta)) {
    .adtr_textual_chr(pregunta_obj$pregunta)[1]
  } else {
    NA_character_
  }
  intencion <- if (is.list(pregunta_obj) && !is.null(pregunta_obj$intencion)) {
    .adtr_textual_chr(pregunta_obj$intencion)[1]
  } else {
    NA_character_
  }

  regimen <- if (is.list(analisis$fuente_adtr) && !is.null(analisis$fuente_adtr$regimen_dominante)) {
    .adtr_textual_chr(analisis$fuente_adtr$regimen_dominante)[1]
  } else {
    NA_character_
  }

  nucleo <- if (is.data.frame(analisis$relaciones_nucleares)) analisis$relaciones_nucleares else .adtr_textual_df_vacio(c("origen", "relacion", "destino"))
  complemento <- if (is.data.frame(analisis$relaciones_complementarias)) analisis$relaciones_complementarias else .adtr_textual_df_vacio(c("origen", "relacion", "destino"))

  pertinencia <- if (is.list(analisis$comparacion_fuente_focalizada) && !is.null(analisis$comparacion_fuente_focalizada$pertinencia)) {
    .adtr_textual_chr(analisis$comparacion_fuente_focalizada$pertinencia)[1]
  } else {
    NA_character_
  }
  indice_pertinencia <- if (is.list(analisis$comparacion_fuente_focalizada) && !is.null(analisis$comparacion_fuente_focalizada$indice_pertinencia)) {
    suppressWarnings(as.numeric(analisis$comparacion_fuente_focalizada$indice_pertinencia))[1]
  } else {
    NA_real_
  }

  nivel_respuesta <- if (is.list(analisis$suficiencia_respuesta) && !is.null(analisis$suficiencia_respuesta$nivel_respuesta)) {
    .adtr_textual_chr(analisis$suficiencia_respuesta$nivel_respuesta)[1]
  } else {
    NA_character_
  }
  indice_suficiencia <- if (is.list(analisis$suficiencia_respuesta) && !is.null(analisis$suficiencia_respuesta$indice_suficiencia_adtr)) {
    suppressWarnings(as.numeric(analisis$suficiencia_respuesta$indice_suficiencia_adtr))[1]
  } else {
    NA_real_
  }

  respuesta_mejorada <- if (is.list(analisis$respuesta_mejorada) && !is.null(analisis$respuesta_mejorada$respuesta_mejorada)) {
    .adtr_textual_chr(analisis$respuesta_mejorada$respuesta_mejorada)[1]
  } else {
    NA_character_
  }

  rel_nucleo_txt <- .adtr_textual_formatear_relaciones_ejecutivas(nucleo, max_relaciones)
  rel_complemento_txt <- .adtr_textual_formatear_relaciones_ejecutivas(complemento, max_relaciones)

  tabla <- data.frame(
    componente = c(
      "pregunta", "intencion_adtr", "regimen_fuente", "pertinencia_fuente",
      "nivel_respuesta", "relaciones_nucleares", "relaciones_complementarias",
      "respuesta_mejorada"
    ),
    valor = c(
      pregunta_txt,
      intencion,
      regimen,
      paste0(pertinencia, if (!is.na(indice_pertinencia)) paste0(" (", round(indice_pertinencia, 3), ")") else ""),
      paste0(nivel_respuesta, if (!is.na(indice_suficiencia)) paste0(" (", round(indice_suficiencia, 3), ")") else ""),
      if (length(rel_nucleo_txt)) paste(rel_nucleo_txt, collapse = " | ") else "sin relaciones nucleares",
      if (length(rel_complemento_txt)) paste(rel_complemento_txt, collapse = " | ") else "sin relaciones complementarias",
      if (isTRUE(incluir_respuesta_mejorada)) respuesta_mejorada else "no incluida"
    ),
    stringsAsFactors = FALSE
  )

  lectura <- paste0(
    "Resumen ejecutivo ADTR: la pregunta se interpreta como ", intencion,
    ". La fuente presenta regimen ", regimen,
    ". Se identifican ", nrow(nucleo), " relaciones nucleares y ",
    nrow(complemento), " complementarias. La pertinencia de la fuente es ",
    pertinencia, " y el nivel de respuesta es ", nivel_respuesta, "."
  )
  if (isTRUE(incluir_respuesta_mejorada) && !is.na(respuesta_mejorada) && nzchar(respuesta_mejorada)) {
    lectura <- paste0(lectura, " La respuesta mejorada queda disponible para redaccion interpretativa o revision trazable.")
  }

  out <- list(
    arquitectura = "ADTRTextual DSNeuralRNAS",
    tipo = "resumen_analisis_fuente_textual_adtr",
    tabla = tabla,
    lectura = lectura,
    pregunta = pregunta_txt,
    intencion = intencion,
    regimen_fuente = regimen,
    pertinencia_fuente = pertinencia,
    indice_pertinencia = indice_pertinencia,
    nivel_respuesta = nivel_respuesta,
    indice_suficiencia_adtr = indice_suficiencia,
    relaciones_nucleares = nucleo,
    relaciones_complementarias = complemento,
    respuesta_mejorada = respuesta_mejorada
  )
  class(out) <- c("resumen_analisis_fuente_textual_adtr_ds", class(out))
  out
}
