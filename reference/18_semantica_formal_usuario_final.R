#' Analizar semantica formal ADTR para usuario final
#'
#' Ejecuta un flujo simplificado de uso final basado solo en fuente textual,
#' pregunta y, de manera opcional, una respuesta textual del usuario. Esta
#' funcion oculta las matrices relacionales y los objetos internos usados por
#' ADTRTextual.DSNeuralRNAS. Su objetivo es permitir una prueba directa de la
#' semantica formal: la fuente se interpreta, la pregunta se focaliza y se
#' genera una respuesta formal ADTR; si se entrega una respuesta, tambien se
#' evalua su suficiencia.
#'
#' La funcion trabaja en dos modos. En modo generativo, cuando `respuesta` es
#' `NULL`, produce una respuesta formal desde la fuente y la pregunta. En modo
#' evaluativo, cuando se entrega `respuesta`, compara esa respuesta con la
#' fuente y la pregunta, clasifica su suficiencia y tambien propone una version
#' mejorada.
#'
#' @param fuente Texto fuente que contiene la informacion base.
#' @param pregunta Pregunta textual del usuario.
#' @param respuesta Respuesta textual opcional. Si es `NULL`, la funcion opera
#'   en modo generativo.
#' @param diccionarios Diccionarios opcionales. Si no se entregan, intenta
#'   cargarlos desde `PLN.DSNeuralRNAS::cargar_diccionarios_pln()` cuando el
#'   paquete esta disponible.
#' @param estilo Estilo interno usado para construir relaciones: `"natural"` o
#'   `"trazable"`.
#' @param estilo_respuesta Estilo de respuesta final para usuario: `"formal"`,
#'   `"breve"`, `"trazable"` o `"tecnica"`. Por defecto, `"formal"`
#'   no menciona la arquitectura interna.
#' @param incluir_interno Logico. Si es `TRUE`, incluye el objeto tecnico
#'   completo en el campo `analisis_interno`.
#' @return Lista de clase `semantica_formal_adtr_ds` con tabla, lectura,
#'   respuesta formal, nucleo semantico, complemento y, si corresponde,
#'   evaluacion de respuesta.
#' @export
#'
#' @examples
#' fuente <- "La evidencia confirma una transformacion estable."
#' pregunta <- "Que evidencia confirma la transformacion estable?"
#' analizar_semantica_formal_adtr_ds(fuente = fuente, pregunta = pregunta)
analizar_semantica_formal_adtr_ds <- function(fuente,
                                              pregunta,
                                              respuesta = NULL,
                                              diccionarios = NULL,
                                              estilo = c("natural", "trazable"),
                                              estilo_respuesta = c("formal", "breve", "trazable", "tecnica"),
                                              incluir_interno = FALSE) {
  estilo <- match.arg(estilo)
  estilo_respuesta <- match.arg(estilo_respuesta)

  if (missing(fuente) || !length(fuente) || !nzchar(paste(.adtr_textual_chr(fuente), collapse = " "))) {
    stop("Debe proporcionar una fuente textual no vacia.", call. = FALSE)
  }
  if (missing(pregunta) || !length(pregunta) || !nzchar(paste(.adtr_textual_chr(pregunta), collapse = " "))) {
    stop("Debe proporcionar una pregunta no vacia.", call. = FALSE)
  }

  if (is.null(diccionarios) && requireNamespace("PLN.DSNeuralRNAS", quietly = TRUE)) {
    diccionarios <- try(PLN.DSNeuralRNAS::cargar_diccionarios_pln(), silent = TRUE)
    if (inherits(diccionarios, "try-error")) diccionarios <- NULL
  }

  modo <- if (is.null(respuesta)) "generativo" else "evaluativo"

  analisis <- analizar_fuente_textual_adtr_ds(
    pregunta = pregunta,
    fuente_textual = fuente,
    respuesta = respuesta,
    diccionarios = diccionarios,
    estilo = estilo
  )

  resumen <- resumir_analisis_fuente_textual_adtr_ds(analisis)

  respuesta_formal <- .adtr_textual_generar_respuesta_formal_usuario_final(
    analisis,
    estilo_respuesta = estilo_respuesta
  )

  intencion <- if (is.list(analisis$pregunta) && !is.null(analisis$pregunta$intencion)) {
    .adtr_textual_chr(analisis$pregunta$intencion)[1]
  } else {
    NA_character_
  }

  regimen <- if (is.list(analisis$fuente_adtr) && !is.null(analisis$fuente_adtr$regimen_dominante)) {
    .adtr_textual_chr(analisis$fuente_adtr$regimen_dominante)[1]
  } else {
    NA_character_
  }

  pertinencia <- if (is.list(analisis$comparacion_fuente_focalizada) &&
    !is.null(analisis$comparacion_fuente_focalizada$pertinencia)) {
    .adtr_textual_chr(analisis$comparacion_fuente_focalizada$pertinencia)[1]
  } else {
    NA_character_
  }

  indice_pertinencia <- if (is.list(analisis$comparacion_fuente_focalizada) &&
    !is.null(analisis$comparacion_fuente_focalizada$indice_pertinencia)) {
    suppressWarnings(as.numeric(analisis$comparacion_fuente_focalizada$indice_pertinencia))[1]
  } else {
    NA_real_
  }

  nivel_respuesta <- if (is.list(analisis$suficiencia_respuesta) &&
    !is.null(analisis$suficiencia_respuesta$nivel_respuesta)) {
    .adtr_textual_chr(analisis$suficiencia_respuesta$nivel_respuesta)[1]
  } else {
    NA_character_
  }

  indice_suficiencia <- if (is.list(analisis$suficiencia_respuesta) &&
    !is.null(analisis$suficiencia_respuesta$indice_suficiencia_adtr)) {
    suppressWarnings(as.numeric(analisis$suficiencia_respuesta$indice_suficiencia_adtr))[1]
  } else {
    NA_real_
  }

  nucleo_txt <- .adtr_textual_formatear_relaciones_ejecutivas(analisis$relaciones_nucleares, max_n = 10L)
  complemento_txt <- .adtr_textual_formatear_relaciones_ejecutivas(analisis$relaciones_complementarias, max_n = 10L)

  tabla_componentes <- c(
    "modo", "pregunta", "intencion_adtr", "regimen_fuente", "pertinencia_fuente",
    "nucleo_semantico", "complemento_semantico", "respuesta"
  )
  tabla_valores <- c(
    modo,
    paste(.adtr_textual_chr(pregunta), collapse = " "),
    intencion,
    regimen,
    paste0(pertinencia, if (!is.na(indice_pertinencia)) paste0(" (", round(indice_pertinencia, 3), ")") else ""),
    if (length(nucleo_txt)) paste(nucleo_txt, collapse = " | ") else "sin nucleo semantico identificado",
    if (length(complemento_txt)) paste(complemento_txt, collapse = " | ") else "sin complemento semantico identificado",
    respuesta_formal
  )

  if (identical(modo, "evaluativo")) {
    tabla_componentes <- c(tabla_componentes, "nivel_respuesta_usuario")
    tabla_valores <- c(
      tabla_valores,
      paste0(nivel_respuesta, if (!is.na(indice_suficiencia)) paste0(" (", round(indice_suficiencia, 3), ")") else "")
    )
  }

  tabla <- data.frame(
    componente = tabla_componentes,
    valor = tabla_valores,
    stringsAsFactors = FALSE
  )

  lectura <- if (identical(modo, "generativo")) {
    paste0(
      "Analisis semantico formal en modo generativo: la fuente y la pregunta permiten construir una respuesta directa. ",
      "Se identifican ", nrow(analisis$relaciones_nucleares),
      " relaciones nucleares y ", nrow(analisis$relaciones_complementarias),
      " complementarias para sostener la respuesta."
    )
  } else {
    paste0(
      "Analisis semantico formal en modo evaluativo: la respuesta del usuario se clasifica como ", nivel_respuesta,
      if (!is.na(indice_suficiencia)) paste0(" (", round(indice_suficiencia, 3), ")") else "",
      ". Se entrega una respuesta final redactada desde la fuente y la pregunta."
    )
  }

  out <- list(
    arquitectura = "ADTRTextual DSNeuralRNAS",
    tipo = "semantica_formal_adtr_usuario_final",
    modo = modo,
    tabla = tabla,
    lectura = lectura,
    pregunta = paste(.adtr_textual_chr(pregunta), collapse = " "),
    fuente = paste(.adtr_textual_chr(fuente), collapse = " "),
    respuesta_usuario = if (is.null(respuesta)) NULL else paste(.adtr_textual_chr(respuesta), collapse = " "),
    intencion_adtr = intencion,
    regimen_fuente = regimen,
    pertinencia_fuente = pertinencia,
    indice_pertinencia = indice_pertinencia,
    nivel_respuesta_usuario = if (identical(modo, "evaluativo")) nivel_respuesta else NULL,
    indice_suficiencia_respuesta = if (identical(modo, "evaluativo")) indice_suficiencia else NULL,
    nucleo_semantico = analisis$relaciones_nucleares,
    complemento_semantico = analisis$relaciones_complementarias,
    respuesta = respuesta_formal,
    respuesta_formal = respuesta_formal,
    estilo_respuesta = estilo_respuesta,
    resumen_ejecutivo = resumen
  )
  if (isTRUE(incluir_interno)) out$analisis_interno <- analisis
  class(out) <- c("semantica_formal_adtr_ds", class(out))
  out
}
