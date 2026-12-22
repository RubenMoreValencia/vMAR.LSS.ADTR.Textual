#' Construir semantica ADTR de una pregunta textual
#'
#' Analiza una pregunta como entrada referencial para ADTRTextual. La funcion
#' no reemplaza a PLN.DSNeuralRNAS; organiza la pregunta en intencion,
#' focos referenciales y operadores esperados para contrastarla despues con
#' una fuente o una respuesta.
#'
#' @param pregunta Texto de la pregunta.
#' @return Lista de clase `pregunta_adtr_textual_ds`.
#' @export
#'
#' @examples
#' construir_semantica_pregunta_adtr_textual_ds("Que evidencia confirma la transformacion estable?")
construir_semantica_pregunta_adtr_textual_ds <- function(pregunta) {
  pregunta <- paste(.adtr_textual_chr(pregunta), collapse = " ")
  p_norm <- .adtr_textual_norm(pregunta)

  tiene_evidencia <- grepl("evidencia|confirma|muestra|sostiene|valida|validacion", p_norm)
  tiene_causalidad <- grepl("causa|causal|porque|origen|provoca", p_norm)
  tiene_contraste <- grepl("contraste|oposicion|aunque|pero|sin_embargo", p_norm)
  tiene_trayectoria <- grepl("trayectoria|secuencia|evolucion|camino|regimen", p_norm)
  tiene_transformacion <- grepl("cambia|cambio|transformacion|transforma|mejora|reduce", p_norm)
  tiene_consulta_fuente <- grepl("fuente|documento|informe|texto", p_norm) &&
    grepl("respuesta|responde", p_norm)

  intencion <- "relaciones_adtr"
  if (tiene_transformacion) intencion <- "transformacion_adtr"
  if (tiene_trayectoria) intencion <- "trayectoria_adtr"
  if (tiene_contraste) intencion <- "contraste_adtr"
  if (tiene_causalidad) intencion <- "causalidad_adtr"
  if (tiene_evidencia && tiene_transformacion) intencion <- "validacion_adtr"
  if (tiene_evidencia && !tiene_transformacion) intencion <- "evidencia_adtr"
  if (tiene_consulta_fuente) intencion <- "consulta_fuente_respuesta_adtr"

  tokens <- unlist(strsplit(p_norm, "_+"), use.names = FALSE)
  stop <- c(
    "que", "cual", "cuales", "como", "donde", "cuando", "por", "porque",
    "el", "la", "los", "las", "un", "una", "unos", "unas", "de", "del",
    "en", "a", "con", "para", "y", "o", "se", "es", "son", "texto",
    "fuente", "respuesta", "pregunta", "aparece", "aparecen"
  )
  foco <- unique(tokens[nzchar(tokens) & !(tokens %in% stop)])

  operadores <- switch(
    intencion,
    evidencia_adtr = c("confirma", "muestra", "sostiene", "valida", "evidencia"),
    validacion_adtr = c("confirma", "muestra", "sostiene", "valida", "evidencia", "modula"),
    causalidad_adtr = c("aumenta", "falla", "causa", "provoca", "genera", "produce"),
    contraste_adtr = c("contrasta", "limita", "aunque", "pero", "sin_embargo", "persiste"),
    trayectoria_adtr = c("aumenta", "falla", "activa", "reduce", "mejora", "confirma", "modula"),
    transformacion_adtr = c("activa", "reduce", "mejora", "transforma", "modula"),
    consulta_fuente_respuesta_adtr = c("confirma", "muestra", "sostiene", "valida", "modula", "responde"),
    c("relaciona", "sostiene", "modula")
  )
  operadores <- unique(operadores)

  out <- list(
    arquitectura = "ADTRTextual DSNeuralRNAS",
    tipo = "pregunta_adtr_textual",
    pregunta = pregunta,
    intencion = intencion,
    focos_referenciales = foco,
    operadores_esperados = operadores,
    evidencia_pregunta = pregunta
  )
  class(out) <- c("pregunta_adtr_textual_ds", class(out))
  out
}

.adtr_textual_construir_desde_entrada <- function(x, pregunta = NULL, diccionarios = NULL) {
  if (inherits(x, "adtr_textual_ds")) return(x)
  if (is.data.frame(x)) return(construir_adtr_textual_ds(x))
  if (is.list(x) && !is.null(x$matriz_transformacional)) {
    class(x) <- unique(c("adtr_textual_ds", class(x)))
    return(x)
  }
  if (is.character(x) && length(x) && requireNamespace("UDTMT.DSNeuralRNAS", quietly = TRUE)) {
    u <- try(
      UDTMT.DSNeuralRNAS::crear_udtmt_ds(
        texto = paste(x, collapse = " "),
        pregunta = if (length(pregunta)) pregunta else "Que relaciones aparecen en el texto?",
        diccionarios = diccionarios
      ),
      silent = TRUE
    )
    if (!inherits(u, "try-error")) {
      adtr <- try(construir_adtr_textual_ds(u), silent = TRUE)
      if (!inherits(adtr, "try-error")) return(adtr)
    }
  }
  if (is.character(x) && length(x) && exists(".adtr_textual_extraer_relaciones_texto_simple", mode = "function")) {
    rel_fallback <- .adtr_textual_extraer_relaciones_texto_simple(x)
    if (is.data.frame(rel_fallback) && nrow(rel_fallback)) {
      adtr <- construir_adtr_textual_ds(rel_fallback)
      adtr$fuente_respaldo <- "extraccion_textual_simple"
      return(adtr)
    }
  }
  stop("No fue posible construir ADTR textual desde la entrada proporcionada.", call. = FALSE)
}

#' Construir semantica ADTR de una fuente textual
#'
#' Construye una lectura ADTR para una fuente textual o para una matriz de
#' relaciones ya extraida. Si recibe texto, usa UDTMT.DSNeuralRNAS cuando esta
#' disponible. Si recibe una matriz relacional, llama directamente a
#' `construir_adtr_textual_ds()`.
#'
#' @param fuente Texto, matriz relacional u objeto ADTR textual.
#' @param pregunta Pregunta orientadora opcional.
#' @param diccionarios Diccionarios PLN/UDTMT opcionales.
#' @return Objeto `adtr_textual_ds` con atributo `tipo_semantica`.
#' @export
construir_semantica_fuente_adtr_textual_ds <- function(fuente, pregunta = NULL, diccionarios = NULL) {
  adtr <- .adtr_textual_construir_desde_entrada(fuente, pregunta = pregunta, diccionarios = diccionarios)
  adtr$tipo_semantica <- "fuente_adtr_textual"
  adtr
}

#' Construir semantica ADTR de una respuesta textual
#'
#' Construye una lectura ADTR para una respuesta o una matriz relacional que
#' representa la respuesta. Sirve para contrastar la respuesta con la pregunta
#' y con la fuente de informacion.
#'
#' @param respuesta Texto, matriz relacional u objeto ADTR textual.
#' @param pregunta Pregunta orientadora opcional.
#' @param diccionarios Diccionarios PLN/UDTMT opcionales.
#' @return Objeto `adtr_textual_ds` con atributo `tipo_semantica`.
#' @export
construir_semantica_respuesta_adtr_textual_ds <- function(respuesta, pregunta = NULL, diccionarios = NULL) {
  adtr <- .adtr_textual_construir_desde_entrada(respuesta, pregunta = pregunta, diccionarios = diccionarios)
  adtr$tipo_semantica <- "respuesta_adtr_textual"
  adtr
}

#' Comparar pregunta y respuesta desde ADTR textual
#'
#' Evalua si una respuesta ADTR cubre los focos referenciales y operadores
#' esperados por la pregunta. La comparacion es interna y trazable; no sustituye
#' una validacion experta externa, pero permite automatizar control semantico
#' inicial.
#'
#' @param pregunta_adtr Objeto creado por `construir_semantica_pregunta_adtr_textual_ds()` o texto de pregunta.
#' @param respuesta_adtr Objeto ADTR textual de respuesta o matriz relacional.
#' @return Lista con cobertura, coherencia y lectura.
#' @export
#'
#' @examples
#' pregunta <- construir_semantica_pregunta_adtr_textual_ds("Que evidencia confirma la transformacion estable?")
#' rel <- data.frame(origen = "evidencia", relacion = "confirma", destino = "transformacion")
#' resp <- construir_adtr_textual_ds(rel)
#' comparar_pregunta_respuesta_adtr_textual_ds(pregunta, resp)
comparar_pregunta_respuesta_adtr_textual_ds <- function(pregunta_adtr, respuesta_adtr) {
  if (is.character(pregunta_adtr)) {
    pregunta_adtr <- construir_semantica_pregunta_adtr_textual_ds(pregunta_adtr)
  }
  if (!inherits(respuesta_adtr, "adtr_textual_ds")) {
    respuesta_adtr <- construir_semantica_respuesta_adtr_textual_ds(respuesta_adtr)
  }

  mt <- respuesta_adtr$matriz_transformacional
  if (!is.data.frame(mt) || !nrow(mt)) {
    return(list(
      cobertura_focos = 0,
      cobertura_operadores = 0,
      indice_coherencia = 0,
      coherencia = "sin_relaciones",
      lectura = "No se identificaron relaciones para comparar la respuesta con la pregunta."
    ))
  }

  focos <- .adtr_textual_norm(pregunta_adtr$focos_referenciales)
  focos <- focos[nzchar(focos)]
  operadores <- .adtr_textual_norm(pregunta_adtr$operadores_esperados)
  operadores <- operadores[nzchar(operadores)]

  bolsa <- .adtr_textual_norm(c(mt$origen, mt$operador, mt$destino, mt$tipo_transformacion_adtr, mt$fase_adtr))
  bolsa <- bolsa[nzchar(bolsa)]

  focos_cubiertos <- if (length(focos)) focos[focos %in% bolsa] else character()
  operadores_cubiertos <- if (length(operadores)) operadores[operadores %in% bolsa] else character()

  cobertura_focos <- if (length(focos)) length(unique(focos_cubiertos)) / length(unique(focos)) else 1
  cobertura_operadores <- if (length(operadores)) length(unique(operadores_cubiertos)) / length(unique(operadores)) else 1
  indice <- mean(c(cobertura_focos, cobertura_operadores))

  coherencia <- if (indice >= 0.75) {
    "alta"
  } else if (indice >= 0.40) {
    "media"
  } else {
    "baja"
  }

  suficiencia <- if (cobertura_focos >= 0.90 && cobertura_operadores >= 0.60) {
    "La respuesta cubre de manera suficiente la consulta."
  } else if (cobertura_focos >= 0.90 && cobertura_operadores < 0.60) {
    "La respuesta cubre los focos centrales, pero su desarrollo operacional es parcial."
  } else if (cobertura_focos >= 0.50) {
    "La respuesta cubre parte de la consulta, aunque requiere mayor evidencia o desarrollo."
  } else {
    "La respuesta no cubre adecuadamente los focos de la consulta."
  }

  lectura <- paste0(
    "La comparacion ADTR pregunta-respuesta presenta coherencia ", coherencia,
    ". Cobertura de focos: ", round(cobertura_focos, 3),
    "; cobertura de operadores: ", round(cobertura_operadores, 3), ". ",
    suficiencia
  )

  list(
    arquitectura = "ADTRTextual DSNeuralRNAS",
    tipo = "comparacion_pregunta_respuesta_adtr_textual",
    intencion_pregunta = pregunta_adtr$intencion,
    focos_pregunta = focos,
    focos_cubiertos = unique(focos_cubiertos),
    operadores_esperados = operadores,
    operadores_cubiertos = unique(operadores_cubiertos),
    cobertura_focos = cobertura_focos,
    cobertura_operadores = cobertura_operadores,
    indice_coherencia = indice,
    coherencia = coherencia,
    lectura = lectura
  )
}

#' Analizar pregunta, fuente y respuesta con ADTR textual
#'
#' Integra tres niveles: semantica de la pregunta, lectura ADTR de la fuente y
#' lectura ADTR de la respuesta. Luego calcula una comparacion interna de
#' coherencia. Esta funcion prepara la base para consultas a fuentes y
#' respuestas ADTR trazables.
#'
#' @param pregunta Texto de la pregunta.
#' @param fuente Texto, relaciones u objeto ADTR de fuente. Opcional.
#' @param respuesta Texto, relaciones u objeto ADTR de respuesta. Opcional.
#' @param diccionarios Diccionarios PLN/UDTMT opcionales.
#' @return Lista de analisis integrado.
#' @export
analizar_fuente_respuesta_adtr_textual_ds <- function(pregunta,
                                                       fuente = NULL,
                                                       respuesta = NULL,
                                                       diccionarios = NULL) {
  sem_pregunta <- construir_semantica_pregunta_adtr_textual_ds(pregunta)

  adtr_fuente <- NULL
  comp_fuente <- NULL
  if (!is.null(fuente)) {
    adtr_fuente <- construir_semantica_fuente_adtr_textual_ds(
      fuente,
      pregunta = pregunta,
      diccionarios = diccionarios
    )
    comp_fuente <- comparar_pregunta_respuesta_adtr_textual_ds(sem_pregunta, adtr_fuente)
  }

  adtr_respuesta <- NULL
  comp_respuesta <- NULL
  if (!is.null(respuesta)) {
    adtr_respuesta <- construir_semantica_respuesta_adtr_textual_ds(
      respuesta,
      pregunta = pregunta,
      diccionarios = diccionarios
    )
    comp_respuesta <- comparar_pregunta_respuesta_adtr_textual_ds(sem_pregunta, adtr_respuesta)
  }

  coherencias <- c(
    if (!is.null(comp_fuente)) comp_fuente$indice_coherencia else NA_real_,
    if (!is.null(comp_respuesta)) comp_respuesta$indice_coherencia else NA_real_
  )
  coherencia_global <- if (all(is.na(coherencias))) NA_real_ else mean(coherencias, na.rm = TRUE)

  lectura <- paste0(
    "El analisis ADTR integra la pregunta con ",
    if (!is.null(adtr_fuente)) "fuente" else "sin fuente",
    " y ",
    if (!is.null(adtr_respuesta)) "respuesta" else "sin respuesta",
    ". La intencion de consulta se interpreta como: ", sem_pregunta$intencion, "."
  )
  if (!is.na(coherencia_global)) {
    lectura <- paste0(lectura, " El indice global de coherencia interna es ", round(coherencia_global, 3), ".")
  }

  out <- list(
    arquitectura = "ADTRTextual DSNeuralRNAS",
    tipo = "analisis_fuente_respuesta_adtr_textual",
    pregunta = sem_pregunta,
    fuente_adtr = adtr_fuente,
    respuesta_adtr = adtr_respuesta,
    comparacion_fuente = comp_fuente,
    comparacion_respuesta = comp_respuesta,
    indice_coherencia_global = coherencia_global,
    lectura = lectura
  )
  class(out) <- c("analisis_fuente_respuesta_adtr_textual_ds", class(out))
  out
}
