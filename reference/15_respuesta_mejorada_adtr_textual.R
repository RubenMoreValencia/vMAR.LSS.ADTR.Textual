#' Construir una respuesta mejorada ADTR textual
#'
#' Construye una propuesta narrativa de respuesta mejorada a partir de una
#' pregunta y una respuesta base evaluada con ADTRTextual. La funcion puede usar
#' una referencia opcional, por ejemplo una fuente o respuesta amplia, para
#' enriquecer la trayectoria. Si no se proporciona referencia, genera una mejora
#' orientativa usando los focos, operadores y fases faltantes detectadas por
#' `recomendar_mejora_respuesta_adtr_textual_ds()`.
#'
#' La funcion no incorpora reglas nuevas ni reemplaza la validacion de fuente:
#' organiza una respuesta sugerida trazable desde relaciones ADTR existentes y
#' desde recomendaciones internas.
#'
#' @param pregunta Texto de pregunta u objeto `pregunta_adtr_textual_ds`.
#' @param respuesta Respuesta base como texto, matriz relacional u objeto ADTR.
#' @param referencia Fuente, respuesta amplia, matriz relacional u objeto ADTR
#' opcional para construir una respuesta enriquecida desde evidencia disponible.
#' @param diccionarios Diccionarios PLN/UDTMT opcionales si alguna entrada es texto.
#' @param incluir_trazabilidad Valor logico. Si es `TRUE`, devuelve relaciones
#' usadas para construir la respuesta sugerida.
#' @param estilo Estilo de redaccion de la respuesta. Use `"natural"` para
#' una respuesta mas fluida o `"trazable"` para conservar frases
#' relacionales mas directas.
#' @return Lista con diagnostico, respuesta mejorada, relaciones usadas y lectura.
#' @export
#'
#' @examples
#' rel <- data.frame(
#'   origen = c("evidencia", "transformacion"),
#'   relacion = c("confirma", "modula"),
#'   destino = c("transformacion", "estable"),
#'   stringsAsFactors = FALSE
#' )
#' construir_respuesta_mejorada_adtr_textual_ds(
#'   "Que evidencia confirma la transformacion estable?",
#'   rel
#' )
construir_respuesta_mejorada_adtr_textual_ds <- function(pregunta,
                                                         respuesta,
                                                         referencia = NULL,
                                                         diccionarios = NULL,
                                                         incluir_trazabilidad = TRUE,
                                                         estilo = c("natural", "trazable")) {
  estilo <- match.arg(estilo)
  rec <- recomendar_mejora_respuesta_adtr_textual_ds(
    pregunta = pregunta,
    respuesta = respuesta,
    diccionarios = diccionarios
  )

  pregunta_adtr <- rec$pregunta
  respuesta_adtr <- rec$suficiencia$respuesta_adtr
  referencia_adtr <- NULL

  if (!is.null(referencia)) {
    referencia_adtr <- construir_semantica_fuente_adtr_textual_ds(
      referencia,
      pregunta = if (is.character(pregunta)) pregunta else pregunta_adtr$pregunta,
      diccionarios = diccionarios
    )
  }

  base_mt <- respuesta_adtr$matriz_transformacional
  ref_mt <- if (!is.null(referencia_adtr)) referencia_adtr$matriz_transformacional else NULL

  mt_usada <- .adtr_textual_unir_matrices_para_respuesta_mejorada(base_mt, ref_mt)
  narrativa <- .adtr_textual_narrar_matriz_respuesta_mejorada(mt_usada, estilo = estilo)

  respuesta_mejorada <- .adtr_textual_armar_respuesta_mejorada(
    pregunta_adtr = pregunta_adtr,
    recomendacion = rec,
    narrativa = narrativa,
    referencia_disponible = !is.null(referencia_adtr),
    estilo = estilo
  )

  nivel_estimado <- if (!is.null(referencia_adtr)) {
    suf_ref <- clasificar_suficiencia_respuesta_adtr_textual_ds(
      pregunta = pregunta_adtr,
      respuesta = referencia_adtr,
      diccionarios = diccionarios
    )
    suf_ref$nivel_respuesta
  } else if (rec$nivel_respuesta == "incompleta") {
    "sugerida_minima"
  } else if (rec$nivel_respuesta == "suficiente") {
    "sugerida_ampliada"
  } else {
    rec$nivel_respuesta
  }

  lectura <- paste0(
    "Se construyo una respuesta mejorada desde una respuesta base clasificada como ",
    rec$nivel_respuesta,
    ". La prioridad de mejora era ", rec$prioridad_mejora,
    ". "
  )
  if (!is.null(referencia_adtr)) {
    lectura <- paste0(
      lectura,
      "La propuesta usa una referencia ADTR para ampliar la trayectoria y sostener mejor la respuesta."
    )
  } else {
    lectura <- paste0(
      lectura,
      "La propuesta es orientativa y usa los focos, operadores y fases faltantes detectadas internamente."
    )
  }

  out <- list(
    arquitectura = "ADTRTextual DSNeuralRNAS",
    tipo = "respuesta_mejorada_adtr_textual",
    pregunta = pregunta_adtr,
    recomendacion = rec,
    nivel_origen = rec$nivel_respuesta,
    prioridad_mejora = rec$prioridad_mejora,
    nivel_estimado = nivel_estimado,
    respuesta_mejorada = respuesta_mejorada,
    relaciones_usadas = if (isTRUE(incluir_trazabilidad)) mt_usada else NULL,
    estilo = estilo,
    sugerencias_base = rec$sugerencias,
    lectura = lectura
  )
  class(out) <- c("respuesta_mejorada_adtr_textual_ds", class(out))
  out
}

.adtr_textual_unir_matrices_para_respuesta_mejorada <- function(base_mt, ref_mt = NULL) {
  cols <- c(
    "id_transformacion", "origen", "operador", "destino", "fase_adtr",
    "tipo_transformacion_adtr", "evidencia", "confianza"
  )

  normalizar <- function(x) {
    if (!is.data.frame(x) || !nrow(x)) return(.adtr_textual_df_vacio(cols))
    valores <- lapply(cols, function(cl) {
      v <- .adtr_textual_col(x, cl, NA_character_)
      v <- .adtr_textual_chr(v)
      if (length(v) != nrow(x)) v <- rep(NA_character_, nrow(x))
      v
    })
    names(valores) <- cols
    as.data.frame(valores, stringsAsFactors = FALSE)
  }

  b <- normalizar(base_mt)
  r <- normalizar(ref_mt)
  out <- rbind(b, r)
  if (!nrow(out)) return(out)

  llave <- paste(
    .adtr_textual_norm(out$origen),
    .adtr_textual_norm(out$operador),
    .adtr_textual_norm(out$destino),
    sep = "--"
  )
  out <- out[!duplicated(llave), , drop = FALSE]
  out <- out[nzchar(.adtr_textual_norm(out$origen)) & nzchar(.adtr_textual_norm(out$destino)), , drop = FALSE]
  rownames(out) <- NULL
  out$id_transformacion <- paste0("TM", seq_len(nrow(out)))
  out
}

.adtr_textual_articulo_termino <- function(x) {
  x <- .adtr_textual_norm(.adtr_textual_chr(x)[1])
  if (!nzchar(x)) return(NA_character_)
  fem <- c("perdida", "revision", "estrategia", "trayectoria",
           "evidencia", "transformacion", "mejora", "respuesta",
           "condicion", "validacion", "estabilizacion")
  if (x %in% fem) paste("la", x) else paste("el", x)
}

.adtr_textual_relacion_a_frase <- function(origen, operador, destino,
                                            estilo = c("natural", "trazable")) {
  estilo <- match.arg(estilo)
  origen0 <- .adtr_textual_chr(origen)[1]
  operador0 <- .adtr_textual_chr(operador)[1]
  destino0 <- .adtr_textual_chr(destino)[1]
  if (!nzchar(origen0) || !nzchar(operador0) || !nzchar(destino0)) return(NA_character_)

  if (identical(estilo, "trazable")) {
    return(paste(origen0, operador0, destino0))
  }

  o <- .adtr_textual_norm(origen0)
  op <- .adtr_textual_norm(operador0)
  d <- .adtr_textual_norm(destino0)
  ao <- .adtr_textual_articulo_termino(o)
  ad <- .adtr_textual_articulo_termino(d)

  if (op == "aumenta" && o == "perdida") {
    return(paste("la perdida aumenta y tensiona", ad))
  }
  if (op == "falla" && d == "estado_falla") {
    return(paste(ao, "presenta una condicion de falla"))
  }
  if (op == "activa") {
    return(paste(ao, "activa", ad))
  }
  if (op == "reduce") {
    return(paste(ao, "reduce", ad))
  }
  if (op == "mejora") {
    return(paste(ao, "mejora", ad))
  }
  if (op == "confirma") {
    return(paste(ao, "confirma", ad))
  }
  if (op == "modula" && d == "nueva") {
    return(paste(ao, "queda caracterizada como nueva"))
  }
  if (op == "modula" && d == "estable") {
    return(paste(ao, "queda caracterizada como estable"))
  }
  if (op == "modula") {
    return(paste(ao, "se modula hacia", ad))
  }

  paste(ao, op, ad)
}

.adtr_textual_narrar_matriz_respuesta_mejorada <- function(mt, estilo = c("natural", "trazable")) {
  estilo <- match.arg(estilo)
  if (!is.data.frame(mt) || !nrow(mt)) {
    return(list(
      problematizacion = character(),
      degradacion = character(),
      activacion_correctiva = character(),
      transformacion_operativa = character(),
      mejora = character(),
      validacion = character(),
      estabilizacion = character(),
      otras = character()
    ))
  }

  fases <- .adtr_textual_norm(.adtr_textual_col(mt, "fase_adtr", ""))
  frases <- mapply(
    .adtr_textual_relacion_a_frase,
    .adtr_textual_col(mt, "origen", ""),
    .adtr_textual_col(mt, "operador", ""),
    .adtr_textual_col(mt, "destino", ""),
    MoreArgs = list(estilo = estilo),
    USE.NAMES = FALSE
  )
  frases <- .adtr_textual_chr(frases)

  tomar <- function(fase) {
    x <- frases[fases == fase]
    unique(x[nzchar(x)])
  }

  conocidas <- c(
    "problematizacion", "degradacion", "activacion_correctiva",
    "transformacion_operativa", "mejora", "validacion", "estabilizacion"
  )

  list(
    problematizacion = tomar("problematizacion"),
    degradacion = tomar("degradacion"),
    activacion_correctiva = tomar("activacion_correctiva"),
    transformacion_operativa = tomar("transformacion_operativa"),
    mejora = tomar("mejora"),
    validacion = tomar("validacion"),
    estabilizacion = tomar("estabilizacion"),
    otras = unique(frases[!(fases %in% conocidas) & nzchar(frases)])
  )
}

.adtr_textual_colapsar_frases <- function(x) {
  x <- unique(.adtr_textual_chr(x))
  x <- x[nzchar(x)]
  if (!length(x)) return(NA_character_)
  paste(x, collapse = "; ")
}

.adtr_textual_armar_respuesta_mejorada <- function(pregunta_adtr,
                                                    recomendacion,
                                                    narrativa,
                                                    referencia_disponible = FALSE,
                                                    estilo = c("natural", "trazable")) {
  estilo <- match.arg(estilo)
  partes <- character()

  partes <- c(
    partes,
    paste0(
      "La respuesta se orienta a la intencion ADTR ",
      pregunta_adtr$intencion,
      " y organiza la evidencia como una trayectoria interpretativa."
    )
  )

  p <- .adtr_textual_colapsar_frases(narrativa$problematizacion)
  if (!is.na(p)) partes <- c(partes, paste0("En la problematizacion inicial, ", p, "."))

  d <- .adtr_textual_colapsar_frases(narrativa$degradacion)
  if (!is.na(d)) partes <- c(partes, paste0("Luego se identifica una condicion critica: ", d, "."))

  a <- .adtr_textual_colapsar_frases(narrativa$activacion_correctiva)
  if (!is.na(a)) partes <- c(partes, paste0("Como respuesta correctiva, ", a, "."))

  t <- .adtr_textual_colapsar_frases(narrativa$transformacion_operativa)
  if (!is.na(t)) partes <- c(partes, paste0("En la fase operativa, ", t, "."))

  m <- .adtr_textual_colapsar_frases(narrativa$mejora)
  if (!is.na(m)) partes <- c(partes, paste0("La trayectoria se refuerza porque ", m, "."))

  v <- .adtr_textual_colapsar_frases(narrativa$validacion)
  if (!is.na(v)) partes <- c(partes, paste0("La evidencia cumple funcion de validacion: ", v, "."))

  e <- .adtr_textual_colapsar_frases(narrativa$estabilizacion)
  if (!is.na(e)) partes <- c(partes, paste0("El cierre se interpreta como estabilizacion: ", e, "."))

  o <- .adtr_textual_colapsar_frases(narrativa$otras)
  if (!is.na(o)) partes <- c(partes, paste0("Ademas, se conservan relaciones complementarias: ", o, "."))

  if (length(partes) <= 1L) {
    focos <- .adtr_textual_pegar_unicos(pregunta_adtr$focos_referenciales)
    partes <- c(
      partes,
      paste0(
        "Para responder mejor, se deben cubrir los focos centrales de la pregunta: ",
        focos,
        "."
      )
    )
  }

  if (!isTRUE(referencia_disponible) && recomendacion$nivel_respuesta != "amplia") {
    partes <- c(
      partes,
      "Esta propuesta debe completarse con evidencia de fuente cuando se disponga de relaciones adicionales."
    )
  }

  paste(partes, collapse = " ")
}
