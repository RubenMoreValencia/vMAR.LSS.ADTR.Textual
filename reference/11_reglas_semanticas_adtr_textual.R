#' Catalogo inicial de reglas semanticas ADTR textual
#'
#' Devuelve un catalogo base de reglas visibles y trazables. Este catalogo no
#' pretende cubrir todo el idioma; funciona como nucleo ampliable.
#'
#' @return Data frame de reglas semanticas iniciales.
#' @export
#'
#' @examples
#' catalogo_reglas_semanticas_adtr_textual_ds()
catalogo_reglas_semanticas_adtr_textual_ds <- function() {
  data.frame(
    id_regla = paste0("RA", seq_len(8)),
    patron = c(
      "X aumenta Y",
      "X falla",
      "X activa Y",
      "X reduce Y",
      "X mejora Y",
      "X confirma Y",
      "Y modula Z",
      "destino_de_relacion + modificador_posterior"
    ),
    etiqueta_adtr = c(
      "tension_o_incremento",
      "degradacion",
      "activacion",
      "reduccion",
      "mejora",
      "validacion",
      "cualificacion_o_estabilizacion",
      "modulacion_posnominal"
    ),
    estado = rep("consolidada", 8),
    criterio = c(
      "operador de aumento con origen y destino completos",
      "operador intransitivo de falla con estado resultante",
      "operador de activacion con destino transformacional",
      "operador de reduccion sobre estado o problema",
      "operador de mejora sobre proceso, sistema o trayectoria",
      "operador de evidencia o confirmacion",
      "modulador explicito entre referente y cualidad",
      "rescate de cualidad posterior asociada a destino principal"
    ),
    stringsAsFactors = FALSE
  )
}

#' Detectar patrones semanticos ADTR textual
#'
#' Detecta patrones observados a partir de una matriz transformacional o de un
#' objeto ADTR textual.
#'
#' @param x Objeto ADTR textual o matriz transformacional.
#' @return Data frame con patrones observados.
#' @export
#'
#' @examples
#' adtr <- ejecutar_ejemplos_adtr_textual_ds()$minimo_validacion
#' detectar_patrones_semanticos_adtr_textual_ds(adtr)
detectar_patrones_semanticos_adtr_textual_ds <- function(x) {
  mt <- if (inherits(x, "adtr_textual_ds")) x$matriz_transformacional else x
  if (!is.data.frame(mt) || !nrow(mt)) return(data.frame())
  data.frame(
    id_patron = paste0("PAT", seq_len(nrow(mt))),
    origen = mt$origen,
    operador = mt$operador,
    destino = mt$destino,
    tipo_transformacion_adtr = mt$tipo_transformacion_adtr,
    fase_adtr = mt$fase_adtr,
    evidencia = mt$evidencia,
    estado_patron = "observado",
    stringsAsFactors = FALSE
  )
}

#' Proponer reglas semanticas ADTR textual
#'
#' Convierte patrones observados en reglas candidatas cuando tienen origen,
#' operador, destino, tipo ADTR y evidencia.
#'
#' @param patrones Data frame de patrones observados.
#' @return Data frame de reglas candidatas.
#' @export
#'
#' @examples
#' adtr <- ejecutar_ejemplos_adtr_textual_ds()$minimo_validacion
#' pat <- detectar_patrones_semanticos_adtr_textual_ds(adtr)
#' proponer_reglas_semanticas_adtr_textual_ds(pat)
proponer_reglas_semanticas_adtr_textual_ds <- function(patrones) {
  if (!is.data.frame(patrones) || !nrow(patrones)) return(data.frame())
  ok <- nzchar(.adtr_textual_col(patrones, "origen", "")) &
    nzchar(.adtr_textual_col(patrones, "operador", "")) &
    nzchar(.adtr_textual_col(patrones, "destino", "")) &
    nzchar(.adtr_textual_col(patrones, "tipo_transformacion_adtr", "")) &
    nzchar(.adtr_textual_col(patrones, "evidencia", ""))
  p <- patrones[ok, , drop = FALSE]
  if (!nrow(p)) return(data.frame())
  data.frame(
    id_regla_candidata = paste0("RC", seq_len(nrow(p))),
    patron = paste(p$origen, p$operador, p$destino),
    operador = p$operador,
    etiqueta_adtr = p$tipo_transformacion_adtr,
    fase_adtr = p$fase_adtr,
    evidencia = p$evidencia,
    estado = "candidata",
    stringsAsFactors = FALSE
  )
}

#' Validar reglas semanticas ADTR textual
#'
#' Realiza una validacion interna simple de reglas candidatas. Una regla queda
#' validada si tiene etiqueta, evidencia y frecuencia minima.
#'
#' @param reglas_candidatas Data frame de reglas candidatas.
#' @param min_evidencias Numero minimo de evidencias requeridas por operador y etiqueta.
#' @return Data frame con reglas y estado de validacion.
#' @export
#'
#' @examples
#' adtr <- ejecutar_ejemplos_adtr_textual_ds()$texto_integrado
#' pat <- detectar_patrones_semanticos_adtr_textual_ds(adtr)
#' rc <- proponer_reglas_semanticas_adtr_textual_ds(pat)
#' validar_reglas_semanticas_adtr_textual_ds(rc, min_evidencias = 1)
validar_reglas_semanticas_adtr_textual_ds <- function(reglas_candidatas, min_evidencias = 1L) {
  rc <- reglas_candidatas
  if (!is.data.frame(rc) || !nrow(rc)) return(data.frame())
  clave <- paste(.adtr_textual_norm(rc$operador), .adtr_textual_norm(rc$etiqueta_adtr), sep = "::")
  frec <- table(clave)
  rc$n_evidencias_clave <- as.integer(frec[clave])
  rc$validada <- rc$n_evidencias_clave >= min_evidencias & nzchar(rc$evidencia) & nzchar(rc$etiqueta_adtr)
  rc$estado <- ifelse(rc$validada, "validada_internamente", "candidata")
  rc
}

#' Incorporar reglas semanticas ADTR textual
#'
#' Incorpora reglas validadas a un catalogo, manteniendo trazabilidad y evitando
#' duplicados exactos por patron y etiqueta.
#'
#' @param catalogo Catalogo base de reglas.
#' @param reglas_validadas Reglas candidatas validadas.
#' @param solo_validadas Si es TRUE, incorpora solo reglas con `validada = TRUE`.
#' @return Catalogo ampliado.
#' @export
#'
#' @examples
#' cat <- catalogo_reglas_semanticas_adtr_textual_ds()
#' adtr <- ejecutar_ejemplos_adtr_textual_ds()$minimo_validacion
#' rc <- proponer_reglas_semanticas_adtr_textual_ds(detectar_patrones_semanticos_adtr_textual_ds(adtr))
#' rv <- validar_reglas_semanticas_adtr_textual_ds(rc)
#' incorporar_reglas_semanticas_adtr_textual_ds(cat, rv)
incorporar_reglas_semanticas_adtr_textual_ds <- function(catalogo, reglas_validadas, solo_validadas = TRUE) {
  cat <- catalogo
  rv <- reglas_validadas
  if (!is.data.frame(cat)) cat <- catalogo_reglas_semanticas_adtr_textual_ds()
  if (!is.data.frame(rv) || !nrow(rv)) return(cat)
  if (solo_validadas && "validada" %in% names(rv)) rv <- rv[isTRUE(TRUE) & rv$validada, , drop = FALSE]
  if (!nrow(rv)) return(cat)

  nuevas <- data.frame(
    id_regla = paste0("RA", seq.int(nrow(cat) + 1L, nrow(cat) + nrow(rv))),
    patron = rv$patron,
    etiqueta_adtr = rv$etiqueta_adtr,
    estado = "consolidada_por_validacion_interna",
    criterio = paste("Evidencia:", rv$evidencia),
    stringsAsFactors = FALSE
  )
  out <- rbind(cat[, names(nuevas), drop = FALSE], nuevas)
  clave <- paste(.adtr_textual_norm(out$patron), .adtr_textual_norm(out$etiqueta_adtr), sep = "::")
  out[!duplicated(clave), , drop = FALSE]
}
