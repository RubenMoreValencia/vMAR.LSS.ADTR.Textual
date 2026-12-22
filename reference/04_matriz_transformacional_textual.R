#' Clasificar transformaciones textuales ADTR
#'
#' Clasifica una relacion UDT-MT como tipo transformacional ADTR.
#'
#' @param origen Origen textual.
#' @param operador Relacion u operador textual.
#' @param destino Destino textual.
#' @param tipo_relacion_udtmt Tipo de relacion UDT-MT.
#' @return Lista con tipo, fase, direccion e intensidad.
#' @export
#'
#' @examples
#' clasificar_transformacion_textual_ds("ajuste", "reduce", "error", "transforma")
clasificar_transformacion_textual_ds <- function(origen, operador, destino, tipo_relacion_udtmt = NA_character_) {
  o <- .adtr_textual_norm(origen)
  op <- .adtr_textual_norm(operador)
  d <- .adtr_textual_norm(destino)
  t <- .adtr_textual_norm(tipo_relacion_udtmt)

  if (op %in% c("aumenta", "incrementa", "eleva", "intensifica")) {
    tipo <- if (grepl("perdida|riesgo|error|falla|degradacion", o)) "tension" else "incremento"
    return(list(tipo_transformacion_adtr = tipo, fase_adtr = "problematizacion", direccion = "ascendente", intensidad = "media"))
  }
  if (op %in% c("falla", "colapsa", "fracasa")) {
    return(list(tipo_transformacion_adtr = "degradacion", fase_adtr = "degradacion", direccion = "critica", intensidad = "alta"))
  }
  if (op %in% c("activa", "organiza", "inicia", "desencadena")) {
    return(list(tipo_transformacion_adtr = "activacion", fase_adtr = "activacion_correctiva", direccion = "activadora", intensidad = "media"))
  }
  if (op %in% c("reduce", "disminuye", "mitiga", "baja")) {
    return(list(tipo_transformacion_adtr = "reduccion", fase_adtr = "transformacion_operativa", direccion = "descendente", intensidad = "media"))
  }
  if (op %in% c("mejora", "optimiza", "fortalece")) {
    return(list(tipo_transformacion_adtr = "mejora", fase_adtr = "mejora", direccion = "positiva", intensidad = "media"))
  }
  if (op %in% c("confirma", "muestra", "evidencia", "sostiene", "valida")) {
    return(list(tipo_transformacion_adtr = "validacion", fase_adtr = "validacion", direccion = "confirmatoria", intensidad = "media"))
  }
  if (op %in% c("modula", "califica", "caracteriza")) {
    tipo <- if (d %in% c("estable", "sostenida", "positivo", "consolidada")) "estabilizacion" else "cualificacion"
    fase <- if (tipo == "estabilizacion") "estabilizacion" else "modulacion"
    return(list(tipo_transformacion_adtr = tipo, fase_adtr = fase, direccion = "moduladora", intensidad = "baja"))
  }
  if (op %in% c("persiste", "permanece", "continua")) {
    return(list(tipo_transformacion_adtr = "persistencia", fase_adtr = "persistencia", direccion = "conservadora", intensidad = "media"))
  }
  if (op %in% c("altera", "perturba", "afecta")) {
    return(list(tipo_transformacion_adtr = "alteracion", fase_adtr = "tension_transformacional", direccion = "perturbadora", intensidad = "media"))
  }
  if (t %in% c("causa_apoya")) {
    return(list(tipo_transformacion_adtr = "causalidad", fase_adtr = "problematizacion", direccion = "causal", intensidad = "media"))
  }
  list(tipo_transformacion_adtr = "relacion_transformacional", fase_adtr = "relacionamiento", direccion = "neutra", intensidad = "media")
}

#' Construir matriz transformacional textual
#'
#' Traduce la matriz de relaciones UDT-MT a una matriz transformacional ADTR.
#'
#' @param relaciones Data frame de relaciones UDT-MT.
#' @return Data frame con transformaciones ADTR.
#' @export
#'
#' @examples
#' rel <- data.frame(origen = "evidencia", relacion = "confirma", destino = "transformacion")
#' construir_matriz_transformacional_textual_ds(rel)
construir_matriz_transformacional_textual_ds <- function(relaciones) {
  relaciones <- extraer_relaciones_udtmt_adtr_textual_ds(relaciones)
  if (!nrow(relaciones)) {
    return(.adtr_textual_df_vacio(c(
      "id_transformacion", "id_relacion", "origen", "operador", "destino",
      "tipo_relacion_udtmt", "tipo_transformacion_adtr", "fase_adtr",
      "direccion", "intensidad", "evidencia", "confianza",
      "posicion_origen", "posicion_relacion", "posicion_destino"
    )))
  }

  filas <- lapply(seq_len(nrow(relaciones)), function(i) {
    r <- relaciones[i, , drop = FALSE]
    cl <- clasificar_transformacion_textual_ds(
      r$origen, r$relacion, r$destino, .adtr_textual_col(r, "tipo_relacion", NA_character_)
    )
    data.frame(
      id_transformacion = paste0("T", i),
      id_relacion = .adtr_textual_col(r, "id_relacion", paste0("R", i)),
      origen = r$origen,
      operador = r$relacion,
      destino = r$destino,
      tipo_relacion_udtmt = .adtr_textual_col(r, "tipo_relacion", NA_character_),
      tipo_transformacion_adtr = cl$tipo_transformacion_adtr,
      fase_adtr = cl$fase_adtr,
      direccion = cl$direccion,
      intensidad = cl$intensidad,
      evidencia = .adtr_textual_col(r, "evidencia", paste(r$origen, r$relacion, r$destino)),
      confianza = .adtr_textual_col(r, "confianza", "media"),
      posicion_origen = .adtr_textual_col(r, "posicion_origen", NA_real_),
      posicion_relacion = .adtr_textual_col(r, "posicion_relacion", NA_real_),
      posicion_destino = .adtr_textual_col(r, "posicion_destino", NA_real_),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, filas)
}
