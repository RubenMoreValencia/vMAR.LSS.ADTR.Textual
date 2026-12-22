#' Construir puntos referenciales textuales
#'
#' Convierte los origenes y destinos de la matriz relacional UDT-MT en nodos
#' referenciales para lectura ADTR.
#'
#' @param relaciones Data frame de relaciones UDT-MT.
#' @return Data frame de puntos referenciales.
#' @export
#'
#' @examples
#' rel <- data.frame(origen = "evidencia", relacion = "confirma", destino = "transformacion")
#' construir_puntos_referenciales_textuales_ds(rel)
construir_puntos_referenciales_textuales_ds <- function(relaciones) {
  relaciones <- extraer_relaciones_udtmt_adtr_textual_ds(relaciones)
  if (!nrow(relaciones)) {
    return(.adtr_textual_df_vacio(c(
      "id_punto", "punto", "tipo_punto", "rol_adtr", "frecuencia",
      "posicion_min", "posicion_max", "peso_referencial", "evidencia"
    )))
  }

  origenes <- data.frame(
    punto = relaciones$origen,
    rol_base = "origen",
    posicion = suppressWarnings(as.numeric(relaciones$posicion_origen)),
    evidencia = relaciones$evidencia,
    stringsAsFactors = FALSE
  )
  destinos <- data.frame(
    punto = relaciones$destino,
    rol_base = "destino",
    posicion = suppressWarnings(as.numeric(relaciones$posicion_destino)),
    evidencia = relaciones$evidencia,
    stringsAsFactors = FALSE
  )
  nodos <- rbind(origenes, destinos)
  nodos <- nodos[nzchar(nodos$punto), , drop = FALSE]

  puntos <- unique(nodos$punto)
  out <- lapply(seq_along(puntos), function(i) {
    p <- puntos[i]
    sub <- nodos[nodos$punto == p, , drop = FALSE]
    rel_o <- relaciones[relaciones$origen == p, , drop = FALSE]
    rel_d <- relaciones[relaciones$destino == p, , drop = FALSE]
    rol <- .clasificar_rol_punto_adtr_textual(p, rel_o, rel_d)
    pos <- sub$posicion
    data.frame(
      id_punto = paste0("P", i),
      punto = p,
      tipo_punto = rol$tipo_punto,
      rol_adtr = rol$rol_adtr,
      frecuencia = nrow(sub),
      posicion_min = suppressWarnings(min(pos, na.rm = TRUE)),
      posicion_max = suppressWarnings(max(pos, na.rm = TRUE)),
      peso_referencial = round(1 + log1p(nrow(sub)) + rol$peso_extra, 3),
      evidencia = .adtr_textual_pegar_unicos(sub$evidencia, sep = " | "),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, out)
  out$posicion_min[is.infinite(out$posicion_min)] <- NA_real_
  out$posicion_max[is.infinite(out$posicion_max)] <- NA_real_
  out[order(out$posicion_min, out$id_punto), , drop = FALSE]
}

.clasificar_rol_punto_adtr_textual <- function(punto, rel_o, rel_d) {
  p <- .adtr_textual_norm(punto)
  ops_o <- .adtr_textual_norm(.adtr_textual_col(rel_o, "relacion"))
  ops_d <- .adtr_textual_norm(.adtr_textual_col(rel_d, "relacion"))

  if (p %in% c("evidencia", "dato", "datos", "fuente", "indicador", "informe")) {
    return(list(tipo_punto = "soporte", rol_adtr = "origen_validacion", peso_extra = 0.5))
  }
  if (grepl("estado_falla|falla|error|perdida|riesgo|degradacion", p)) {
    return(list(tipo_punto = "estado_problema", rol_adtr = "condicion_critica", peso_extra = 0.4))
  }
  if (p %in% c("revision", "ajuste", "intervencion", "estrategia", "accion")) {
    return(list(tipo_punto = "accion_o_recurso", rol_adtr = "transformador", peso_extra = 0.4))
  }
  if (p %in% c("transformacion", "mejora", "trayectoria", "aprendizaje", "cambio")) {
    return(list(tipo_punto = "proceso_transformacional", rol_adtr = "destino_transformacional", peso_extra = 0.5))
  }
  if (p %in% c("estable", "nueva", "positivo", "sostenida", "emergente")) {
    return(list(tipo_punto = "modulador", rol_adtr = "cualidad", peso_extra = 0.2))
  }
  if (any(ops_o %in% c("modula")) || any(ops_d %in% c("modula"))) {
    return(list(tipo_punto = "punto_modulado", rol_adtr = "referencia_modulable", peso_extra = 0.2))
  }
  list(tipo_punto = "referente_textual", rol_adtr = "referencia", peso_extra = 0)
}
