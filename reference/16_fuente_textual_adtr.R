
#' Extraer relaciones textuales simples como respaldo interno
#'
#' Funcion interna de respaldo. Se usa cuando UDT-MT no puede construir una
#' fuente textual durante pruebas o ejecuciones locales. No reemplaza a UDT-MT;
#' solo permite conservar el flujo ADTR con patrones semanticos minimos y
#' trazables.
#'
#' @param texto Fuente textual.
#' @return Data frame relacional minimo.
.adtr_textual_extraer_relaciones_texto_simple <- function(texto) {
  txt <- paste(.adtr_textual_chr(texto), collapse = " ")
  norm <- .adtr_textual_norm(txt)
  rels <- list()
  agregar <- function(origen, relacion, destino, tipo_relacion = "relacion_semantica", evidencia = NULL) {
    rels[[length(rels) + 1L]] <<- data.frame(
      origen = origen,
      relacion = relacion,
      destino = destino,
      tipo_relacion = tipo_relacion,
      evidencia = if (is.null(evidencia)) paste(origen, relacion, destino) else evidencia,
      stringsAsFactors = FALSE
    )
  }

  if (grepl("perdida.*aumenta.*control", norm) || grepl("perdida_aumenta", norm)) {
    agregar("perdida", "aumenta", "control", "causa_apoya", "perdida aumenta porque el control")
  }
  if (grepl("control.*falla", norm) || grepl("control_falla", norm)) {
    agregar("control", "falla", "estado_falla", "relacion_semantica", "control falla estado_falla")
  }
  if (grepl("revision.*activa.*estrategia", norm) || grepl("revision_activa", norm)) {
    agregar("revision", "activa", "estrategia", "activa", "revision activa una nueva estrategia")
  }
  if (grepl("nueva_estrategia|estrategia_nueva", norm)) {
    agregar("estrategia", "modula", "nueva", "modula", "estrategia modula nueva")
  }
  if (grepl("ajuste.*reduce.*error", norm) || grepl("ajuste_reduce", norm)) {
    agregar("ajuste", "reduce", "error", "transforma", "ajuste reduce el error")
  }
  if (grepl("ajuste.*mejora.*trayectoria", norm) || grepl("mejora.*trayectoria", norm)) {
    agregar("ajuste", "mejora", "trayectoria", "sostiene", "ajuste mejora la trayectoria")
  }
  if (grepl("evidencia.*confirma.*transformacion", norm) || grepl("evidencia_confirma", norm)) {
    agregar("evidencia", "confirma", "transformacion", "sostiene", "evidencia confirma transformacion")
  }
  if (grepl("transformacion.*estable", norm) || grepl("transformacion_estable", norm)) {
    agregar("transformacion", "modula", "estable", "modula", "transformacion modula estable")
  }

  if (!length(rels)) {
    return(.adtr_textual_df_vacio(c(
      "origen", "relacion", "destino", "tipo_relacion", "evidencia",
      "id_relacion", "confianza", "posicion_origen", "posicion_relacion", "posicion_destino"
    )))
  }
  out <- do.call(rbind, rels)
  out$id_relacion <- paste0("RT", seq_len(nrow(out)))
  out$confianza <- "respaldo_textual"
  out$posicion_origen <- seq_len(nrow(out))
  out$posicion_relacion <- seq_len(nrow(out))
  out$posicion_destino <- seq_len(nrow(out))
  out
}

#' Convertir matriz transformacional ADTR a relaciones UDT-MT compatibles
#'
#' Funcion interna usada por las rutinas de fuente textual. Convierte columnas
#' `operador` y `tipo_relacion_udtmt` a la estructura relacional esperada por
#' `construir_adtr_textual_ds()`.
#'
#' @param mt Matriz transformacional ADTR textual.
#' @return Data frame relacional.
.adtr_textual_mt_a_relaciones <- function(mt) {
  if (!is.data.frame(mt) || !nrow(mt)) {
    return(.adtr_textual_df_vacio(c(
      "origen", "relacion", "destino", "tipo_relacion", "evidencia",
      "id_relacion", "confianza", "posicion_origen", "posicion_relacion",
      "posicion_destino"
    )))
  }
  out <- data.frame(
    origen = .adtr_textual_chr(.adtr_textual_col(mt, "origen", NA_character_)),
    relacion = .adtr_textual_chr(.adtr_textual_col(mt, "operador", .adtr_textual_col(mt, "relacion", NA_character_))),
    destino = .adtr_textual_chr(.adtr_textual_col(mt, "destino", NA_character_)),
    tipo_relacion = .adtr_textual_chr(.adtr_textual_col(mt, "tipo_relacion_udtmt", .adtr_textual_col(mt, "tipo_relacion", "relacion_semantica"))),
    evidencia = .adtr_textual_chr(.adtr_textual_col(mt, "evidencia", NA_character_)),
    id_relacion = paste0("RF", seq_len(nrow(mt))),
    confianza = .adtr_textual_chr(.adtr_textual_col(mt, "confianza", "media")),
    posicion_origen = suppressWarnings(as.numeric(.adtr_textual_col(mt, "posicion_origen", seq_len(nrow(mt))))),
    posicion_relacion = suppressWarnings(as.numeric(.adtr_textual_col(mt, "posicion_relacion", seq_len(nrow(mt))))),
    posicion_destino = suppressWarnings(as.numeric(.adtr_textual_col(mt, "posicion_destino", seq_len(nrow(mt))))),
    stringsAsFactors = FALSE
  )
  extras <- c("fase_adtr", "tipo_transformacion_adtr", "nivel_focalizacion",
              "peso_focalizacion", "motivo_focalizacion")
  for (cl in extras) {
    if (cl %in% names(mt)) out[[cl]] <- .adtr_textual_col(mt, cl, NA_character_)
  }
  out
}


#' Ponderar focos de pregunta ADTR textual
#'
#' Identifica los focos referenciales de una pregunta y, si se proporciona una
#' fuente relacional o ADTR, calcula cuantas veces cada relacion cubre dichos
#' focos. Esta funcion permite distinguir entre nucleo validativo y nucleo
#' tematico cuando una pregunta no solo pide evidencia, sino evidencia sobre una
#' relacion especifica, por ejemplo: `ajuste mejora trayectoria`.
#'
#' @param pregunta Pregunta textual u objeto `pregunta_adtr_textual_ds`.
#' @param fuente Fuente opcional: objeto ADTR, matriz transformacional o data frame relacional.
#' @return Lista con focos, operadores, tabla de cobertura y lectura.
#' @export
ponderar_focos_pregunta_adtr_textual_ds <- function(pregunta, fuente = NULL) {
  pregunta_adtr <- if (inherits(pregunta, "pregunta_adtr_textual_ds")) {
    pregunta
  } else {
    construir_semantica_pregunta_adtr_textual_ds(as.character(pregunta)[1])
  }

  focos <- unique(.adtr_textual_norm(pregunta_adtr$focos_referenciales))
  focos <- focos[nzchar(focos)]
  operadores <- unique(.adtr_textual_norm(pregunta_adtr$operadores_esperados))
  operadores <- operadores[nzchar(operadores)]

  tabla <- .adtr_textual_df_vacio(c(
    "origen", "relacion", "destino", "fase_adtr", "tipo_transformacion_adtr",
    "n_focos_cubiertos", "focos_cubiertos", "cubre_operador_pregunta",
    "peso_foco", "tipo_foco"
  ))

  if (!is.null(fuente)) {
    mt <- NULL
    if (inherits(fuente, "adtr_textual_ds") && is.data.frame(fuente$matriz_transformacional)) {
      mt <- fuente$matriz_transformacional
    } else if (is.data.frame(fuente) && all(c("origen", "operador", "destino") %in% names(fuente))) {
      mt <- fuente
    } else if (is.data.frame(fuente) && all(c("origen", "relacion", "destino") %in% names(fuente))) {
      adtr_tmp <- try(construir_adtr_textual_ds(fuente), silent = TRUE)
      if (!inherits(adtr_tmp, "try-error")) mt <- adtr_tmp$matriz_transformacional
    }

    if (is.data.frame(mt) && nrow(mt)) {
      op <- .adtr_textual_norm(.adtr_textual_col(mt, "operador", .adtr_textual_col(mt, "relacion", "")))
      origen <- .adtr_textual_norm(.adtr_textual_col(mt, "origen", ""))
      destino <- .adtr_textual_norm(.adtr_textual_col(mt, "destino", ""))
      fase <- .adtr_textual_norm(.adtr_textual_col(mt, "fase_adtr", ""))
      tipo <- .adtr_textual_norm(.adtr_textual_col(mt, "tipo_transformacion_adtr", ""))

      cubiertos <- lapply(seq_len(nrow(mt)), function(i) {
        unique(c(origen[i], op[i], destino[i], fase[i], tipo[i])[c(origen[i], op[i], destino[i], fase[i], tipo[i]) %in% focos])
      })
      n_cub <- vapply(cubiertos, length, integer(1))
      cub_op <- op %in% focos | op %in% operadores
      peso <- pmin(1, (n_cub / max(1, min(3, length(focos)))) + ifelse(cub_op, 0.25, 0))
      tipo_foco <- ifelse(n_cub >= 2 | (n_cub >= 1 & cub_op), "tematico", "contextual")

      tabla <- data.frame(
        origen = .adtr_textual_chr(.adtr_textual_col(mt, "origen", "")),
        relacion = .adtr_textual_chr(.adtr_textual_col(mt, "operador", .adtr_textual_col(mt, "relacion", ""))),
        destino = .adtr_textual_chr(.adtr_textual_col(mt, "destino", "")),
        fase_adtr = .adtr_textual_chr(fase),
        tipo_transformacion_adtr = .adtr_textual_chr(tipo),
        n_focos_cubiertos = n_cub,
        focos_cubiertos = vapply(cubiertos, function(x) paste(x, collapse = ", "), character(1)),
        cubre_operador_pregunta = cub_op,
        peso_foco = round(peso, 3),
        tipo_foco = tipo_foco,
        stringsAsFactors = FALSE
      )
    }
  }

  lectura <- paste0(
    "La pregunta ADTR se interpreta como ", pregunta_adtr$intencion,
    " y contiene ", length(focos), " focos referenciales."
  )
  if (is.data.frame(tabla) && nrow(tabla)) {
    n_tematicas <- sum(tabla$tipo_foco == "tematico", na.rm = TRUE)
    lectura <- paste0(lectura, " En la fuente se detectan ", n_tematicas,
                      " relaciones con cobertura tematica de la pregunta.")
  }

  out <- list(
    arquitectura = "ADTRTextual DSNeuralRNAS",
    tipo = "ponderacion_focos_pregunta_adtr_textual",
    pregunta = pregunta_adtr,
    intencion = pregunta_adtr$intencion,
    focos = focos,
    operadores = operadores,
    tabla = tabla,
    lectura = lectura
  )
  class(out) <- c("ponderacion_focos_pregunta_adtr_textual_ds", class(out))
  out
}


.adtr_textual_marcar_nucleo_focalizacion <- function(mt, pregunta_adtr) {
  if (!is.data.frame(mt) || !nrow(mt)) return(mt)
  if (!inherits(pregunta_adtr, "pregunta_adtr_textual_ds")) {
    pregunta_adtr <- construir_semantica_pregunta_adtr_textual_ds(as.character(pregunta_adtr)[1])
  }

  intencion <- .adtr_textual_norm(pregunta_adtr$intencion)
  op <- .adtr_textual_norm(.adtr_textual_col(mt, "operador", .adtr_textual_col(mt, "relacion", "")))
  origen <- .adtr_textual_norm(.adtr_textual_col(mt, "origen", ""))
  destino <- .adtr_textual_norm(.adtr_textual_col(mt, "destino", ""))
  fase <- .adtr_textual_norm(.adtr_textual_col(mt, "fase_adtr", ""))
  tipo <- .adtr_textual_norm(.adtr_textual_col(mt, "tipo_transformacion_adtr", ""))
  udt <- .adtr_textual_norm(.adtr_textual_col(mt, "tipo_relacion_udtmt", ""))
  focos <- unique(.adtr_textual_norm(pregunta_adtr$focos_referenciales))
  focos <- focos[nzchar(focos)]
  foco_match <- vapply(seq_len(nrow(mt)), function(i) {
    length(unique(c(origen[i], op[i], destino[i], fase[i], tipo[i])[c(origen[i], op[i], destino[i], fase[i], tipo[i]) %in% focos]))
  }, integer(1))
  foco_tematico <- foco_match >= 2 | (foco_match >= 1 & op %in% focos)

  nucleo <- rep(FALSE, nrow(mt))
  motivo <- rep("relacion complementaria para la intencion", nrow(mt))

  if (intencion %in% c("validacion_adtr", "evidencia_adtr")) {
    nucleo <- op %in% c("confirma", "valida", "muestra", "sostiene", "evidencia") |
      fase %in% c("validacion", "estabilizacion") |
      tipo %in% c("validacion", "estabilizacion") |
      (origen == "evidencia" & destino == "transformacion") |
      (origen == "transformacion" & destino %in% c("estable", "estabilidad")) |
      foco_tematico
    motivo[nucleo & fase %in% c("validacion")] <- "nucleo de validacion de la respuesta"
    motivo[nucleo & fase %in% c("estabilizacion")] <- "nucleo de cierre estabilizado"
    motivo[nucleo & origen == "evidencia"] <- "nucleo evidencial de la pregunta"
    motivo[nucleo & origen == "transformacion" & destino %in% c("estable", "estabilidad")] <- "nucleo de estabilizacion de la transformacion"
    motivo[nucleo & foco_tematico & !(origen %in% c("evidencia", "transformacion"))] <- "nucleo tematico especifico de la pregunta"
  } else if (intencion %in% c("causalidad_adtr", "causalidad_transformacional")) {
    nucleo <- op %in% c("aumenta", "falla", "causa", "provoca", "genera", "produce", "deriva") |
      fase %in% c("problematizacion", "degradacion") |
      udt %in% c("causa_apoya") |
      tipo %in% c("tension", "incremento", "degradacion", "causalidad")
    motivo[nucleo & fase == "problematizacion"] <- "nucleo causal inicial"
    motivo[nucleo & fase == "degradacion"] <- "nucleo de condicion critica causal"
  } else if (intencion %in% c("trayectoria_adtr", "trayectoria_transformacional_estabilizada")) {
    nucleo <- rep(TRUE, nrow(mt))
    motivo[] <- "nucleo de trayectoria transformacional"
  } else if (intencion %in% c("transformacion_adtr")) {
    nucleo <- op %in% c("activa", "reduce", "disminuye", "mejora", "transforma", "confirma") |
      fase %in% c("activacion_correctiva", "transformacion_operativa", "mejora", "validacion", "estabilizacion") |
      tipo %in% c("activacion", "reduccion", "mejora", "validacion", "estabilizacion")
    motivo[nucleo] <- "nucleo de transformacion textual"
  } else {
    nucleo <- rep(TRUE, nrow(mt))
    motivo[] <- "nucleo por intencion general"
  }

  mt$nivel_focalizacion <- ifelse(nucleo, "nucleo", "complemento")
  mt$peso_focalizacion <- ifelse(nucleo, 1, 0.5)
  mt$motivo_focalizacion <- motivo
  mt
}

#' Clasificar relaciones focalizadas en nucleo y complemento
#'
#' Separa las relaciones focalizadas segun su peso para responder la pregunta
#' ADTR. El nucleo contiene las relaciones directamente necesarias para la
#' intencion; el complemento conserva relaciones utiles para ampliar contexto,
#' trayectoria o modulacion sin confundirlas con el centro de la respuesta.
#'
#' @param fuente Fuente ADTR, matriz transformacional o relaciones.
#' @param pregunta Pregunta textual u objeto `pregunta_adtr_textual_ds`.
#' @return Lista con relaciones nucleares, complementarias, todas y lectura.
#' @export
clasificar_focalizacion_adtr_textual_ds <- function(fuente, pregunta) {
  pregunta_adtr <- if (inherits(pregunta, "pregunta_adtr_textual_ds")) {
    pregunta
  } else {
    construir_semantica_pregunta_adtr_textual_ds(as.character(pregunta)[1])
  }
  mt <- filtrar_relaciones_por_intencion_adtr_textual_ds(
    fuente = fuente,
    pregunta = pregunta_adtr,
    devolver = "matriz"
  )
  mt <- .adtr_textual_marcar_nucleo_focalizacion(mt, pregunta_adtr)
  rel <- .adtr_textual_mt_a_relaciones(mt)
  nucleo <- rel[.adtr_textual_norm(.adtr_textual_col(rel, "nivel_focalizacion", "")) == "nucleo", , drop = FALSE]
  complemento <- rel[.adtr_textual_norm(.adtr_textual_col(rel, "nivel_focalizacion", "")) == "complemento", , drop = FALSE]
  rownames(nucleo) <- NULL
  rownames(complemento) <- NULL
  lectura <- paste0(
    "La focalizacion ADTR para la intencion ", pregunta_adtr$intencion,
    " distingue ", nrow(nucleo), " relaciones nucleares y ",
    nrow(complemento), " relaciones complementarias."
  )
  out <- list(
    arquitectura = "ADTRTextual DSNeuralRNAS",
    tipo = "focalizacion_nucleo_complemento_adtr_textual",
    intencion = pregunta_adtr$intencion,
    relaciones = rel,
    relaciones_nucleares = nucleo,
    relaciones_complementarias = complemento,
    n_nucleares = nrow(nucleo),
    n_complementarias = nrow(complemento),
    lectura = lectura
  )
  class(out) <- c("focalizacion_adtr_textual_ds", class(out))
  out
}

#' Filtrar relaciones por intencion ADTR textual
#'
#' Selecciona las relaciones mas pertinentes de una fuente segun la intencion
#' de la pregunta. Esta funcion evita comparar siempre toda la fuente con la
#' pregunta; permite focalizar, por ejemplo, relaciones causales cuando la
#' pregunta pregunta por causa, relaciones de validacion cuando pregunta por
#' evidencia, o toda la trayectoria cuando la pregunta pide trayectoria.
#'
#' @param fuente Objeto ADTR textual, matriz transformacional o relaciones.
#' @param pregunta Pregunta textual u objeto `pregunta_adtr_textual_ds`.
#' @param devolver Tipo de salida: `"relaciones"` o `"matriz"`.
#' @return Data frame focalizado.
#' @export
#'
#' @examples
#' rel <- data.frame(origen = "evidencia", relacion = "confirma", destino = "transformacion")
#' filtrar_relaciones_por_intencion_adtr_textual_ds(rel, "Que evidencia confirma la transformacion?")
filtrar_relaciones_por_intencion_adtr_textual_ds <- function(fuente,
                                                             pregunta,
                                                             devolver = c("relaciones", "matriz")) {
  devolver <- match.arg(devolver)
  pregunta_adtr <- if (inherits(pregunta, "pregunta_adtr_textual_ds")) {
    pregunta
  } else {
    construir_semantica_pregunta_adtr_textual_ds(as.character(pregunta)[1])
  }

  adtr <- if (inherits(fuente, "adtr_textual_ds")) {
    fuente
  } else if (is.data.frame(fuente) && all(c("origen", "operador", "destino") %in% names(fuente))) {
    tmp <- .adtr_textual_mt_a_relaciones(fuente)
    construir_adtr_textual_ds(tmp)
  } else {
    construir_semantica_fuente_adtr_textual_ds(fuente, pregunta = pregunta_adtr$pregunta)
  }

  mt <- adtr$matriz_transformacional
  if (!is.data.frame(mt) || !nrow(mt)) {
    return(if (devolver == "matriz") mt else .adtr_textual_mt_a_relaciones(mt))
  }

  intencion <- .adtr_textual_norm(pregunta_adtr$intencion)
  op <- .adtr_textual_norm(mt$operador)
  tipo <- .adtr_textual_norm(mt$tipo_transformacion_adtr)
  fase <- .adtr_textual_norm(mt$fase_adtr)
  udt <- .adtr_textual_norm(mt$tipo_relacion_udtmt)
  focos <- unique(.adtr_textual_norm(pregunta_adtr$focos_referenciales))
  focos <- focos[nzchar(focos)]
  foco_match <- vapply(seq_len(nrow(mt)), function(i) {
    length(unique(c(.adtr_textual_norm(mt$origen[i]), op[i], .adtr_textual_norm(mt$destino[i]), tipo[i], fase[i])[c(.adtr_textual_norm(mt$origen[i]), op[i], .adtr_textual_norm(mt$destino[i]), tipo[i], fase[i]) %in% focos]))
  }, integer(1))
  foco_tematico <- foco_match >= 2 | (foco_match >= 1 & op %in% focos)

  sel <- rep(FALSE, nrow(mt))
  if (intencion %in% c("validacion_adtr", "evidencia_adtr")) {
    sel <- op %in% c("confirma", "muestra", "sostiene", "valida", "evidencia", "modula") |
      tipo %in% c("validacion", "estabilizacion", "cualificacion") |
      fase %in% c("validacion", "estabilizacion", "modulacion") |
      foco_tematico
  } else if (intencion %in% c("causalidad_adtr", "causalidad_transformacional")) {
    sel <- op %in% c("aumenta", "falla", "causa", "provoca", "genera", "produce", "deriva", "activa") |
      tipo %in% c("tension", "incremento", "degradacion", "causalidad", "activacion") |
      fase %in% c("problematizacion", "degradacion", "activacion_correctiva") |
      udt %in% c("causa_apoya")
  } else if (intencion %in% c("trayectoria_adtr", "trayectoria_transformacional_estabilizada")) {
    sel <- rep(TRUE, nrow(mt))
  } else if (intencion %in% c("transformacion_adtr")) {
    sel <- op %in% c("activa", "reduce", "disminuye", "mejora", "transforma", "modula", "confirma") |
      tipo %in% c("activacion", "reduccion", "mejora", "validacion", "estabilizacion", "cualificacion") |
      fase %in% c("activacion_correctiva", "transformacion_operativa", "mejora", "validacion", "estabilizacion", "modulacion")
  } else if (intencion %in% c("contraste_adtr")) {
    sel <- op %in% c("altera", "persiste", "falla", "mejora", "reduce", "modula") |
      tipo %in% c("alteracion", "persistencia", "degradacion", "mejora", "reduccion")
  } else {
    sel <- rep(TRUE, nrow(mt))
  }

  focal <- mt[sel, , drop = FALSE]
  if (!nrow(focal)) focal <- mt
  focal <- .adtr_textual_marcar_nucleo_focalizacion(focal, pregunta_adtr)
  rownames(focal) <- NULL
  if (devolver == "matriz") focal else .adtr_textual_mt_a_relaciones(focal)
}

.adtr_textual_comparar_pregunta_fuente_focalizada <- function(pregunta_adtr, adtr_focalizado) {
  if (!inherits(pregunta_adtr, "pregunta_adtr_textual_ds")) {
    pregunta_adtr <- construir_semantica_pregunta_adtr_textual_ds(as.character(pregunta_adtr)[1])
  }
  if (!inherits(adtr_focalizado, "adtr_textual_ds")) {
    adtr_focalizado <- construir_semantica_fuente_adtr_textual_ds(adtr_focalizado)
  }

  mt <- adtr_focalizado$matriz_transformacional
  if (!is.data.frame(mt) || !nrow(mt)) {
    return(list(
      arquitectura = "ADTRTextual DSNeuralRNAS",
      tipo = "comparacion_pregunta_fuente_focalizada_adtr_textual",
      intencion_pregunta = pregunta_adtr$intencion,
      indice_pertinencia = 0,
      pertinencia = "sin_relaciones",
      relaciones_focalizadas = 0,
      cobertura_operadores = 0,
      cobertura_fases = 0,
      lectura = "No se identificaron relaciones focalizadas para contrastar la pregunta con la fuente."
    ))
  }

  operadores <- .adtr_textual_norm(pregunta_adtr$operadores_esperados)
  operadores <- operadores[nzchar(operadores)]
  op_mt <- .adtr_textual_norm(mt$operador)
  tipo <- .adtr_textual_norm(mt$tipo_transformacion_adtr)
  fase <- .adtr_textual_norm(mt$fase_adtr)

  operadores_cubiertos <- if (length(operadores)) operadores[operadores %in% c(op_mt, tipo, fase)] else character()
  cobertura_operadores <- if (length(operadores)) length(unique(operadores_cubiertos)) / length(unique(operadores)) else 1

  intencion <- .adtr_textual_norm(pregunta_adtr$intencion)
  fases_esperadas <- switch(
    intencion,
    validacion_adtr = c("validacion", "estabilizacion"),
    evidencia_adtr = c("validacion"),
    causalidad_adtr = c("problematizacion", "degradacion"),
    trayectoria_adtr = c("problematizacion", "degradacion", "activacion_correctiva", "transformacion_operativa", "mejora", "validacion", "estabilizacion"),
    transformacion_adtr = c("activacion_correctiva", "transformacion_operativa", "mejora", "validacion", "estabilizacion"),
    contraste_adtr = c("degradacion", "tension_transformacional", "persistencia", "mejora"),
    character()
  )
  fases_cubiertas <- if (length(fases_esperadas)) fases_esperadas[fases_esperadas %in% fase] else unique(fase)
  cobertura_fases <- if (length(fases_esperadas)) length(unique(fases_cubiertas)) / length(unique(fases_esperadas)) else 1
  presencia_relaciones <- if (nrow(mt) > 0) 1 else 0
  indice <- mean(c(presencia_relaciones, cobertura_operadores, cobertura_fases))

  pertinencia <- if (indice >= 0.75) {
    "alta"
  } else if (indice >= 0.40) {
    "media"
  } else {
    "baja"
  }

  lectura <- paste0(
    "La fuente focalizada presenta pertinencia ", pertinencia,
    " para la intencion ", pregunta_adtr$intencion,
    ". Relaciones focalizadas: ", nrow(mt),
    "; cobertura de operadores: ", round(cobertura_operadores, 3),
    "; cobertura de fases esperadas: ", round(cobertura_fases, 3), "."
  )

  list(
    arquitectura = "ADTRTextual DSNeuralRNAS",
    tipo = "comparacion_pregunta_fuente_focalizada_adtr_textual",
    intencion_pregunta = pregunta_adtr$intencion,
    operadores_esperados = operadores,
    operadores_cubiertos = unique(operadores_cubiertos),
    fases_esperadas = fases_esperadas,
    fases_cubiertas = unique(fases_cubiertas),
    indice_pertinencia = indice,
    pertinencia = pertinencia,
    relaciones_focalizadas = nrow(mt),
    cobertura_operadores = cobertura_operadores,
    cobertura_fases = cobertura_fases,
    lectura = lectura
  )
}

#' Analizar una fuente textual desde ADTR
#'
#' Ejecuta el flujo integrado para una pregunta y una fuente textual completa:
#' construye la semantica de la pregunta, analiza la fuente con UDT-MT,
#' construye ADTR textual, focaliza relaciones segun la intencion, compara la
#' fuente focalizada con la pregunta y, si se proporciona una respuesta, evalua
#' su suficiencia y genera una respuesta mejorada. Si no se proporciona
#' respuesta, usa las relaciones focalizadas como base de respuesta sugerida.
#'
#' @param pregunta Texto de pregunta.
#' @param fuente_textual Texto fuente, matriz relacional u objeto ADTR.
#' @param respuesta Respuesta opcional como texto, matriz relacional u objeto ADTR.
#' @param diccionarios Diccionarios PLN/UDTMT opcionales.
#' @param estilo Estilo para la respuesta mejorada: `"natural"` o `"trazable"`.
#' @return Lista de clase `analisis_fuente_textual_adtr_ds`.
#' @export
#'
#' @examples
#' fuente <- "La evidencia confirma una transformacion estable."
#' analizar_fuente_textual_adtr_ds("Que evidencia confirma la transformacion estable?", fuente)
analizar_fuente_textual_adtr_ds <- function(pregunta,
                                            fuente_textual,
                                            respuesta = NULL,
                                            diccionarios = NULL,
                                            estilo = c("natural", "trazable")) {
  estilo <- match.arg(estilo)
  pregunta_adtr <- construir_semantica_pregunta_adtr_textual_ds(pregunta)

  fuente_udtmt <- NULL
  if (is.character(fuente_textual) && length(fuente_textual) && requireNamespace("UDTMT.DSNeuralRNAS", quietly = TRUE)) {
    fuente_udtmt <- try(
      UDTMT.DSNeuralRNAS::crear_udtmt_ds(
        texto = paste(fuente_textual, collapse = " "),
        pregunta = pregunta,
        diccionarios = diccionarios
      ),
      silent = TRUE
    )
    if (inherits(fuente_udtmt, "try-error")) fuente_udtmt <- NULL
  }

  entrada_fuente <- if (!is.null(fuente_udtmt)) fuente_udtmt else fuente_textual
  fuente_adtr <- try(
    construir_semantica_fuente_adtr_textual_ds(
      entrada_fuente,
      pregunta = pregunta,
      diccionarios = diccionarios
    ),
    silent = TRUE
  )
  if (inherits(fuente_adtr, "try-error") && is.character(fuente_textual)) {
    rel_fallback <- .adtr_textual_extraer_relaciones_texto_simple(fuente_textual)
    fuente_adtr <- construir_semantica_fuente_adtr_textual_ds(
      rel_fallback,
      pregunta = pregunta,
      diccionarios = diccionarios
    )
    fuente_adtr$fuente_respaldo <- "extraccion_textual_simple"
  }
  if (inherits(fuente_adtr, "try-error")) {
    stop("No fue posible construir ADTR textual desde la fuente proporcionada.", call. = FALSE)
  }

  focalizacion <- clasificar_focalizacion_adtr_textual_ds(
    fuente = fuente_adtr,
    pregunta = pregunta_adtr
  )
  relaciones_focalizadas <- focalizacion$relaciones
  relaciones_nucleares <- focalizacion$relaciones_nucleares
  relaciones_complementarias <- focalizacion$relaciones_complementarias
  fuente_focalizada_adtr <- construir_adtr_textual_ds(relaciones_focalizadas)
  fuente_focalizada_adtr$tipo_semantica <- "fuente_focalizada_adtr_textual"

  comparacion_fuente <- .adtr_textual_comparar_pregunta_fuente_focalizada(
    pregunta_adtr,
    fuente_focalizada_adtr
  )

  respuesta_base <- if (is.null(respuesta)) relaciones_focalizadas else respuesta
  analisis_respuesta <- analizar_fuente_respuesta_adtr_textual_ds(
    pregunta = pregunta,
    fuente = relaciones_focalizadas,
    respuesta = respuesta_base,
    diccionarios = diccionarios
  )
  suficiencia_respuesta <- clasificar_suficiencia_respuesta_adtr_textual_ds(
    pregunta = pregunta_adtr,
    respuesta = respuesta_base,
    diccionarios = diccionarios
  )
  recomendaciones <- recomendar_mejora_respuesta_adtr_textual_ds(
    pregunta = pregunta_adtr,
    respuesta = respuesta_base,
    diccionarios = diccionarios
  )
  respuesta_mejorada <- construir_respuesta_mejorada_adtr_textual_ds(
    pregunta = pregunta_adtr,
    respuesta = respuesta_base,
    referencia = fuente_adtr,
    diccionarios = diccionarios,
    estilo = estilo
  )

  lectura <- paste0(
    "El analisis de fuente textual ADTR interpreta la pregunta como ", pregunta_adtr$intencion,
    ". La fuente presenta regimen dominante: ", fuente_adtr$regimen_dominante,
    ". La focalizacion por intencion recupera ", nrow(relaciones_focalizadas),
    " relaciones pertinentes: ", nrow(relaciones_nucleares), " nucleares y ",
    nrow(relaciones_complementarias), " complementarias. La pertinencia de la fuente focalizada es ", comparacion_fuente$pertinencia,
    " y la respuesta se clasifica como ", suficiencia_respuesta$nivel_respuesta, "."
  )

  out <- list(
    arquitectura = "ADTRTextual DSNeuralRNAS",
    tipo = "analisis_fuente_textual_adtr",
    pregunta = pregunta_adtr,
    fuente_udtmt = fuente_udtmt,
    fuente_adtr = fuente_adtr,
    relaciones_fuente = fuente_adtr$relaciones_udtmt,
    focalizacion = focalizacion,
    relaciones_focalizadas = relaciones_focalizadas,
    relaciones_nucleares = relaciones_nucleares,
    relaciones_complementarias = relaciones_complementarias,
    fuente_focalizada_adtr = fuente_focalizada_adtr,
    comparacion_fuente_focalizada = comparacion_fuente,
    analisis_respuesta = analisis_respuesta,
    suficiencia_respuesta = suficiencia_respuesta,
    recomendaciones = recomendaciones,
    respuesta_mejorada = respuesta_mejorada,
    lectura = lectura
  )
  class(out) <- c("analisis_fuente_textual_adtr_ds", class(out))
  out
}
