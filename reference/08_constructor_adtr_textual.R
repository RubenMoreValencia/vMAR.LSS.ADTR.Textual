#' Construir objeto ADTR textual
#'
#' Ejecuta el flujo completo ADTR textual a partir de un objeto UDT-MT o una
#' matriz relacional.
#'
#' @param u Objeto UDT-MT o data frame de relaciones.
#' @return Lista de clase `adtr_textual_ds`.
#' @export
#'
#' @examples
#' rel <- data.frame(
#'   origen = c("evidencia", "transformacion"),
#'   relacion = c("confirma", "modula"),
#'   destino = c("transformacion", "estable"),
#'   tipo_relacion = c("sostiene", "modula"),
#'   evidencia = c("evidencia confirma transformacion", "transformacion modula estable"),
#'   stringsAsFactors = FALSE
#' )
#' adtr <- construir_adtr_textual_ds(rel)
#' resumir_adtr_textual_ds(adtr)
construir_adtr_textual_ds <- function(u) {
  relaciones <- extraer_relaciones_udtmt_adtr_textual_ds(u)
  puntos <- construir_puntos_referenciales_textuales_ds(relaciones)
  matriz <- construir_matriz_transformacional_textual_ds(relaciones)
  trayectoria <- construir_trayectoria_adtr_textual_ds(matriz)
  regimen <- identificar_regimen_textual_adtr_ds(trayectoria, matriz)
  metricas <- calcular_metricas_adtr_textual_ds(puntos, matriz, regimen)

  texto <- NA_character_
  pregunta <- NA_character_
  intencion <- NA_character_
  if (!is.data.frame(u) && requireNamespace("UDTMT.DSNeuralRNAS", quietly = TRUE)) {
    resumen <- try(UDTMT.DSNeuralRNAS::resumir_udtmt_ds(u), silent = TRUE)
    if (!inherits(resumen, "try-error") && is.list(resumen)) {
      texto <- .adtr_textual_primer_no_na(resumen$texto, resumen$texto_original)
      pregunta <- .adtr_textual_primer_no_na(resumen$pregunta)
      intencion <- .adtr_textual_primer_no_na(resumen$intencion)
    }
  }

  intencion <- inferir_intencion_adtr_textual_ds(matriz, regimen, pregunta, intencion)
  lectura <- construir_lectura_adtr_textual_ds(matriz, regimen, metricas, intencion = intencion)

  out <- list(
    arquitectura = "ADTRTextual DSNeuralRNAS",
    texto = texto,
    pregunta = pregunta,
    intencion = intencion,
    relaciones_udtmt = relaciones,
    puntos_referenciales = puntos,
    matriz_transformacional = matriz,
    trayectoria_adtr = trayectoria,
    regimenes_textuales = regimen$regimenes,
    regimen_dominante = regimen$regimen_dominante,
    lectura_adtr = lectura,
    metricas_adtr = metricas,
    trazabilidad = matriz[, c("id_transformacion", "origen", "operador", "destino", "evidencia", "confianza"), drop = FALSE]
  )
  class(out) <- c("adtr_textual_ds", class(out))
  out
}

#' Inferir intencion ADTR textual
#'
#' Recupera o infiere la intencion interpretativa de un objeto ADTR textual.
#' La funcion prioriza una intencion ya existente. Si no existe, revisa la
#' pregunta y, finalmente, la matriz transformacional y el regimen dominante.
#'
#' @param matriz_transformacional Matriz transformacional ADTR textual.
#' @param regimen Regimen textual calculado.
#' @param pregunta Pregunta original, si existe.
#' @param intencion_previa Intencion heredada desde UDT-MT, si existe.
#' @return Cadena con la intencion ADTR inferida.
#' @export
#'
#' @examples
#' rel <- data.frame(origen = "evidencia", relacion = "confirma", destino = "transformacion")
#' adtr <- construir_adtr_textual_ds(rel)
#' inferir_intencion_adtr_textual_ds(adtr$matriz_transformacional, list(regimen_dominante = adtr$regimen_dominante))
inferir_intencion_adtr_textual_ds <- function(matriz_transformacional,
                                               regimen = NULL,
                                               pregunta = NA_character_,
                                               intencion_previa = NA_character_) {
  if (length(intencion_previa) && !is.na(intencion_previa[1]) && nzchar(as.character(intencion_previa[1]))) {
    return(as.character(intencion_previa[1]))
  }

  p <- .adtr_textual_norm(pregunta)
  if (nzchar(p)) {
    if (grepl("causa|causal|porque|origen", p)) return("causalidad_adtr")
    if (grepl("contraste|oposicion|aunque|pero|sin_embargo", p)) return("contraste_adtr")
    if (grepl("trayectoria|secuencia|camino|evolucion", p)) return("trayectoria_adtr")
    if (grepl("evidencia|sostiene|confirma|muestra", p)) return("evidencia_adtr")
    if (grepl("relacion|relaciones|estructura", p)) return("relaciones_adtr")
    if (grepl("cambia|cambio|transformacion|transforma", p)) return("transformacion_adtr")
  }

  mt <- matriz_transformacional
  if (!is.data.frame(mt) || !nrow(mt)) return("relaciones_adtr")
  tipos <- .adtr_textual_norm(mt$tipo_transformacion_adtr)
  fases <- .adtr_textual_norm(mt$fase_adtr)
  reg <- NA_character_
  if (is.list(regimen) && !is.null(regimen$regimen_dominante)) reg <- .adtr_textual_norm(regimen$regimen_dominante)

  if (!is.na(reg) && reg == "transformacion_estabilizada") return("trayectoria_transformacional_estabilizada")
  if (any(tipos %in% c("validacion"), na.rm = TRUE) && any(tipos %in% c("estabilizacion"), na.rm = TRUE)) {
    return("trayectoria_transformacional_estabilizada")
  }
  if (any(tipos %in% c("validacion"), na.rm = TRUE)) return("evidencia_adtr")
  if (any(fases %in% c("problematizacion", "degradacion"), na.rm = TRUE)) return("causalidad_transformacional")
  if (any(fases %in% c("transformacion_operativa", "mejora"), na.rm = TRUE)) return("transformacion_adtr")
  "relaciones_adtr"
}

#' Construir lectura ADTR textual
#'
#' Genera una lectura narrativa breve a partir de la matriz y el regimen ADTR.
#'
#' @param matriz_transformacional Matriz transformacional.
#' @param regimen Regimen textual.
#' @param metricas Metricas ADTR.
#' @param intencion Intencion ADTR textual inferida o heredada.
#' @return Cadena de texto con lectura ADTR.
#' @export
construir_lectura_adtr_textual_ds <- function(matriz_transformacional,
                                               regimen,
                                               metricas = NULL,
                                               intencion = NA_character_) {
  mt <- matriz_transformacional
  if (!is.data.frame(mt) || !nrow(mt)) return("No se identificaron transformaciones ADTR textuales.")

  dominante <- if (!is.null(regimen$regimen_dominante)) regimen$regimen_dominante else "regimen_no_definido"
  fases <- unique(mt$fase_adtr)
  relaciones <- paste0(mt$origen, " --", mt$operador, "--> ", mt$destino)

  fila_por_tipo <- function(tipos) {
    ix <- which(.adtr_textual_norm(mt$tipo_transformacion_adtr) %in% tipos)
    if (length(ix)) mt[ix[1], , drop = FALSE] else mt[0, , drop = FALSE]
  }
  leer_rel <- function(r) {
    if (!is.data.frame(r) || !nrow(r)) return(NA_character_)
    paste0(r$origen[1], " ", r$operador[1], " ", r$destino[1])
  }

  tension <- leer_rel(fila_por_tipo(c("tension", "incremento", "causalidad")))
  falla <- leer_rel(fila_por_tipo(c("degradacion")))
  activacion <- leer_rel(fila_por_tipo(c("activacion")))
  reduccion <- leer_rel(fila_por_tipo(c("reduccion")))
  mejora <- leer_rel(fila_por_tipo(c("mejora")))
  validacion <- leer_rel(fila_por_tipo(c("validacion")))
  estabilizacion <- leer_rel(fila_por_tipo(c("estabilizacion")))

  partes <- character()
  partes <- c(partes, paste0(
    "El texto presenta una trayectoria ADTR con regimen dominante: ", dominante, "."
  ))
  if (!is.na(intencion) && nzchar(intencion)) {
    partes <- c(partes, paste0("La intencion interpretativa se orienta a: ", intencion, "."))
  }
  if (!is.na(tension)) {
    partes <- c(partes, paste0("La lectura inicia con una tension o problematizacion: ", tension, "."))
  }
  if (!is.na(falla)) {
    partes <- c(partes, paste0("Luego se identifica una degradacion o condicion critica: ", falla, "."))
  }
  if (!is.na(activacion)) {
    partes <- c(partes, paste0("Despues aparece una respuesta correctiva o activadora: ", activacion, "."))
  }
  if (!is.na(reduccion) || !is.na(mejora)) {
    movs <- paste(c(reduccion, mejora)[!is.na(c(reduccion, mejora))], collapse = "; ")
    partes <- c(partes, paste0("En la fase operativa, el texto expresa cambio transformacional: ", movs, "."))
  }
  if (!is.na(validacion)) {
    partes <- c(partes, paste0("La evidencia cumple una funcion de validacion: ", validacion, "."))
  }
  if (!is.na(estabilizacion)) {
    partes <- c(partes, paste0("El cierre de la trayectoria se interpreta como estabilizacion: ", estabilizacion, "."))
  }

  partes <- c(partes, paste0(
    "Las fases observadas son: ", paste(fases, collapse = " -> "), "."
  ))
  partes <- c(partes, paste0(
    "Relaciones transformacionales principales: ", paste(relaciones, collapse = " | "), "."
  ))
  paste(partes, collapse = " ")
}
