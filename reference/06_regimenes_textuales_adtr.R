#' Identificar regimen textual ADTR
#'
#' Identifica el regimen dominante de un texto a partir de su trayectoria y
#' matriz transformacional.
#'
#' @param trayectoria Data frame de trayectoria ADTR.
#' @param matriz_transformacional Data frame de matriz transformacional.
#' @return Lista con regimen dominante y tabla de regimenes.
#' @export
#'
#' @examples
#' mt <- data.frame(tipo_transformacion_adtr = c("validacion", "estabilizacion"), evidencia = c("a", "b"))
#' tr <- data.frame(fase_adtr = c("validacion", "estabilizacion"))
#' identificar_regimen_textual_adtr_ds(tr, mt)
identificar_regimen_textual_adtr_ds <- function(trayectoria, matriz_transformacional) {
  mt <- matriz_transformacional
  if (!is.data.frame(mt) || !nrow(mt)) {
    return(list(regimen_dominante = "sin_regimen", regimenes = data.frame()))
  }

  tipos <- .adtr_textual_norm(.adtr_textual_col(mt, "tipo_transformacion_adtr", "relacion"))
  fases <- .adtr_textual_norm(.adtr_textual_col(mt, "fase_adtr", "relacionamiento"))

  regimen <- character(length(tipos))
  regimen[tipos %in% c("tension", "incremento", "alteracion")] <- "regimen_tension"
  regimen[tipos %in% c("degradacion")] <- "regimen_falla"
  regimen[tipos %in% c("activacion")] <- "regimen_activacion"
  regimen[tipos %in% c("reduccion", "mejora")] <- "regimen_transformacion"
  regimen[tipos %in% c("validacion")] <- "regimen_validacion"
  regimen[tipos %in% c("estabilizacion")] <- "regimen_estabilizacion"
  regimen[!nzchar(regimen)] <- "regimen_relacional"

  tab <- as.data.frame(table(regimen), stringsAsFactors = FALSE)
  names(tab) <- c("regimen", "n")
  tab$peso <- round(tab$n / sum(tab$n), 3)
  tab$evidencias <- vapply(tab$regimen, function(rg) {
    .adtr_textual_pegar_unicos(mt$evidencia[regimen == rg], sep = " | ")
  }, character(1))
  tab$lectura <- paste0("El ", tab$regimen, " aparece con peso ", tab$peso, ".")

  tiene_validacion <- any(regimen == "regimen_validacion")
  tiene_estabilizacion <- any(regimen == "regimen_estabilizacion")
  tiene_transformacion <- any(regimen == "regimen_transformacion")
  tiene_falla <- any(regimen == "regimen_falla")

  dominante <- if (tiene_validacion && tiene_estabilizacion) {
    "transformacion_estabilizada"
  } else if (tiene_transformacion && tiene_validacion) {
    "transformacion_validada"
  } else if (tiene_falla && tiene_transformacion) {
    "correccion_transformacional"
  } else {
    tab$regimen[which.max(tab$n)]
  }

  list(regimen_dominante = dominante, regimenes = tab[order(-tab$n, tab$regimen), , drop = FALSE])
}
