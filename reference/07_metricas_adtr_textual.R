#' Calcular metricas ADTR textuales
#'
#' Calcula metricas simples y trazables para la lectura ADTR textual.
#'
#' @param puntos_referenciales Data frame de puntos referenciales.
#' @param matriz_transformacional Data frame de matriz transformacional.
#' @param regimen Resultado de `identificar_regimen_textual_adtr_ds()`.
#' @return Lista de metricas ADTR textuales.
#' @export
#'
#' @examples
#' calcular_metricas_adtr_textual_ds(data.frame(punto = "a"), data.frame(tipo_transformacion_adtr = "validacion"), list(regimen_dominante = "validado"))
calcular_metricas_adtr_textual_ds <- function(puntos_referenciales, matriz_transformacional, regimen) {
  pr <- puntos_referenciales
  mt <- matriz_transformacional
  tipos <- if (is.data.frame(mt)) .adtr_textual_norm(.adtr_textual_col(mt, "tipo_transformacion_adtr", "")) else character()

  n_trans <- if (is.data.frame(mt)) nrow(mt) else 0L
  n_puntos <- if (is.data.frame(pr)) nrow(pr) else 0L
  n_mod <- sum(tipos %in% c("cualificacion", "estabilizacion"), na.rm = TRUE)
  n_val <- sum(tipos %in% c("validacion"), na.rm = TRUE)
  n_corr <- sum(tipos %in% c("activacion", "reduccion", "mejora"), na.rm = TRUE)

  indice_trazabilidad <- if (n_trans > 0) {
    ev <- .adtr_textual_col(mt, "evidencia", "")
    round(mean(nzchar(ev)), 3)
  } else 0

  indice_estabilizacion <- if (n_trans > 0) round(sum(tipos == "estabilizacion") / n_trans, 3) else 0
  indice_transformacional <- if (n_trans > 0) round(sum(tipos %in% c("activacion", "reduccion", "mejora", "validacion", "estabilizacion")) / n_trans, 3) else 0

  list(
    n_puntos_referenciales = n_puntos,
    n_transformaciones = n_trans,
    n_modulaciones = n_mod,
    n_transformaciones_correctivas = n_corr,
    n_relaciones_validacion = n_val,
    indice_trazabilidad = indice_trazabilidad,
    indice_estabilizacion = indice_estabilizacion,
    indice_transformacional = indice_transformacional,
    regimen_dominante = if (!is.null(regimen$regimen_dominante)) regimen$regimen_dominante else NA_character_
  )
}
