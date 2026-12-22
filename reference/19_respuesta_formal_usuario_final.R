#' Generar respuesta semantica formal para usuario final
#'
#' Construye una respuesta textual limpia desde un analisis de fuente y
#' pregunta. La salida evita mencionar componentes internos de ADTRTextual y
#' privilegia una formulacion semantica directa, util para un usuario final.
#'
#' @param analisis Objeto devuelto por `analizar_fuente_textual_adtr_ds()`.
#' @param estilo_respuesta Estilo de respuesta: `"formal"`, `"breve"`,
#'   `"trazable"` o `"tecnica"`.
#' @return Cadena textual con respuesta final.
#' @keywords internal
.adtr_textual_generar_respuesta_formal_usuario_final <- function(analisis,
                                                                 estilo_respuesta = c("formal", "breve", "trazable", "tecnica")) {
  estilo_respuesta <- match.arg(estilo_respuesta)

  if (identical(estilo_respuesta, "tecnica")) {
    if (is.list(analisis$respuesta_mejorada) && !is.null(analisis$respuesta_mejorada$respuesta_mejorada)) {
      return(.adtr_textual_chr(analisis$respuesta_mejorada$respuesta_mejorada)[1])
    }
  }

  nucleo <- analisis$relaciones_nucleares
  complemento <- analisis$relaciones_complementarias
  mt <- NULL
  if (is.list(analisis$fuente_adtr) && is.data.frame(analisis$fuente_adtr$matriz_transformacional)) {
    mt <- analisis$fuente_adtr$matriz_transformacional
  }

  normalizar_rel <- function(x) {
    if (!is.data.frame(x) || !nrow(x)) {
      return(.adtr_textual_df_vacio(c("origen", "relacion", "destino", "fase_adtr", "evidencia")))
    }
    data.frame(
      origen = .adtr_textual_chr(.adtr_textual_col(x, "origen", "")),
      relacion = .adtr_textual_chr(.adtr_textual_col(x, "relacion", .adtr_textual_col(x, "operador", ""))),
      destino = .adtr_textual_chr(.adtr_textual_col(x, "destino", "")),
      fase_adtr = .adtr_textual_chr(.adtr_textual_col(x, "fase_adtr", "")),
      evidencia = .adtr_textual_chr(.adtr_textual_col(x, "evidencia", "")),
      stringsAsFactors = FALSE
    )
  }

  nucleo <- normalizar_rel(nucleo)
  complemento <- normalizar_rel(complemento)
  mt_rel <- normalizar_rel(mt)

  buscar <- function(df, origen = NULL, relacion = NULL, destino = NULL, fase = NULL) {
    if (!is.data.frame(df) || !nrow(df)) return(NULL)
    ok <- rep(TRUE, nrow(df))
    if (!is.null(origen)) ok <- ok & .adtr_textual_norm(df$origen) %in% .adtr_textual_norm(origen)
    if (!is.null(relacion)) ok <- ok & .adtr_textual_norm(df$relacion) %in% .adtr_textual_norm(relacion)
    if (!is.null(destino)) ok <- ok & .adtr_textual_norm(df$destino) %in% .adtr_textual_norm(destino)
    if (!is.null(fase)) ok <- ok & .adtr_textual_norm(df$fase_adtr) %in% .adtr_textual_norm(fase)
    out <- df[ok, , drop = FALSE]
    if (!nrow(out)) return(NULL)
    out[1, , drop = FALSE]
  }

  rel_a_texto <- function(r) {
    if (is.null(r) || !is.data.frame(r) || !nrow(r)) return(NA_character_)
    .adtr_textual_relacion_a_frase(r$origen[1], r$relacion[1], r$destino[1], estilo = "natural")
  }

  limpiar <- function(x) {
    x <- .adtr_textual_chr(x)[1]
    x <- gsub("\\bADTR\\b", "", x)
    x <- gsub("\\s+", " ", x)
    trimws(x)
  }

  r_mejora <- buscar(nucleo, relacion = "mejora")
  if (is.null(r_mejora)) r_mejora <- buscar(mt_rel, relacion = "mejora")

  r_reduce <- buscar(mt_rel, relacion = c("reduce", "disminuye"))
  r_valida <- buscar(nucleo, relacion = c("confirma", "muestra", "valida", "sostiene"), fase = "validacion")
  if (is.null(r_valida)) r_valida <- buscar(nucleo, relacion = c("confirma", "muestra", "valida", "sostiene"))
  if (is.null(r_valida)) r_valida <- buscar(mt_rel, relacion = c("confirma", "muestra", "valida", "sostiene"))

  r_estable <- buscar(nucleo, relacion = "modula", destino = c("estable", "estabilidad"))
  if (is.null(r_estable)) r_estable <- buscar(nucleo, fase = "estabilizacion")
  if (is.null(r_estable)) r_estable <- buscar(mt_rel, fase = "estabilizacion")

  frase_mejora <- rel_a_texto(r_mejora)
  frase_reduce <- rel_a_texto(r_reduce)
  frase_valida <- rel_a_texto(r_valida)
  frase_estable <- rel_a_texto(r_estable)

  partes <- character()

  if (!is.na(frase_mejora) && nzchar(frase_mejora)) {
    partes <- c(partes, paste0("La fuente confirma que ", frase_mejora, "."))
  } else if (!is.na(frase_valida) && nzchar(frase_valida)) {
    partes <- c(partes, paste0("La fuente sostiene la respuesta porque ", frase_valida, "."))
  } else {
    # Respaldo formal si no se encuentra una relacion nuclear clara.
    nuc_txt <- .adtr_textual_formatear_relaciones_ejecutivas(nucleo, max_n = 3L)
    if (length(nuc_txt)) {
      partes <- c(partes, paste0("La fuente permite responder a partir de estas relaciones centrales: ", paste(nuc_txt, collapse = "; "), "."))
    } else {
      return("La fuente no ofrece relaciones semanticas suficientes para construir una respuesta formal directa a la pregunta.")
    }
  }

  if (!is.na(frase_reduce) && nzchar(frase_reduce) && !identical(frase_reduce, frase_mejora)) {
    partes <- c(partes, paste0("Ademas, el texto indica que ", frase_reduce, ", por lo que la mejora se entiende como parte de una correccion del proceso."))
  }

  if (!is.na(frase_valida) && nzchar(frase_valida)) {
    partes <- c(partes, paste0("La afirmacion se sostiene con la evidencia textual: ", frase_valida, "."))
  }

  if (!is.na(frase_estable) && nzchar(frase_estable)) {
    partes <- c(partes, paste0("Finalmente, ", frase_estable, ", lo que permite interpretar el cambio como una mejora consolidada."))
  }

  if (identical(estilo_respuesta, "breve")) {
    partes <- partes[seq_len(min(2L, length(partes)))]
  }

  if (identical(estilo_respuesta, "trazable")) {
    nuc_txt <- .adtr_textual_formatear_relaciones_ejecutivas(nucleo, max_n = 5L)
    if (length(nuc_txt)) {
      partes <- c(partes, paste0("Nucleo semantico: ", paste(nuc_txt, collapse = " | "), "."))
    }
  }

  limpiar(paste(partes, collapse = " "))
}
