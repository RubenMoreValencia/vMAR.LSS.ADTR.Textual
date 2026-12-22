# Utilidades internas ADTRTextual.DSNeuralRNAS

.adtr_textual_col <- function(x, nombre, defecto = NA_character_) {
  if (is.data.frame(x) && nombre %in% names(x)) return(x[[nombre]])
  rep(defecto, if (is.data.frame(x)) nrow(x) else 0L)
}

.adtr_textual_chr <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x
}

.adtr_textual_norm <- function(x) {
  x <- tolower(.adtr_textual_chr(x))
  x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT")
  x <- gsub("[^a-z0-9_]+", "_", x)
  x <- gsub("_+", "_", x)
  gsub("^_|_$", "", x)
}

.adtr_textual_pegar_unicos <- function(x, sep = ", ") {
  x <- unique(.adtr_textual_chr(x))
  x <- x[nzchar(x)]
  if (!length(x)) return(NA_character_)
  paste(x, collapse = sep)
}

.adtr_textual_primer_no_na <- function(...) {
  vals <- list(...)
  for (v in vals) {
    if (length(v) && !all(is.na(v))) return(v[which(!is.na(v))[1]])
  }
  NA
}

.adtr_textual_df_vacio <- function(cols) {
  out <- as.data.frame(setNames(rep(list(character()), length(cols)), cols), stringsAsFactors = FALSE)
  out
}

.adtr_textual_ordenar_relaciones <- function(relaciones) {
  if (!is.data.frame(relaciones) || !nrow(relaciones)) return(relaciones)
  po <- suppressWarnings(as.numeric(.adtr_textual_col(relaciones, "posicion_origen", NA_real_)))
  pr <- suppressWarnings(as.numeric(.adtr_textual_col(relaciones, "posicion_relacion", NA_real_)))
  pd <- suppressWarnings(as.numeric(.adtr_textual_col(relaciones, "posicion_destino", NA_real_)))
  po[is.na(po)] <- Inf
  pr[is.na(pr)] <- Inf
  pd[is.na(pd)] <- Inf
  relaciones[order(po, pr, pd), , drop = FALSE]
}
