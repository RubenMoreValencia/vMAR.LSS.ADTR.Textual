# Execute from the H07 root after building build-h07.
root <- normalizePath(".", mustWork = TRUE)
cli <- file.path(root, "build-h07", "lss_atx_cli")
es <- normalizePath(file.path(root, "..", "vMAR.LSS.ES", "resources", "es"), mustWork = TRUE)
stopifnot(file.exists(cli))
for (f in c("00_utilidades_adtr_textual.R", "02_extraccion_udtmt_adtr_textual.R",
 "03_puntos_referenciales_textuales.R", "04_matriz_transformacional_textual.R",
 "05_trayectoria_adtr_textual.R", "06_regimenes_textuales_adtr.R",
 "07_metricas_adtr_textual.R", "08_constructor_adtr_textual.R"))
 source(file.path("reference", f), encoding = "UTF-8")
run <- function(args) {
  tmp <- tempfile()
  on.exit(unlink(tmp))
  status <- system2(cli, vapply(args, shQuote, character(1)), stdout = tmp)
  if (status != 0L) stop("CLI termino con codigo ", status)
  read.csv(tmp, fileEncoding = "UTF-8", colClasses = "character",
           na.strings = character(), check.names = FALSE)
}
cases <- list(
 c("riesgo","aumenta","estado",""), c("sistema","aumenta","estado",""),
 c("a","falla","b",""), c("a","activa","b",""), c("a","reduce","b",""),
 c("a","mejora","b",""), c("a","confirma","b",""),
 c("a","modula","estable",""), c("a","modula","nuevo",""),
 c("a","persiste","b",""), c("a","altera","b",""),
 c("a","x","b","causa_apoya"), c("a","x","b","")
)
for (z in cases) {
  ref <- clasificar_transformacion_textual_ds(z[1], z[2], z[3], z[4])
  got <- run(c("--classify", z))
  stopifnot(got$type == ref$tipo_transformacion_adtr, got$phase == ref$fase_adtr,
            got$direction == ref$direccion, got$intensity == ref$intensidad)
}
texts <- c("La evidencia confirma la mejora del proceso.", "La calma llega despues de la lluvia",
           "La memoria conserva el estado.", "", "Niño ve sol.")
for (i in seq_along(texts)) {
  args <- c(es, texts[i], "Que cambia en el texto?")
  mat <- run(c(args, "--matrix"))
  summary <- run(args)
  pts <- run(c(args, "--points"))
  rel <- data.frame(id_relacion = if (nrow(mat)) paste0("R", seq_len(nrow(mat))) else character(),
    origen = mat$origin, relacion = mat$operator, destino = mat$destination,
    tipo_relacion = mat$relation_type,
    evidencia = if (nrow(mat)) paste(mat$origin, mat$operator, mat$destination) else character(),
    confianza = rep("media", nrow(mat)),
    posicion_origen = as.numeric(mat$origin_pos),
    posicion_relacion = as.numeric(mat$operator_pos),
    posicion_destino = as.numeric(mat$destination_pos), stringsAsFactors = FALSE)
  mt <- construir_matriz_transformacional_textual_ds(rel)
  pr <- construir_puntos_referenciales_textuales_ds(rel)
  tr <- construir_trayectoria_adtr_textual_ds(mt)
  reg <- identificar_regimen_textual_adtr_ds(tr, mt)
  met <- calcular_metricas_adtr_textual_ds(pr, mt, reg)
  lectura <- construir_lectura_adtr_textual_ds(mt, reg, met, intencion = summary$intent)
  stopifnot(as.integer(summary$transformations) == nrow(mt),
    as.integer(summary$points) == nrow(pr), summary$regime == reg$regimen_dominante,
    as.integer(summary$modulations) == met$n_modulaciones,
    as.integer(summary$corrective) == met$n_transformaciones_correctivas,
    as.integer(summary$validations) == met$n_relaciones_validacion,
    abs(as.numeric(summary$traceability) - met$indice_trazabilidad) < 1e-6,
    abs(as.numeric(summary$stabilization) - met$indice_estabilizacion) < 1e-6,
    abs(as.numeric(summary$transformational) - met$indice_transformacional) < 1e-6,
    summary$reading == lectura)
  if (nrow(pr)) {
    ix <- match(pr$punto, pts$point)
    stopifnot(!anyNA(ix), all(pts$type[ix] == pr$tipo_punto),
              all(pts$role[ix] == pr$rol_adtr),
              all(abs(as.numeric(pts$weight[ix]) - pr$peso_referencial) < 1e-6))
  }
  cat("Caso", i, "| componentes ADTR textual PASS\n")
}
cat("LSS-H07 R–C ADTR Textual PASS:", length(cases), "clasificaciones y", length(texts), "matrices\n")
