# Procesamiento: extrae los datos de los PDF guardados y los registra en la base.

VERSION_EXTRACTOR <- 3L     # al aumentarla, todos los documentos se vuelven a extraer

# Lee un PDF completo. No usa la base de datos, para poder ejecutarse en paralelo.
extraer_documento <- function(ruta) {
  paginas <- leer_paginas(ruta)
  ini <- grep("EVALUACI.N\\s+DE\\s+DA.OS", paginas)[1]
  fin <- grep("(^|\n)\\s*5\\s*\\.\\s*FUENTE", paginas); fin <- fin[!is.na(ini) & fin >= ini][1]
  cuerpo <- if (is.na(ini)) integer() else ini:(if (is.na(fin)) min(length(paginas), ini + 6) else fin)
  anexo <- setdiff(grep("ENTREGADO\\s+POR|RECEPCIONADO|FAMILIAS\\s+PERSONAS", paginas), cuerpo)
  usar <- c(cuerpo, anexo)
  palabras <- if (length(usar) > 0) pdftools::pdf_data(ruta)
  tablas <- unlist(lapply(usar, function(p) tablas_pagina(ruta, p, palabras[[p]])), recursive = FALSE)

  danos <- extraer_danos(tablas); estado <- "tabla"; previo <- NULL
  if (nrow(danos) == 0) {
    danos <- extraer_evaluacion_rapida(tablas); estado <- "rapida"
  }
  if (nrow(danos) == 0) {
    previo <- extraer_preliminar(paginas)
    estado <- if (is.null(previo)) "sin_datos" else "preliminar"
    if (!is.null(previo)) danos <- previo$cifras
  }
  # Una tabla visible en el texto pero no leída debe quedar señalada.
  nota <- if (estado != "tabla" && any(grepl("(^|\n)\\s*DIST\\.?\\s", paginas[cuerpo])))
    "El PDF parece contener una tabla de daños que no se pudo leer." else NA_character_
  list(estado = estado, corte = extraer_corte_danos(paginas), texto_preliminar = if (is.null(previo)) NA_character_ else previo$texto, nota = nota,
       danos = danos, ayuda = extraer_ayuda(tablas),
       acciones = rbind(extraer_tabla_acciones(tablas), extraer_texto_acciones(paginas)))
}

anexar <- function(con, tabla, datos, id, nombres) {
  if (nrow(datos) == 0) return(invisible())
  names(datos) <- nombres
  DBI::dbAppendTable(con, tabla, cbind(document_id = id, datos))
}

guardar_extraccion <- function(con, id, x) {
  transaccion(con, {
    for (t in c("damage_records", "response_actions", "relief_records", "document_extractions"))
      DBI::dbExecute(con, sprintf("DELETE FROM %s WHERE document_id = ?", t), params = list(id))
    anexar(con, "damage_records", x$danos, id, c("page", "level", "department", "province", "district", "sector",
      "indicator", "unit", "source_header", "raw_value", "value", "note"))
    anexar(con, "response_actions", x$acciones, id, c("page", "kind", "scope", "entity", "sub_entity", "start_date",
      "end_date", "action", "source", "topics", "note"))
    anexar(con, "relief_records", x$ayuda, id, c("page", "kind", "sector", "given_by", "received_by", "place", "item",
      "unit", "raw_value", "value", "note"))
    insertar(con, "document_extractions", list(document_id = id, extractor_version = VERSION_EXTRACTOR,
      damage_status = x$estado, preliminary_text = x$texto_preliminar, extracted_at = ahora_lima(), note = x$nota,
      damage_updated_at = if (is.null(x$corte)) NA else x$corte))
  })
}

# Extrae los documentos pendientes. Con muchos, reparte el trabajo en varios procesos.
procesar_pendientes <- function(con, raiz, carpeta_logs = file.path(raiz, "logs")) {
  p <- DBI::dbGetQuery(con, "SELECT d.id, d.file_path FROM documents d LEFT JOIN document_extractions x ON x.document_id = d.id
      WHERE x.document_id IS NULL OR x.extractor_version < ? OR x.damage_status = 'error' ORDER BY d.id",
    params = list(VERSION_EXTRACTOR))
  if (nrow(p) == 0) return(invisible(0L))
  registrar("Extrayendo datos de ", nrow(p), " documentos", carpeta_logs = carpeta_logs)
  rutas <- file.path(raiz, p$file_path)
  leer <- function(r) tryCatch(extraer_documento(r), error = function(e) conditionMessage(e))
  cl <- NULL
  if (length(rutas) > 12) {
    cl <- parallel::makePSOCKcluster(max(1, min(4, parallel::detectCores() - 1)))
    on.exit(parallel::stopCluster(cl))
    parallel::clusterCall(cl, function(r) {
      for (f in list.files(file.path(r, "R"), pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")
    }, raiz)
    environment(leer) <- globalenv()
  }
  errores <- 0L
  for (g in split(seq_along(rutas), (seq_along(rutas) - 1) %/% 40)) {   # guarda por grupos: retoma si se interrumpe
    res <- if (is.null(cl)) lapply(rutas[g], leer) else parallel::parLapplyLB(cl, rutas[g], leer, chunk.size = 1)
    for (k in seq_along(g)) {
      x <- res[[k]]
      if (is.character(x)) {
        errores <- errores + 1L
        registrar(basename(rutas[g[k]]), ": ", x, nivel = "ERROR", carpeta_logs = carpeta_logs)
        x <- list(estado = "error", texto_preliminar = NA_character_, nota = x, danos = DANOS_VACIO,
                  ayuda = AYUDA_VACIA, acciones = ACCIONES_VACIAS)
      }
      guardar_extraccion(con, p$id[g[k]], x)
    }
  }
  registrar("Extracción terminada: ", nrow(p) - errores, " correctos, ", errores, " con error", carpeta_logs = carpeta_logs)
  invisible(nrow(p))
}
