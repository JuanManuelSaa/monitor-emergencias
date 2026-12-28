# Procesamiento: guarda documentos, asocia reportes a emergencias y dirige el ciclo.

# Departamentos vigilados y fecha desde la que se recopilan. Para añadir otro basta con
# agregarlo aquí: la siguiente búsqueda descarga sus reportes desde esa fecha.
DEPARTAMENTOS <- c(TUMBES = "2026-11-01", PIURA = "2026-11-01", LAMBAYEQUE = "2026-12-15", LIMA = "2026-12-15")
DIAS_SOLAPE <- 3                # días que se vuelven a revisar en cada ciclo
MAX_DIAS_SERIE <- 45            # silencio máximo entre reportes de una emergencia
MAX_SALTO_SERIE <- 3            # números ausentes tolerados sin pedir revisión
MAX_DIAS_FECHA <- 2             # diferencia tolerada entre fecha interna y publicación
MAX_INTENTOS <- 5               # intentos por archivo antes de dejarlo para revisión

# Clave para reconocer el mismo evento y lugar aunque cambien plurales o espacios
# (DERRUMBE DE ROCA / ROCAS, TAMBO GRANDE / TAMBOGRANDE).
clave_emergencia <- function(e) {
  evento <- gsub("([AEIOU])S\\b", "\\1", normalizar_texto(e$evento), perl = TRUE)
  paste(evento, lugar_compacto(e$lugar), normalizar_texto(e$departamento), sep = "|")
}

# ¿Coinciden dos conjuntos de fechas del suceso? NA si alguno no se conoce.
misma_ocurrencia <- function(a, b) {
  fechas <- function(x) { x <- unlist(strsplit(as.character(x), ",")); x[!is.na(x) & x != ""] }
  a <- fechas(a); b <- fechas(b)
  if (length(a) == 0 || length(b) == 0) NA else any(a %in% b)
}

# Decide a qué emergencia pertenece un reporte. Reglas, en orden:
#  1. cita: menciona como fuente al reporte inmediatamente anterior de su serie.
#  2. secuencia: mismo evento, lugar y fecha del suceso, con numeración coherente.
#  3. nueva: ninguna de las anteriores.
# Un distrito puede tener varios sucesos del mismo tipo a la vez, cada uno con su propia
# serie: si las fechas del suceso no coinciden, son emergencias distintas.
# Los casos dudosos se asocian o crean, pero quedan marcados para revisión.
asociar_emergencia <- function(con, e, citas) {
  clave <- clave_emergencia(e)
  if (!is.na(e$secuencia) && nrow(citas) > 0) {
    previas <- citas[!is.na(citas$secuencia) & citas$secuencia == e$secuencia - 1, ]
    for (i in seq_len(nrow(previas))) {
      r <- DBI::dbGetQuery(con, "SELECT m.id, m.match_key, r.occurred_on FROM indeci_reports r JOIN emergencies m
          ON m.id = r.emergency_id WHERE r.report_type = ? AND r.report_number = ? AND r.report_year = ?
          AND m.event_type = ? AND m.department = ?",
        params = list(previas$tipo[i], previas$numero[i], previas$anio[i], e$evento, e$departamento))
      if (nrow(r) == 1) {
        notas <- c(if (r$match_key != clave) "La serie cambió la denominación del lugar.",
                   if (isFALSE(misma_ocurrencia(e$ocurrencia, r$occurred_on))) "Cita al reporte anterior, pero la fecha del suceso es distinta.")
        return(list(id = r$id, metodo = "cita", revisar = length(notas) > 0,
                    nota = if (length(notas) > 0) paste(notas, collapse = " ") else NA))
      }
    }
  }

  serie <- DBI::dbGetQuery(con, "SELECT r.emergency_id, r.issued_at, r.occurred_on, COALESCE(r.sequence_number, 0) AS sec
      FROM indeci_reports r JOIN emergencies m ON m.id = r.emergency_id WHERE m.match_key = ?",
      params = list(clave))
  sec <- if (is.na(e$secuencia)) 0L else e$secuencia
  dudosa <- NULL
  coherentes <- data.frame(id = integer(), salto = integer(), misma = logical())
  if (nrow(serie) > 0) {
    momento <- as.POSIXct(e$emitido, tz = ZONA_HORARIA)
    serie$dias <- as.numeric(difftime(as.POSIXct(serie$issued_at, tz = ZONA_HORARIA), momento, units = "days"))
    serie <- serie[order(abs(serie$dias)), ]
    for (id in unique(serie$emergency_id)) {
      s <- serie[serie$emergency_id == id, ]
      misma <- misma_ocurrencia(e$ocurrencia, s$occurred_on)
      if (isFALSE(misma) || (is.na(misma) && min(abs(s$dias)) > MAX_DIAS_SERIE)) next
      if (all(s$sec[s$dias <= 0] < sec) && all(s$sec[s$dias >= 0] > sec)) {
        coherentes <- rbind(coherentes, data.frame(id = id, salto = min(abs(s$sec - sec)), misma = isTRUE(misma)))
      }
      if (is.null(dudosa)) dudosa <- id
    }
  }
  # Entre varias series posibles se elige la de numeración más próxima: el N.º 23
  # continúa a la que va por el 13, no a otra que empezó ayer y va por el 2.
  if (nrow(coherentes) > 0) {
    mejor <- coherentes[which.min(coherentes$salto), ]
    notas <- c(if (nrow(coherentes) > 1) "Hay más de una emergencia posible.",
               if (!mejor$misma && mejor$salto > MAX_SALTO_SERIE) paste("Salto de", mejor$salto, "números en la serie."))
    return(list(id = mejor$id, metodo = "secuencia", revisar = length(notas) > 0,
                nota = if (length(notas) > 0) paste(notas, collapse = " ") else NA))
  }
  # Un reporte N.º 2 o posterior pertenece a una serie ya iniciada, aunque la
  # numeración sea incoherente. Un preliminar o N.º 1 puede ser otro evento.
  if (sec >= 2 && !is.null(dudosa)) {
    return(list(id = dudosa, metodo = "secuencia_dudosa", revisar = TRUE,
                nota = "La numeración no es coherente con los demás reportes."))
  }
  id <- insertar(con, "emergencies", list(event_type = e$evento, place_scope = e$ambito,
    place_name = e$lugar, department = e$departamento, match_key = clave, created_at = ahora_lima()))
  list(id = id, metodo = "nueva", revisar = !is.null(dudosa),
       nota = if (is.null(dudosa)) NA else "Existe otra emergencia cercana con el mismo evento y lugar.")
}

# Registra un documento ya descargado. Devuelve 'reporte', 'version',
# 'duplicado' o 'fuera_de_alcance'.
registrar_documento <- function(con, temporal, archivo, carpeta_raw, raiz) {
  sha <- digest::digest(file = temporal, algo = "sha256")
  previo <- DBI::dbGetQuery(con, "SELECT id FROM documents WHERE sha256 = ?", params = list(sha))
  if (nrow(previo) > 0) {
    actualizar_archivo(con, archivo$id, "duplicado", documento = previo$id)
    return("duplicado")
  }

  paginas <- leer_paginas(temporal)
  if (sum(nchar(trimws(paginas))) < 200) stop("PDF sin texto seleccionable: requiere OCR.")
  e <- extraer_encabezado(paginas); e$ocurrencia <- extraer_ocurrencia(paginas)
  if (!e$departamento %in% names(DEPARTAMENTOS)) {
    actualizar_archivo(con, archivo$id, "fuera_de_alcance", detalle = e$titulo)
    return("fuera_de_alcance")
  }

  anio <- as.integer(substr(e$emitido, 1, 4))
  nombre <- gsub(" ", "_", normalizar_texto(sub("\\.pdf$", "", utils::URLdecode(basename(archivo$source_url)),
                                               ignore.case = TRUE)))
  relativa <- file.path(tolower(e$departamento), anio, paste0(substr(sha, 1, 8), "_", substr(nombre, 1, 110), ".pdf"))
  destino <- file.path(carpeta_raw, relativa)
  dir.create(dirname(destino), showWarnings = FALSE, recursive = TRUE)
  if (!file.copy(temporal, destino, overwrite = TRUE)) stop("No se pudo guardar el PDF en ", destino)

  resultado <- NULL
  tryCatch(transaccion(con, {
    doc <- insertar(con, "documents", list(sha256 = sha, file_path = sub(paste0(raiz, "/"), "", destino, fixed = TRUE),
      file_size = file.size(destino), page_count = length(paginas), has_text = 1L,
      source_url = archivo$source_url, published_at = archivo$published_at, collected_at = ahora_lima()))
    r <- DBI::dbGetQuery(con, "SELECT r.id, r.emergency_id, r.occurred_on, r.title, m.match_key,
        (SELECT COUNT(*) FROM indeci_reports o WHERE o.emergency_id = r.emergency_id) AS n FROM indeci_reports r JOIN emergencies m
        ON m.id = r.emergency_id WHERE report_type = ? AND report_number = ? AND report_year = ?",
        params = list(e$tipo, e$numero, anio))
    if (nrow(r) == 1) {
      id_reporte <- r$id
      resultado <- "version"
      if (r$match_key != clave_emergencia(e) && r$n == 1 && isTRUE(misma_ocurrencia(e$ocurrencia, r$occurred_on))) {
        # Mismo suceso con el título corregido por INDECI: la emergencia toma el nuevo.
        DBI::dbExecute(con, "UPDATE emergencies SET event_type = ?, place_scope = ?, place_name = ?, department = ?, match_key = ? WHERE id = ?",
          params = list(e$evento, e$ambito, e$lugar, e$departamento, clave_emergencia(e), r$emergency_id))
        DBI::dbExecute(con, "UPDATE indeci_reports SET title = ?, review_note = ? WHERE id = ?",
          params = list(e$titulo, paste("INDECI corrigió el título. Antes:", r$title), r$id))
      } else if (r$match_key != clave_emergencia(e)) {
        DBI::dbExecute(con, "UPDATE indeci_reports SET needs_review = 1, review_note = ? WHERE id = ?",
          params = list(paste("Otra publicación usa el mismo número con distinto título:", e$titulo), r$id))
      }
    } else {
      a <- asociar_emergencia(con, e, extraer_citas(paginas))
      # INDECI a veces no actualiza la fecha del encabezado. Se conserva la
      # original y se avisa.
      desfase <- as.numeric(as.Date(substr(archivo$reference_date, 1, 10)) - as.Date(substr(e$emitido, 1, 10)))
      if (abs(desfase) > MAX_DIAS_FECHA) {
        a$revisar <- TRUE
        a$nota <- paste(c(if (!is.na(a$nota)) a$nota, paste0("La fecha del encabezado (", substr(e$emitido, 1, 10),
          ") no coincide con la de publicación (", substr(archivo$reference_date, 1, 10), ").")), collapse = " ")
      }
      id_reporte <- insertar(con, "indeci_reports", list(emergency_id = a$id, report_type = e$tipo,
        report_number = e$numero, report_year = anio, sequence_number = e$secuencia, issued_at = e$emitido,
        title = e$titulo, link_method = a$metodo, needs_review = as.integer(a$revisar), review_note = a$nota,
        occurred_on = e$ocurrencia))
      resultado <- "reporte"
    }
    insertar(con, "report_versions", list(report_id = id_reporte, document_id = doc, registered_at = ahora_lima()))
    actualizar_archivo(con, archivo$id, "procesado", documento = doc)
  }), error = function(err) { unlink(destino); stop(err) })
  resultado
}

actualizar_archivo <- function(con, id, estado, detalle = NA, documento = NA) {
  DBI::dbExecute(con, "UPDATE indeci_files SET status = ?, detail = ?, document_id = ?,
      attempts = attempts + 1, updated_at = ? WHERE id = ?",
    params = list(estado, detalle, documento, ahora_lima(), id))
}

# Fecha desde la que se consulta. Solo avanza tras un ciclo que listó todo, de
# modo que los días con la computadora apagada se recuperan solos.
fecha_desde <- function(con, departamento) {
  inicio <- DEPARTAMENTOS[[departamento]]
  ultimo <- DBI::dbGetQuery(con, "SELECT last_listed_at FROM department_status WHERE department = ?", params = list(departamento))[[1]]
  if (length(ultimo) == 0) return(inicio)
  max(inicio, format(as.Date(substr(ultimo, 1, 10)) - DIAS_SOLAPE))
}

# Ciclo completo. 'listar' y 'descargar' se pueden sustituir en las pruebas.
recopilar_indeci <- function(con, raiz, desde = NULL, listar = listar_archivos_indeci,
                             descargar = descargar_pdf, carpeta_logs = file.path(raiz, "logs")) {
  # Un ciclo interrumpido (apagón, cierre) queda abierto: se cierra como fallido.
  DBI::dbExecute(con, "UPDATE execution_logs SET status = 'fallido', finished_at = ?,
      message = 'Ejecución interrumpida' WHERE process = 'indeci' AND status = 'en_curso'",
    params = list(ahora_lima()))
  inicio_ciclo <- ahora_lima(); vigilados <- names(DEPARTAMENTOS)
  # Con una fecha explícita se respeta igual el inicio elegido para cada departamento.
  desde <- vapply(vigilados, function(d) if (is.null(desde)) fecha_desde(con, d) else max(desde, DEPARTAMENTOS[[d]]), "")
  id_log <- insertar(con, "execution_logs", list(process = "indeci", started_at = ahora_lima(), status = "en_curso"))
  n <- c(reporte = 0L, version = 0L, duplicado = 0L, fuera_de_alcance = 0L, error = 0L)
  encontrados <- 0L
  cerrar <- function(estado, mensaje = NA) {
    DBI::dbExecute(con, "UPDATE execution_logs SET finished_at = ?, status = ?, found = ?, new_reports = ?,
        new_versions = ?, duplicates = ?, errors = ?, message = ? WHERE id = ?",
      params = list(ahora_lima(), estado, encontrados, n[["reporte"]], n[["version"]],
                    n[["duplicado"]], n[["error"]], mensaje, id_log))
  }

  tryCatch({
    registrar("Consulta a INDECI: ", paste(vigilados, "desde", desde, collapse = ", "), carpeta_logs = carpeta_logs)
    listas <- lapply(vigilados, function(d) listar(d, desde = desde[[d]]))
    # Un departamento recién añadido puede tener reportes que antes se descartaron.
    for (d in setdiff(vigilados, DBI::dbGetQuery(con, "SELECT department FROM department_status")[[1]]))
      DBI::dbExecute(con, "UPDATE indeci_files SET status = 'pendiente', attempts = 0 WHERE status = 'fuera_de_alcance'
          AND detail LIKE ? AND reference_date >= ?", params = list(paste0("%", d), desde[[d]]))
    no_publicos <- sum(vapply(listas, function(x) as.integer(c(attr(x, "no_publicos"), 0L)[1]), 0L))
    lista <- do.call(rbind, listas)
    lista <- lista[!duplicated(lista$source_url) & es_reporte_emergencia(lista$source_url), ]
    encontrados <- nrow(lista)
    for (i in seq_len(nrow(lista))) {
      DBI::dbExecute(con, "INSERT INTO indeci_files
          (source_url, published_at, reference_date, found_via, status, first_seen_at, updated_at)
          VALUES (?,?,?,?,'pendiente',?,?)
          ON CONFLICT (source_url) DO UPDATE SET published_at = COALESCE(published_at, excluded.published_at)",
        params = list(lista$source_url[i], lista$published_at[i], lista$reference_date[i],
                      lista$found_via[i], ahora_lima(), ahora_lima()))
    }
    for (d in vigilados) DBI::dbExecute(con, "INSERT INTO department_status VALUES (?, ?)
        ON CONFLICT (department) DO UPDATE SET last_listed_at = excluded.last_listed_at", params = list(d, inicio_ciclo))
    # Orden de publicación: la asociación depende de conocer antes lo anterior.
    cola <- DBI::dbGetQuery(con, "SELECT id, source_url, published_at, reference_date FROM indeci_files
        WHERE status = 'pendiente' OR (status = 'error' AND attempts < ?) ORDER BY reference_date, id",
      params = list(MAX_INTENTOS))
    registrar(encontrados, " reportes en el portal; ", nrow(cola), " por procesar", carpeta_logs = carpeta_logs)

    for (i in seq_len(nrow(cola))) {
      temporal <- tempfile(fileext = ".pdf")
      r <- tryCatch({
        descargar(cola$source_url[i], temporal)
        registrar_documento(con, temporal, cola[i, ], file.path(raiz, "data", "raw", "indeci"), raiz)
      }, error = function(e) {
        actualizar_archivo(con, cola$id[i], "error", detalle = conditionMessage(e))
        registrar(basename(cola$source_url[i]), ": ", conditionMessage(e), nivel = "ERROR", carpeta_logs = carpeta_logs)
        "error"
      })
      unlink(temporal)
      n[[r]] <- n[[r]] + 1L
    }
    cerrar(if (n[["error"]] > 0) "con_errores" else "correcto",
           if (no_publicos > 0) paste(no_publicos, "archivos declarados por el portal no son públicos") else NA)
    registrar("Fin: ", paste(names(n), n, sep = "=", collapse = ", "), carpeta_logs = carpeta_logs)
  }, error = function(e) {
    cerrar("fallido", conditionMessage(e))
    registrar("Ciclo fallido: ", conditionMessage(e), nivel = "ERROR", carpeta_logs = carpeta_logs)
    stop(e)
  })
  invisible(n)
}

# Vuelve a agrupar los reportes ya guardados cuando aún no se había leído la fecha del
# suceso. Respeta las decisiones del usuario (link_method 'manual') y conserva el
# identificador de cada emergencia. Devuelve los reportes que cambiaron de emergencia.
reasociar_reportes <- function(con, raiz, carpeta_logs = file.path(raiz, "logs")) {
  if (DBI::dbGetQuery(con, "SELECT COUNT(*) FROM indeci_reports WHERE occurred_on IS NULL")[[1]] == 0) return(invisible(NULL))
  v <- DBI::dbGetQuery(con, "SELECT r.id, r.emergency_id, r.link_method, r.review_note, r.issued_at, r.sequence_number, d.file_path
      FROM indeci_reports r JOIN report_versions v ON v.report_id = r.id JOIN documents d ON d.id = v.document_id
      ORDER BY r.issued_at, COALESCE(r.sequence_number, 0), r.id, COALESCE(d.published_at, d.collected_at), d.id")
  leidos <- lapply(file.path(raiz, v$file_path), function(f) {
    p <- leer_paginas(f); e <- extraer_encabezado(p); e$ocurrencia <- extraer_ocurrencia(p); e$citas <- extraer_citas(p); e
  })
  titulos <- vapply(leidos, `[[`, "", "titulo")
  r <- v[!duplicated(v$id, fromLast = TRUE), ]                     # versión vigente de cada reporte
  leidos <- leidos[match(rownames(r), rownames(v))]
  manual <- r$link_method == "manual"
  ejecutar <- function(sql, ...) DBI::dbExecute(con, sql, params = list(...))

  transaccion(con, {
    ultima <- DBI::dbGetQuery(con, "SELECT MAX(id) FROM emergencies")[[1]]
    espera <- insertar(con, "emergencies", list(event_type = "", place_scope = "", place_name = "", department = "", match_key = "", created_at = ahora_lima()))
    for (i in seq_len(nrow(r))) {
      ejecutar("UPDATE indeci_reports SET occurred_on = ? WHERE id = ?", leidos[[i]]$ocurrencia, r$id[i])
      if (!manual[i]) ejecutar("UPDATE indeci_reports SET emergency_id = ? WHERE id = ?", espera, r$id[i])
    }
    for (i in which(!manual)) {
      e <- leidos[[i]]; a <- asociar_emergencia(con, e, e$citas)
      # Avisos que no dependen de la agrupación: se conservan.
      previos <- stringr::str_extract(r$review_note[i], "La fecha del encabezado \\([^)]*\\) no coincide con la de publicación \\([^)]*\\)\\.")
      antes <- setdiff(titulos[v$id == r$id[i]], e$titulo)
      notas <- c(a$nota, previos, if (length(antes) > 0) paste("INDECI corrigió el título. Antes:", antes[1]))
      notas <- notas[!is.na(notas)]
      ejecutar("UPDATE indeci_reports SET emergency_id = ?, link_method = ?, needs_review = ?, review_note = ?, title = ? WHERE id = ?",
        a$id, a$metodo, as.integer(a$revisar || !is.na(previos)), if (length(notas) > 0) paste(notas, collapse = " ") else NA, e$titulo, r$id[i])
    }
    # Cada emergencia recupera el identificador que tenía la de su primer reporte.
    ahora <- DBI::dbGetQuery(con, "SELECT id, emergency_id FROM indeci_reports"); ahora <- ahora$emergency_id[match(r$id, ahora$id)]
    for (n in setdiff(unique(ahora[ahora > ultima]), espera)) {
      viejo <- r$emergency_id[which(ahora == n)[1]]
      if (viejo %in% ahora) next
      ejecutar("UPDATE emergencies SET (event_type, place_scope, place_name, department, match_key) =
          (SELECT event_type, place_scope, place_name, department, match_key FROM emergencies WHERE id = ?) WHERE id = ?", n, viejo)
      ejecutar("UPDATE indeci_reports SET emergency_id = ? WHERE emergency_id = ?", viejo, n)
      ejecutar("DELETE FROM emergencies WHERE id = ?", n)
      ahora[ahora == n] <- viejo
    }
    ejecutar("DELETE FROM emergencies WHERE id = ?", espera)
  })
  cambio <- r[ahora != r$emergency_id, c("id", "emergency_id")]; cambio$nueva <- ahora[ahora != r$emergency_id]
  registrar("Agrupación revisada con la fecha del suceso: ", nrow(cambio), " de ", nrow(r), " reportes cambiaron de emergencia", carpeta_logs = carpeta_logs)
  invisible(cambio)
}