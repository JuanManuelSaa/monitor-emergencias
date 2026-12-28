# Datos del consolidado por departamento y periodo. No genera documentos: así la
# futura interfaz puede mostrar exactamente las mismas cifras que el Word.

CIFRAS_CLAVE <- c("personas fallecidas", "personas desaparecidas", "personas heridas", "personas damnificadas",
  "personas afectadas", "personas aisladas", "viviendas destruidas", "viviendas inhabitables", "viviendas afectadas")

consulta <- function(con, sql, ...) if (...length() == 0) DBI::dbGetQuery(con, sql) else DBI::dbGetQuery(con, sql, params = list(...))

# Filas de una tabla para varios documentos.
de_documentos <- function(con, tabla, ids) {
  if (length(ids) == 0) ids <- -1
  DBI::dbGetQuery(con, sprintf("SELECT * FROM %s WHERE document_id IN (%s) ORDER BY id", tabla,
                               paste(as.integer(ids), collapse = ",")))
}

# Total de un indicador en un documento: usa el nivel más alto que INDECI reporta y
# solo suma el detalle cuando no hay subtotal. NA = no reportado.
total_indicador <- function(d) {
  por_provincia <- function(x) {
    grupos <- split(x, ifelse(is.na(x$province), "", x$province))
    sum(vapply(grupos, function(g) {
      if (any(g$level == "provincia")) sum(g$value[g$level == "provincia"]) else sum(g$value)
    }, 0))
  }
  d <- d[!is.na(d$value), ]
  if (nrow(d) == 0) return(NA_real_)
  if (any(d$level == "departamento")) return(sum(d$value[d$level == "departamento"]))
  if (any(d$level %in% c("provincia", "distrito"))) return(por_provincia(d[d$level %in% c("provincia", "distrito"), ]))
  sum(d$value)
}

lugar_compacto <- function(x) gsub(" ", "", normalizar_texto(x))   # TAMBO GRANDE = TAMBOGRANDE

# Detalle por distrito de UN reporte, tal como lo publica INDECI: una fila por distrito y
# una columna por indicador con datos. No suma nada. NULL si hay menos de dos distritos.
detalle_distritos <- function(d) {
  d <- d[d$level == "distrito" & d$indicator %in% CIFRAS_CLAVE & !is.na(d$value), ]
  k <- paste(d$province, d$district, sep = "|")
  if (length(unique(k)) < 2) return(NULL)
  una <- !duplicated(k)
  res <- data.frame(Provincia = vacio(stringr::str_to_title(d$province[una])), Distrito = stringr::str_to_title(d$district[una]))
  for (i in intersect(CIFRAS_CLAVE, d$indicator)) res[[i]] <- vapply(k[una], function(x) {
    f <- d[k == x & d$indicator == i, ]
    if (nrow(f) == 0) "—" else paste(numero(f$value, !is.na(f$note)), collapse = " / ")   # dos cifras: se muestran ambas
  }, "")
  attr(res, "paginas") <- paste(sort(unique(d$page)), collapse = " y ")
  res
}

# Cifras por distrito de cada emergencia. Si un reporte no detalla distritos, su
# total se asigna al distrito del título (o queda sin distrito si es departamental).
cifras_distritales <- function(e, danos) {
  res <- list()
  for (i in seq_len(nrow(e))) for (ind in CIFRAS_CLAVE) {
    if (is.na(e[[ind]][i])) next
    d <- danos[danos$document_id == e$document_id[i] & danos$indicator == ind & danos$level == "distrito" & !is.na(danos$value), ]
    if (nrow(d) == 0) d <- data.frame(province = NA_character_, value = e[[ind]][i],
      district = if (e$place_scope[i] == "DISTRITO") e$place_name[i] else NA_character_)
    res[[length(res) + 1]] <- data.frame(emergency_id = e$emergency_id[i], evento = e$event_type[i],
      departamental = e$place_scope[i] != "DISTRITO", corte = e$corte[i], indicador = ind, provincia = d$province, distrito = d$district,
      clave = ifelse(is.na(d$district), "", lugar_compacto(d$district)), valor = d$value)
  }
  if (length(res) == 0) NULL else do.call(rbind, res)
}

datos_consolidado <- function(con, departamento, desde, hasta) {
  departamento <- toupper(departamento); desde <- as.Date(desde); hasta <- as.Date(hasta)
  if (is.na(desde) || is.na(hasta) || desde > hasta) stop("El periodo no es válido.")
  r <- consulta(con, "SELECT m.id AS emergency_id, m.event_type, m.place_scope, m.place_name, r.id AS report_id, r.report_type,
        r.report_number, r.sequence_number, r.issued_at, r.needs_review, r.review_note, d.id AS document_id, d.source_url, d.file_path,
        x.damage_status, x.preliminary_text, x.damage_updated_at, x.note AS extraction_note,
        (SELECT MIN(substr(o.occurred_on, 1, 10)) FROM indeci_reports o WHERE o.emergency_id = m.id AND o.occurred_on <> '') AS suceso,
        (SELECT MAX(substr(o.occurred_on, -10)) FROM indeci_reports o WHERE o.emergency_id = m.id AND o.occurred_on <> '') AS suceso_ultimo,
        (SELECT COUNT(*) FROM damage_records g WHERE g.document_id = d.id) AS n_danos
      FROM indeci_reports r JOIN emergencies m ON m.id = r.emergency_id
      JOIN report_versions v ON v.report_id = r.id JOIN documents d ON d.id = v.document_id
      LEFT JOIN document_extractions x ON x.document_id = d.id
      WHERE m.department = ? AND substr(r.issued_at, 1, 10) BETWEEN ? AND ?
      ORDER BY m.id, r.issued_at, COALESCE(r.sequence_number, 0), COALESCE(d.published_at, d.collected_at), d.id",
    departamento, format(desde), format(hasta))
  if (nrow(r) == 0) return(NULL)
  # Última versión de cada reporte, y último reporte de cada emergencia.
  r <- r[!duplicated(r$report_id, fromLast = TRUE), ]
  ultimo <- r[!duplicated(r$emergency_id, fromLast = TRUE), ]
  con_cifras <- r[r$n_danos > 0, ]; con_cifras <- con_cifras[!duplicated(con_cifras$emergency_id, fromLast = TRUE), ]
  k <- match(ultimo$emergency_id, con_cifras$emergency_id)
  e <- ultimo
  for (v in c("document_id", "report_number", "issued_at", "source_url", "file_path", "preliminary_text", "damage_updated_at")) {
    e[[paste0("ultimo_", v)]] <- ultimo[[v]]
    e[[v]] <- ifelse(is.na(k), ultimo[[v]], con_cifras[[v]][k])
  }
  e$n_reportes <- as.integer(table(r$emergency_id)[as.character(e$emergency_id)])

  # Fecha de los datos: la que declara la tabla de daños; puede ser anterior al reporte.
  # Si es anterior al suceso o posterior al reporte es una errata: se usa la del reporte.
  dia <- substr(e$damage_updated_at, 1, 10)
  e$corte_errata <- !is.na(dia) & (dia > substr(e$issued_at, 1, 10) | (!is.na(e$suceso) & dia < e$suceso))
  e$corte <- ifelse(is.na(dia) | e$corte_errata, substr(e$issued_at, 1, 16), e$damage_updated_at)

  danos <- de_documentos(con, "damage_records", e$document_id)
  for (ind in CIFRAS_CLAVE) e[[ind]] <- vapply(e$document_id, function(id)
    total_indicador(danos[danos$document_id == id & danos$indicator == ind, ]), 0)
  e$dudosa <- e$document_id %in% danos$document_id[!is.na(danos$note) & danos$indicator %in% CIFRAS_CLAVE]
  e <- e[order(-rowSums(e[, c("personas damnificadas", "personas afectadas")], na.rm = TRUE), e$event_type, e$place_name), ]

  cd <- cifras_distritales(e, danos)
  # Señala los distritos que figuran también en un reporte departamental del mismo evento.
  e$comparte <- FALSE
  if (!is.null(cd)) {
    k2 <- paste(cd$evento, cd$clave); general <- unique(k2[cd$departamental & cd$clave != ""])
    e$comparte <- e$place_scope == "DISTRITO" & e$emergency_id %in% cd$emergency_id[k2 %in% general & !cd$departamental]
  }

  detalle <- lapply(e$document_id, function(id) detalle_distritos(danos[danos$document_id == id, ]))
  names(detalle) <- e$emergency_id

  # Daños que mencionan las emergencias sin cifras clave (vías, puentes, etc.).
  e$sin_cifras <- rowSums(!is.na(e[, CIFRAS_CLAVE])) == 0
  e$otros_danos <- vapply(seq_len(nrow(e)), function(i) {
    if (!is.na(e$preliminary_text[i])) return(e$preliminary_text[i])
    d <- danos[danos$document_id == e$document_id[i] & !is.na(danos$value) & danos$level %in% c("distrito", "documento"), ]
    if (nrow(d) == 0) return(NA_character_)
    paste0(d$indicator, ": ", d$raw_value, ifelse(is.na(d$unit), "", paste0(" ", d$unit)), collapse = "; ")
  }, "")
  # Acciones y ayuda: del último reporte de cada emergencia.
  acc <- de_documentos(con, "response_actions", e$ultimo_document_id)
  en_periodo <- function(f) is.na(f) | (f >= format(desde) & f <= format(hasta))
  acc <- acc[en_periodo(acc$start_date), ]
  acc$emergency_id <- e$emergency_id[match(acc$document_id, e$ultimo_document_id)]
  acc$reporte <- e$ultimo_report_number[match(acc$document_id, e$ultimo_document_id)]
  acc$omitido <- tiene_datos_personales(acc$action)
  acc$action[acc$omitido] <- "[Texto omitido por contener datos personales. Consulte el reporte original.]"
  ayuda <- de_documentos(con, "relief_records", e$ultimo_document_id)
  ayuda$emergency_id <- e$emergency_id[match(ayuda$document_id, e$ultimo_document_id)]
  ayuda$reporte <- e$ultimo_report_number[match(ayuda$document_id, e$ultimo_document_id)]
  otros <- danos[danos$sector %in% c("agua_saneamiento", "medios_vida", "alojamiento"), ]
  # Si hay varios niveles, conserva el más detallado para no repetir la cifra.
  otros <- otros[!(otros$level %in% c("departamento", "provincia") & paste(otros$document_id, otros$indicator, otros$unit) %in%
                     paste(otros$document_id, otros$indicator, otros$unit)[otros$level == "distrito"]), ]
  otros$emergency_id <- e$emergency_id[match(otros$document_id, e$document_id)]
  otros$reporte <- e$report_number[match(otros$document_id, e$document_id)]
  avisos <- danos[!is.na(danos$note), ]
  avisos$reporte <- e$report_number[match(avisos$document_id, e$document_id)]

  list(departamento = departamento, desde = desde, hasta = hasta, emergencias = e, detalle = detalle,
       otros = otros, ayuda = ayuda, acciones = acc, avisos = avisos, reportes = r)
}

# "Ocurrido el 21/12/2026", o "Sucesos desde el ..." si INDECI registra varias fechas.
texto_suceso <- function(e) ifelse(is.na(e$suceso), "", paste(ifelse(e$suceso == e$suceso_ultimo, "Ocurrido el", "Sucesos desde el"), fecha_pe(e$suceso)))

# Cifras del reporte anterior con cifras de cada emergencia (de cualquier fecha), para
# mostrar qué valor reemplazó la última actualización. Una fila por emergencia de 'e'.
cifras_anteriores <- function(con, departamento, e) {
  r <- reportes_vigentes(con, "m.department = ? AND EXISTS (SELECT 1 FROM damage_records g WHERE g.document_id = d.id)", departamento)
  previo <- vapply(seq_len(nrow(e)), function(i) {
    s <- r[r$emergency_id == e$emergency_id[i], ]; k <- match(e$document_id[i], s$document_id)
    if (is.na(k) || k == 1) NA_integer_ else match(s$document_id[k - 1], r$document_id)
  }, 1L)
  danos <- de_documentos(con, "damage_records", r$document_id[stats::na.omit(previo)])
  res <- data.frame(report_number = r$report_number[previo], issued_at = r$issued_at[previo])
  for (i in CIFRAS_CLAVE) res[[i]] <- vapply(r$document_id[previo], function(d)
    total_indicador(danos[danos$document_id %in% d & danos$indicator == i, ]), 0)
  res
}