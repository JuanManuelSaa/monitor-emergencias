# Consultas de la ficha de emergencia y corrección manual de asociaciones.

# Último documento (versión vigente) de cada reporte que cumpla la condición.
reportes_vigentes <- function(con, condicion = "1 = 1", ...) {
  r <- consulta(con, paste("SELECT r.id AS report_id, r.emergency_id, r.report_type, r.report_number, r.sequence_number,
        r.issued_at, r.title, r.link_method, r.needs_review, r.review_note, m.event_type, m.place_scope, m.place_name,
        m.department, d.id AS document_id, d.file_path, d.source_url, d.page_count, x.damage_status, x.preliminary_text, x.damage_updated_at
      FROM indeci_reports r JOIN emergencies m ON m.id = r.emergency_id
      JOIN report_versions v ON v.report_id = r.id JOIN documents d ON d.id = v.document_id
      LEFT JOIN document_extractions x ON x.document_id = d.id WHERE", condicion,
      "ORDER BY r.issued_at, COALESCE(r.sequence_number, 0), r.id, COALESCE(d.published_at, d.collected_at), d.id"), ...)
  r[!duplicated(r$report_id, fromLast = TRUE), ]
}

# Todo lo que se sabe de una emergencia: serie completa de reportes con sus cifras,
# y acciones y ayuda del último reporte.
ficha_emergencia <- function(con, id) {
  r <- reportes_vigentes(con, "m.id = ?", id)
  if (nrow(r) == 0) return(NULL)
  danos <- de_documentos(con, "damage_records", r$document_id)
  for (i in CIFRAS_CLAVE) r[[i]] <- vapply(r$document_id, function(d)
    total_indicador(danos[danos$document_id == d & danos$indicator == i, ]), 0)
  ultimo <- r[nrow(r), ]
  con_cifras <- utils::tail(r[r$document_id %in% danos$document_id, ], 1)       # último reporte con cifras
  acciones <- de_documentos(con, "response_actions", ultimo$document_id)
  acciones$omitido <- tiene_datos_personales(acciones$action)
  acciones$action[acciones$omitido] <- "[Texto omitido por contener datos personales. Consulte el PDF.]"
  avisos <- danos[!is.na(danos$note), ]
  avisos$report_number <- r$report_number[match(avisos$document_id, r$document_id)]
  list(reportes = r, ultimo = ultimo, acciones = acciones, avisos = avisos, con_cifras = con_cifras,
       detalle = detalle_distritos(danos[danos$document_id %in% con_cifras$document_id, ]),
       ayuda = de_documentos(con, "relief_records", ultimo$document_id))
}

# Diferencia de cada valor con el último reportado antes. NA si no hay con qué comparar.
cambio_previo <- function(x) {
  previo <- NA_real_
  vapply(x, function(v) {
    d <- v - previo
    if (!is.na(v)) previo <<- v
    d
  }, 0)
}

# Emergencias del departamento con su serie resumida, para elegir destino.
emergencias_disponibles <- function(con, departamento) {
  consulta(con, "SELECT m.id, m.event_type, m.place_scope, m.place_name, COUNT(*) AS n,
        MIN(substr(r.issued_at, 1, 10)) AS desde, MAX(substr(r.issued_at, 1, 10)) AS hasta
      FROM emergencies m JOIN indeci_reports r ON r.emergency_id = m.id
      WHERE m.department = ? GROUP BY m.id ORDER BY m.event_type, m.place_name, desde", departamento)
}

# Aplica la decisión del usuario sobre un reporte:
#  confirmar = la asociación es correcta; mover = pertenece a la emergencia 'destino';
#  separar = es una emergencia distinta (se crea a partir del título del reporte).
decidir_asociacion <- function(con, reporte, decision = c("confirmar", "mover", "separar"), destino = NULL, comentario = NA) {
  decision <- match.arg(decision)
  transaccion(con, {
    r <- consulta(con, "SELECT r.*, m.department FROM indeci_reports r JOIN emergencies m ON m.id = r.emergency_id WHERE r.id = ?", reporte)
    if (nrow(r) != 1) stop("No se encontró el reporte.")
    if (decision == "mover") {
      m <- consulta(con, "SELECT id, department FROM emergencies WHERE id = ?", as.integer(destino))
      if (nrow(m) != 1) stop("Elija la emergencia de destino.")
      if (m$id == r$emergency_id) stop("El reporte ya pertenece a esa emergencia.")
      if (m$department != r$department) stop("La emergencia de destino es de otro departamento.")
      nueva <- m$id
    } else if (decision == "separar") {
      if (consulta(con, "SELECT COUNT(*) FROM indeci_reports WHERE emergency_id = ?", r$emergency_id)[[1]] < 2)
        stop("Este reporte ya es el único de su emergencia.")
      e <- interpretar_titulo(r$title)
      nueva <- insertar(con, "emergencies", list(event_type = e$evento, place_scope = e$ambito, place_name = e$lugar,
        department = r$department, match_key = clave_emergencia(e), created_at = ahora_lima()))
    } else nueva <- r$emergency_id
    insertar(con, "review_decisions", list(report_id = r$id, decision = decision, from_emergency_id = r$emergency_id,
      to_emergency_id = nueva, previous_method = r$link_method, previous_needs_review = r$needs_review,
      previous_note = r$review_note, comment = if (is.na(comentario) || trimws(comentario) == "") NA else trimws(comentario),
      decided_at = ahora_lima()))
    DBI::dbExecute(con, "UPDATE indeci_reports SET emergency_id = ?, link_method = 'manual', needs_review = 0, review_note = NULL WHERE id = ?",
                   params = list(nueva, r$id))
    invisible(nueva)
  })
}

historial_decisiones <- function(con, departamento) {
  consulta(con, "SELECT v.*, r.report_number, r.issued_at, m.event_type, m.place_scope, m.place_name,
        v.id = (SELECT MAX(w.id) FROM review_decisions w WHERE w.report_id = v.report_id AND w.undone_at IS NULL) AS se_puede_deshacer
      FROM review_decisions v JOIN indeci_reports r ON r.id = v.report_id JOIN emergencies m ON m.id = v.to_emergency_id
      WHERE m.department = ? AND v.undone_at IS NULL ORDER BY v.id DESC", departamento)
}

# Devuelve el reporte al estado anterior. Solo la decisión más reciente de cada reporte.
deshacer_decision <- function(con, id) {
  transaccion(con, {
    v <- consulta(con, "SELECT * FROM review_decisions WHERE id = ? AND undone_at IS NULL", id)
    if (nrow(v) != 1) stop("Esa corrección ya no se puede deshacer.")
    posterior <- consulta(con, "SELECT COUNT(*) FROM review_decisions WHERE report_id = ? AND id > ? AND undone_at IS NULL", v$report_id, id)[[1]]
    if (posterior > 0) stop("Deshaga primero la corrección más reciente de este reporte.")
    DBI::dbExecute(con, "UPDATE indeci_reports SET emergency_id = ?, link_method = ?, needs_review = ?, review_note = ? WHERE id = ?",
      params = list(v$from_emergency_id, v$previous_method, v$previous_needs_review, v$previous_note, v$report_id))
    DBI::dbExecute(con, "UPDATE review_decisions SET undone_at = ? WHERE id = ?", params = list(ahora_lima(), id))
  })
  invisible(TRUE)
}
