# Almacenamiento: conexión a SQLite y evolución controlada de su estructura.

# Cada elemento es una migración. NUNCA se edita una ya aplicada: los cambios
# futuros se agregan al final de la lista.
MIGRACIONES <- list(
  c(
    # Biblioteca documental. sha256 identifica el contenido exacto del archivo.
    "CREATE TABLE documents (
       id INTEGER PRIMARY KEY,
       sha256 TEXT NOT NULL UNIQUE,
       file_path TEXT NOT NULL,
       file_size INTEGER NOT NULL,
       page_count INTEGER,
       has_text INTEGER NOT NULL,          -- 0 = escaneado, necesitará OCR
       source_url TEXT NOT NULL,
       published_at TEXT,
       collected_at TEXT NOT NULL)",

    # Emergencia: el acontecimiento principal.
    "CREATE TABLE emergencies (
       id INTEGER PRIMARY KEY,
       event_type TEXT NOT NULL,
       place_scope TEXT NOT NULL,          -- DISTRITO, PROVINCIA, DEPARTAMENTO
       place_name TEXT NOT NULL,
       department TEXT NOT NULL,
       match_key TEXT NOT NULL,            -- evento|lugar|departamento normalizados
       created_at TEXT NOT NULL)",
    "CREATE INDEX idx_emergencies_key ON emergencies(match_key)",

    # Reporte: documento numerado publicado por INDECI.
    "CREATE TABLE indeci_reports (
       id INTEGER PRIMARY KEY,
       emergency_id INTEGER NOT NULL REFERENCES emergencies(id),
       report_type TEXT NOT NULL,
       report_number INTEGER NOT NULL,
       report_year INTEGER NOT NULL,
       sequence_number INTEGER,            -- 'Reporte N.º 31'; nulo si no figura
       issued_at TEXT NOT NULL,
       title TEXT NOT NULL,
       link_method TEXT NOT NULL,          -- cómo se asoció a la emergencia
       needs_review INTEGER NOT NULL DEFAULT 0,
       review_note TEXT,
       UNIQUE (report_type, report_number, report_year))",
    "CREATE INDEX idx_reports_emergency ON indeci_reports(emergency_id)",

    # Versión: el mismo reporte vuelto a publicar con otro contenido.
    "CREATE TABLE report_versions (
       id INTEGER PRIMARY KEY,
       report_id INTEGER NOT NULL REFERENCES indeci_reports(id),
       document_id INTEGER NOT NULL UNIQUE REFERENCES documents(id),
       registered_at TEXT NOT NULL)",

    # Archivos vistos en el portal y su estado. Permite reintentar los fallidos.
    "CREATE TABLE indeci_files (
       id INTEGER PRIMARY KEY,
       source_url TEXT NOT NULL UNIQUE,
       published_at TEXT,                  -- nulo si el portal no la informa
       reference_date TEXT NOT NULL,       -- solo para ordenar el procesamiento
       found_via TEXT NOT NULL,            -- 'biblioteca' o 'pagina'
       status TEXT NOT NULL CHECK (status IN
         ('pendiente','procesado','duplicado','fuera_de_alcance','error')),
       attempts INTEGER NOT NULL DEFAULT 0,
       detail TEXT,
       document_id INTEGER REFERENCES documents(id),
       first_seen_at TEXT NOT NULL,
       updated_at TEXT NOT NULL)",

    "CREATE TABLE execution_logs (
       id INTEGER PRIMARY KEY,
       process TEXT NOT NULL,
       started_at TEXT NOT NULL,
       finished_at TEXT,
       status TEXT NOT NULL CHECK (status IN ('en_curso','correcto','con_errores','fallido')),
       found INTEGER, new_reports INTEGER, new_versions INTEGER,
       duplicates INTEGER, errors INTEGER,
       message TEXT)"
  ),
  # 2: datos extraídos de los PDF. Se regeneran completos al mejorar el extractor.
  c(
    "CREATE TABLE document_extractions (
       document_id INTEGER PRIMARY KEY REFERENCES documents(id),
       extractor_version INTEGER NOT NULL,
       damage_status TEXT NOT NULL CHECK (damage_status IN ('tabla','rapida','preliminar','sin_datos','error')),
       preliminary_text TEXT,              -- lista literal cuando no hay tabla
       extracted_at TEXT NOT NULL,
       note TEXT)",
    "CREATE TABLE damage_records (
       id INTEGER PRIMARY KEY,
       document_id INTEGER NOT NULL REFERENCES documents(id),
       page INTEGER NOT NULL,
       level TEXT NOT NULL,                -- departamento, provincia, distrito, documento, otro
       department TEXT, province TEXT, district TEXT,
       sector TEXT NOT NULL, indicator TEXT NOT NULL, unit TEXT,
       source_header TEXT NOT NULL,
       raw_value TEXT NOT NULL,            -- tal como lo escribió INDECI
       value REAL,                         -- sin registro = no reportado; 0 = cero explícito
       note TEXT)",
    "CREATE INDEX idx_damage_document ON damage_records(document_id)",
    "CREATE TABLE response_actions (
       id INTEGER PRIMARY KEY,
       document_id INTEGER NOT NULL REFERENCES documents(id),
       page INTEGER NOT NULL,
       kind TEXT NOT NULL CHECK (kind IN ('tabla','texto')),
       scope TEXT, entity TEXT, sub_entity TEXT, start_date TEXT, end_date TEXT,
       action TEXT NOT NULL, source TEXT, topics TEXT, note TEXT)",
    "CREATE INDEX idx_actions_document ON response_actions(document_id)",
    "CREATE TABLE relief_records (
       id INTEGER PRIMARY KEY,
       document_id INTEGER NOT NULL REFERENCES documents(id),
       page INTEGER NOT NULL,
       kind TEXT NOT NULL CHECK (kind IN ('albergue','bien')),
       sector TEXT NOT NULL, given_by TEXT, received_by TEXT, place TEXT,
       item TEXT NOT NULL, unit TEXT, raw_value TEXT NOT NULL, value REAL, note TEXT)",
    "CREATE INDEX idx_relief_document ON relief_records(document_id)"
  ),
  # 3: decisiones del usuario sobre la asociación de reportes. Guarda el estado
  # anterior completo para poder deshacer.
  c(
    "CREATE TABLE review_decisions (
       id INTEGER PRIMARY KEY,
       report_id INTEGER NOT NULL REFERENCES indeci_reports(id),
       decision TEXT NOT NULL CHECK (decision IN ('confirmar','mover','separar')),
       from_emergency_id INTEGER NOT NULL REFERENCES emergencies(id),
       to_emergency_id INTEGER NOT NULL REFERENCES emergencies(id),
       previous_method TEXT NOT NULL,
       previous_needs_review INTEGER NOT NULL,
       previous_note TEXT,
       comment TEXT,
       decided_at TEXT NOT NULL,
       undone_at TEXT)",
    "CREATE INDEX idx_decisions_report ON review_decisions(report_id)"
  ),
  # 4: fecha declarada de los datos de daños, y avance de la búsqueda por departamento.
  c(
    "ALTER TABLE document_extractions ADD COLUMN damage_updated_at TEXT",
    "CREATE TABLE department_status (
       department TEXT PRIMARY KEY,
       last_listed_at TEXT NOT NULL)",
    "INSERT INTO department_status SELECT d.n, l.f FROM (SELECT 'TUMBES' AS n UNION ALL SELECT 'PIURA') d,
       (SELECT MAX(started_at) AS f FROM execution_logs WHERE process = 'indeci' AND status IN ('correcto','con_errores')) l
       WHERE l.f IS NOT NULL"
  ),
  # 5: fechas del suceso (AAAA-MM-DD separadas por comas, en orden). Vacío = no
  # figuran en el PDF; nulo = aún no leídas.
  "ALTER TABLE indeci_reports ADD COLUMN occurred_on TEXT",
  # 6: la clave de emergencia ignora plurales y espacios, y se leen más formatos de
  # fecha: obliga a reagrupar y a releer los documentos sin fecha de datos.
  c("UPDATE indeci_reports SET occurred_on = NULL",
    "UPDATE document_extractions SET extractor_version = 2 WHERE damage_updated_at IS NULL"),
  # 7: módulo NOTICIAS. Los temas, sus palabras y sus fuentes son datos editables.
  c(
    "CREATE TABLE news_topics (
       id INTEGER PRIMARY KEY,
       name TEXT NOT NULL UNIQUE,
       scope TEXT NOT NULL,
       frequency TEXT NOT NULL CHECK (frequency IN ('diaria','dos_dias','semanal')),
       status TEXT NOT NULL CHECK (status IN ('activo','pausado','estabilizado','cerrado')),
       start_date TEXT NOT NULL,           -- no se guarda nada publicado antes
       created_at TEXT NOT NULL)",
    "CREATE TABLE news_topic_terms (
       id INTEGER PRIMARY KEY,
       topic_id INTEGER NOT NULL REFERENCES news_topics(id),
       kind TEXT NOT NULL CHECK (kind IN ('directo','asociado','lugar','excluir','busqueda','categoria')),
       label TEXT NOT NULL DEFAULT '',     -- nombre de la categoría; vacío en los demás
       term TEXT NOT NULL,
       UNIQUE (topic_id, kind, label, term))",
    "CREATE TABLE news_sources (
       id INTEGER PRIMARY KEY,
       name TEXT NOT NULL,
       kind TEXT NOT NULL CHECK (kind IN ('institucion','medio nacional','medio regional','medio internacional','especializado','sin clasificar')),
       domain TEXT NOT NULL,
       method TEXT CHECK (method IN ('rss','gob.pe','noaa')),   -- nulo: solo llega por el buscador
       url TEXT UNIQUE,
       created_at TEXT NOT NULL)",
    "CREATE TABLE news_topic_sources (
       topic_id INTEGER NOT NULL REFERENCES news_topics(id),
       source_id INTEGER NOT NULL REFERENCES news_sources(id),
       origin TEXT NOT NULL CHECK (origin IN ('habitual','adicional')),
       status TEXT NOT NULL CHECK (status IN ('habilitada','pendiente','excluida')),
       updated_at TEXT NOT NULL,
       PRIMARY KEY (topic_id, source_id))",
    "CREATE TABLE news_runs (
       id INTEGER PRIMARY KEY,
       topic_id INTEGER NOT NULL REFERENCES news_topics(id),
       started_at TEXT NOT NULL, finished_at TEXT,
       status TEXT NOT NULL CHECK (status IN ('en_curso','correcto','con_errores','fallido')),
       reviewed INTEGER, relevant INTEGER, new_items INTEGER, new_stories INTEGER, message TEXT)",
    "CREATE TABLE news_run_sources (
       run_id INTEGER NOT NULL REFERENCES news_runs(id),
       source_id INTEGER REFERENCES news_sources(id),        -- nulo: buscador
       label TEXT NOT NULL, items INTEGER NOT NULL, relevant INTEGER NOT NULL, error TEXT)",
    "CREATE TABLE news_items (
       id INTEGER PRIMARY KEY,
       url_key TEXT NOT NULL UNIQUE,       -- dirección normalizada, solo para comparar
       url TEXT NOT NULL,
       source_id INTEGER NOT NULL REFERENCES news_sources(id),
       title TEXT NOT NULL, title_key TEXT NOT NULL,
       author TEXT, published_at TEXT,     -- nulo si la fuente no la informa
       consulted_at TEXT NOT NULL,
       excerpt TEXT,
       access_method TEXT NOT NULL)",
    "CREATE TABLE news_item_topics (
       item_id INTEGER NOT NULL REFERENCES news_items(id),
       topic_id INTEGER NOT NULL REFERENCES news_topics(id),
       run_id INTEGER NOT NULL REFERENCES news_runs(id),     -- ciclo en que apareció
       story_id INTEGER NOT NULL REFERENCES news_items(id),  -- primera publicación del mismo hecho
       relevance TEXT NOT NULL CHECK (relevance IN ('directa','asociada')),
       area TEXT NOT NULL CHECK (area IN ('peru','internacional')),
       categories TEXT NOT NULL,           -- separadas por |
       matched_terms TEXT NOT NULL,
       PRIMARY KEY (item_id, topic_id))",
    "CREATE INDEX idx_news_story ON news_item_topics(topic_id, story_id)"
  ),
  # 8: publicaciones descartadas. No se borran: se ocultan y se pueden recuperar.
  c("ALTER TABLE news_item_topics ADD COLUMN discarded TEXT CHECK (discarded IN ('usuario','reglas'))")
)

# Abre la base de datos (la crea si no existe) y aplica migraciones pendientes.
abrir_base <- function(ruta) {
  dir.create(dirname(ruta), showWarnings = FALSE, recursive = TRUE)
  con <- DBI::dbConnect(RSQLite::SQLite(), ruta)
  listo <- FALSE
  on.exit(if (!listo) DBI::dbDisconnect(con))
  DBI::dbExecute(con, "PRAGMA foreign_keys = ON")
  RSQLite::sqliteSetBusyHandler(con, 15000)
  DBI::dbGetQuery(con, "PRAGMA busy_timeout = 30000")   # espera hasta 30 s si otro proceso escribe
  DBI::dbGetQuery(con, "PRAGMA journal_mode = WAL")
  migrar_base(con, ruta)
  listo <- TRUE
  con
}

migrar_base <- function(con, ruta, migraciones = MIGRACIONES) {
  version <- DBI::dbGetQuery(con, "PRAGMA user_version")[[1]]
  if (version > length(migraciones)) stop("La base de datos es más reciente que el programa.")
  if (version == length(migraciones)) return(invisible(version))
  if (version > 0) respaldar_base(con, ruta)
  for (i in seq(version + 1, length(migraciones))) {
    DBI::dbWithTransaction(con, {
      for (sql in migraciones[[i]]) DBI::dbExecute(con, sql)
      DBI::dbExecute(con, paste("PRAGMA user_version =", i))
    })
  }
  invisible(length(migraciones))
}

# Copia consistente de la base, aunque esté en uso.
respaldar_base <- function(con, ruta) {
  carpeta <- file.path(dirname(ruta), "backups")
  dir.create(carpeta, showWarnings = FALSE)
  destino <- file.path(carpeta, paste0(format(Sys.time(), "%Y%m%d_%H%M%S"), "_", basename(ruta)))
  DBI::dbExecute(con, "VACUUM INTO ?", params = list(destino))
  destino
}

# Inserta una fila (lista con nombres) y devuelve su identificador.
insertar <- function(con, tabla, fila) {
  sql <- sprintf("INSERT INTO %s (%s) VALUES (%s)", tabla, paste(names(fila), collapse = ","),
                 paste(rep("?", length(fila)), collapse = ","))
  DBI::dbExecute(con, sql, params = unname(fila))
  DBI::dbGetQuery(con, "SELECT last_insert_rowid()")[[1]]
}

# Todo o nada. Pide el turno de escritura desde el principio: así MONITOR y NOTICIAS
# pueden guardar a la misma hora, y uno espera al otro en lugar de fallar.
transaccion <- function(con, codigo) {
  DBI::dbExecute(con, "BEGIN IMMEDIATE"); terminada <- FALSE
  on.exit(if (!terminada) DBI::dbExecute(con, "ROLLBACK"))
  resultado <- force(codigo)
  DBI::dbExecute(con, "COMMIT"); terminada <- TRUE
  invisible(resultado)
}