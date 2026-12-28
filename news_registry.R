# NOTICIAS, ciclo: consulta las fuentes de un tema, clasifica, evita duplicados y guarda.

DIAS_FRECUENCIA <- c(diaria = 1, dos_dias = 2, semanal = 7)

# Temas a los que ya les toca según su frecuencia, que se cuenta en días: el día que
# toca, se consulta en todas las horas programadas. Los pausados y cerrados no se consultan.
temas_pendientes <- function(con, hoy = substr(ahora_lima(), 1, 10)) {
  t <- DBI::dbGetQuery(con, "SELECT t.*, (SELECT MAX(started_at) FROM news_runs r WHERE r.topic_id = t.id AND r.status IN ('correcto','con_errores')) AS ultimo
      FROM news_topics t WHERE t.status IN ('activo','estabilizado') ORDER BY t.id")
  dias <- as.numeric(as.Date(hoy) - as.Date(substr(t$ultimo, 1, 10)))
  t$id[is.na(dias) | dias == 0 | dias >= DIAS_FRECUENCIA[t$frequency]]
}

# Fuente que corresponde a una noticia del buscador. Si el medio es nuevo, queda
# registrado como adicional y pendiente de que el usuario lo apruebe.
fuente_de <- function(con, tema, dom, nombre) {
  s <- consulta(con, "SELECT s.id, s.kind, x.status FROM news_sources s LEFT JOIN news_topic_sources x ON x.source_id = s.id AND x.topic_id = ?
      WHERE s.domain = ? ORDER BY x.status IS NULL, s.method IS NULL, s.id LIMIT 1", tema, dom)
  if (nrow(s) == 0) {
    tipo <- if (grepl("(\\.gob\\.pe|^gob\\.pe|\\.gov|\\.int|un\\.org)$", dom)) "institucion" else "sin clasificar"
    s <- data.frame(id = insertar(con, "news_sources", list(name = if (is.na(nombre) || !nzchar(nombre)) dom else nombre, kind = tipo, domain = dom, created_at = ahora_lima())), kind = tipo, status = NA)
  }
  if (is.na(s$status)) {
    DBI::dbExecute(con, "INSERT INTO news_topic_sources VALUES (?, ?, 'adicional', 'pendiente', ?)", params = list(tema, s$id, ahora_lima()))
    s$status <- "pendiente"
  }
  s
}
es_peruana <- function(dom, tipo) grepl("\\.pe$", dom) | tipo %in% c("medio nacional", "medio regional")

# Guarda una publicación pertinente. Devuelve NA si ya estaba, o si es historia nueva (TRUE/FALSE).
guardar_noticia <- function(con, tema, ciclo, n, fuente, metodo, cl) {
  clave <- clave_url(n$url); tk <- normalizar_texto(n$title); ahora <- ahora_lima()
  # El mismo medio puede publicar dos veces el mismo título con otra dirección.
  previo <- consulta(con, "SELECT i.id FROM news_items i JOIN news_sources s ON s.id = i.source_id WHERE i.url_key = ? OR (i.title_key = ? AND s.domain = ?) LIMIT 1", clave, tk, n$domain)$id
  if (length(previo) == 1) {
    if (consulta(con, "SELECT COUNT(*) FROM news_item_topics WHERE item_id = ? AND topic_id = ?", previo, tema)[[1]] > 0) return(NA)
    id <- previo
  } else id <- insertar(con, "news_items", list(url_key = clave, url = n$url, source_id = fuente, title = n$title, title_key = tk, author = n$author,
    published_at = n$published_at, consulted_at = ahora, excerpt = n$excerpt, access_method = metodo))
  previas <- consulta(con, "SELECT x.story_id, i.title, COALESCE(i.published_at, i.consulted_at) AS fecha FROM news_item_topics x JOIN news_items i ON i.id = x.item_id WHERE x.topic_id = ?", tema)
  h <- historia_previa(n$title, if (is.na(n$published_at)) ahora else n$published_at, previas)
  insertar(con, "news_item_topics", list(item_id = id, topic_id = tema, run_id = ciclo, story_id = if (is.na(h)) id else h, relevance = cl$relevancia, area = cl$ambito,
    categories = paste(cl$categorias, collapse = "|"), matched_terms = paste(sub("^=", "", cl$terminos), collapse = ", ")))
  is.na(h)
}

# Un tema se estabiliza si dos revisiones seguidas, en días distintos, no traen
# historias nuevas; se reactiva solo cuando aparece alguna.
actualizar_estado_tema <- function(con, tema) {
  r <- consulta(con, "SELECT substr(started_at, 1, 10) AS dia, SUM(new_stories) AS n FROM news_runs WHERE topic_id = ? AND status IN ('correcto','con_errores')
      GROUP BY dia ORDER BY dia DESC LIMIT 2", tema)
  nuevo <- if (r$n[1] > 0) "activo" else if (nrow(r) == 2 && r$n[2] == 0) "estabilizado" else NULL
  if (!is.null(nuevo)) DBI::dbExecute(con, "UPDATE news_topics SET status = ? WHERE id = ? AND status IN ('activo','estabilizado')", params = list(nuevo, tema))
}

# Ciclo completo de un tema. 'consultar' se puede sustituir en las pruebas.
recopilar_noticias <- function(con, tema, consultar = consultar_noticias, carpeta_logs = NULL) {
  DBI::dbExecute(con, "UPDATE news_runs SET status = 'fallido', finished_at = ?, message = 'Ejecución interrumpida' WHERE status = 'en_curso'", params = list(ahora_lima()))
  t <- consulta(con, "SELECT * FROM news_topics WHERE id = ?", tema)
  if (nrow(t) != 1) stop("No se encontró el tema.")
  terminos <- consulta(con, "SELECT kind, label, term FROM news_topic_terms WHERE topic_id = ? ORDER BY id", tema)
  fijas <- consulta(con, "SELECT s.* FROM news_sources s JOIN news_topic_sources x ON x.source_id = s.id WHERE x.topic_id = ? AND x.status = 'habilitada' AND s.method IS NOT NULL ORDER BY s.id", tema)
  frases <- terminos$term[terminos$kind == "busqueda"]
  origen <- rbind(data.frame(id = fijas$id, label = fijas$name, method = fijas$method, url = fijas$url),
                  data.frame(id = rep(NA_integer_, length(frases)), label = if (length(frases)) paste("Buscador:", frases) else character(), method = rep("bing", length(frases)), url = url_bing(frases)))
  if (nrow(origen) == 0) stop("El tema no tiene fuentes habilitadas ni búsquedas.")
  ciclo <- insertar(con, "news_runs", list(topic_id = tema, started_at = ahora_lima(), status = "en_curso"))
  registrar("Noticias, ", t$name, ": ", nrow(origen), " consultas", carpeta_logs = carpeta_logs)
  tot <- c(revisadas = 0L, pertinentes = 0L, nuevas = 0L, historias = 0L); errores <- 0L
  cerrar <- function(estado, mensaje = NA) DBI::dbExecute(con, "UPDATE news_runs SET finished_at = ?, status = ?, reviewed = ?, relevant = ?, new_items = ?, new_stories = ?, message = ? WHERE id = ?",
    params = list(ahora_lima(), estado, tot[[1]], tot[[2]], tot[[3]], tot[[4]], mensaje, ciclo))
  tryCatch({
    respuestas <- consultar(origen$url)
    for (i in seq_len(nrow(origen))) {
      d <- tryCatch(if (inherits(respuestas[[i]], "error")) stop(respuestas[[i]]) else leer_fuente(origen$method[i], respuestas[[i]], origen$url[i]), error = function(e) e)
      if (inherits(d, "error")) {
        errores <- errores + 1L
        insertar(con, "news_run_sources", list(run_id = ciclo, source_id = origen$id[i], label = origen$label[i], items = 0L, relevant = 0L, error = conditionMessage(d)))
        registrar(origen$label[i], ": ", conditionMessage(d), nivel = "ERROR", carpeta_logs = carpeta_logs); next
      }
      d <- d[is.na(d$published_at) | (substr(d$published_at, 1, 10) >= t$start_date), ]
      buenas <- 0L
      transaccion(con, for (k in seq_len(nrow(d))) {
        n <- d[k, ]
        f <- if (is.na(origen$id[i])) consulta(con, "SELECT kind FROM news_sources WHERE domain = ? LIMIT 1", n$domain)$kind else fijas$kind[fijas$id == origen$id[i]]
        cl <- clasificar_noticia(n$title, n$excerpt, terminos, es_peruana(n$domain, c(f, "")[1]))
        if (is.null(cl)) next
        s <- if (is.na(origen$id[i])) fuente_de(con, tema, n$domain, n$outlet) else data.frame(id = origen$id[i], status = "habilitada")
        if (s$status == "excluida") next
        buenas <- buenas + 1L
        g <- guardar_noticia(con, tema, ciclo, n, s$id, origen$method[i], cl)
        if (!is.na(g)) { tot[["nuevas"]] <- tot[["nuevas"]] + 1L; tot[["historias"]] <- tot[["historias"]] + g }
      })
      tot[["revisadas"]] <- tot[["revisadas"]] + nrow(d); tot[["pertinentes"]] <- tot[["pertinentes"]] + buenas
      insertar(con, "news_run_sources", list(run_id = ciclo, source_id = origen$id[i], label = origen$label[i], items = nrow(d), relevant = buenas))
    }
    if (errores == nrow(origen)) stop("Ninguna fuente respondió. Compruebe la conexión a internet.")
    cerrar(if (errores > 0) "con_errores" else "correcto", if (errores > 0) paste(errores, "fuentes no respondieron") else NA)
    actualizar_estado_tema(con, tema)
    registrar("Noticias, fin: ", paste(names(tot), tot, sep = "=", collapse = ", "), ", errores=", errores, carpeta_logs = carpeta_logs)
  }, error = function(e) {
    cerrar("fallido", conditionMessage(e)); registrar("Noticias, ciclo fallido: ", conditionMessage(e), nivel = "ERROR", carpeta_logs = carpeta_logs); stop(e)
  })
  invisible(c(tot, errores = errores))
}

# Vuelve a aplicar las palabras del tema a lo ya guardado (tras cambiarlas). Lo que
# deja de coincidir se oculta, no se borra. No toca lo que descartó el usuario.
reclasificar_tema <- function(con, tema) {
  terminos <- consulta(con, "SELECT kind, label, term FROM news_topic_terms WHERE topic_id = ? ORDER BY id", tema)
  d <- consulta(con, "SELECT i.id, i.title, i.excerpt, s.domain, s.kind FROM news_item_topics x JOIN news_items i ON i.id = x.item_id JOIN news_sources s ON s.id = i.source_id
      WHERE x.topic_id = ? AND COALESCE(x.discarded, '') <> 'usuario'", tema)
  transaccion(con, for (i in seq_len(nrow(d))) {
    cl <- clasificar_noticia(d$title[i], d$excerpt[i], terminos, es_peruana(d$domain[i], d$kind[i]))
    if (is.null(cl)) DBI::dbExecute(con, "UPDATE news_item_topics SET discarded = 'reglas' WHERE item_id = ? AND topic_id = ?", params = list(d$id[i], tema))
    else DBI::dbExecute(con, "UPDATE news_item_topics SET discarded = NULL, relevance = ?, area = ?, categories = ?, matched_terms = ? WHERE item_id = ? AND topic_id = ?",
      params = list(cl$relevancia, cl$ambito, paste(cl$categorias, collapse = "|"), paste(sub("^=", "", cl$terminos), collapse = ", "), d$id[i], tema))
  })
}

# El usuario descarta una publicación que no corresponde, o la recupera.
descartar_noticia <- function(con, tema, noticia, descartar = TRUE) DBI::dbExecute(con,
  "UPDATE news_item_topics SET discarded = ? WHERE item_id = ? AND topic_id = ?", params = list(if (descartar) "usuario" else NA, noticia, tema))

# Publicaciones de un tema, con su fuente. Las de fuentes excluidas no se muestran.
noticias_tema <- function(con, tema, descartadas = FALSE) {
  consulta(con, "SELECT i.*, x.run_id, x.story_id, x.relevance, x.area, x.categories, x.matched_terms, s.name AS source, s.kind AS source_kind, z.origin, z.status AS source_status,
        COALESCE(i.published_at, i.consulted_at) AS fecha
      FROM news_item_topics x JOIN news_items i ON i.id = x.item_id JOIN news_sources s ON s.id = i.source_id
      JOIN news_topic_sources z ON z.source_id = s.id AND z.topic_id = x.topic_id
      WHERE x.topic_id = ? AND z.status <> 'excluida' AND COALESCE(x.discarded, '') = ? ORDER BY fecha DESC, i.id DESC", tema, if (descartadas) "usuario" else "")
}

# Fuentes del tema con el resultado de su última consulta y cuántas noticias aportan.
fuentes_tema <- function(con, tema) consulta(con, "SELECT s.id, s.name, s.kind, s.domain, s.method, s.url, z.origin, z.status, u.items, u.error,
      (SELECT COUNT(*) FROM news_item_topics x JOIN news_items i ON i.id = x.item_id WHERE x.topic_id = z.topic_id AND i.source_id = s.id AND x.discarded IS NULL) AS guardadas,
      (SELECT i.title FROM news_items i JOIN news_item_topics x ON x.item_id = i.id WHERE i.source_id = s.id AND x.topic_id = z.topic_id ORDER BY i.id DESC LIMIT 1) AS ejemplo,
      (SELECT i.url FROM news_items i JOIN news_item_topics x ON x.item_id = i.id WHERE i.source_id = s.id AND x.topic_id = z.topic_id ORDER BY i.id DESC LIMIT 1) AS ejemplo_url
    FROM news_topic_sources z JOIN news_sources s ON s.id = z.source_id
    LEFT JOIN news_run_sources u ON u.source_id = s.id AND u.run_id = (SELECT MAX(r.id) FROM news_runs r JOIN news_run_sources q ON q.run_id = r.id WHERE r.topic_id = z.topic_id AND q.source_id = s.id)
    WHERE z.topic_id = ? ORDER BY s.name", tema)

# Reúne las publicaciones del mismo hecho. Encabeza la primera que se publicó.
agrupar_historias <- function(d) {
  if (nrow(d) == 0) return(list())
  g <- lapply(split(d, d$story_id), function(x) x[order(x$fecha, x$id), ])
  unname(g[order(vapply(g, function(x) x$fecha[1], ""), decreasing = TRUE)])
}
