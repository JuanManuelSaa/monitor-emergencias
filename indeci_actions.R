# Extracción de acciones de respuesta: tabla 4.1 y texto literal (4.2 y cronología).

ACCIONES_VACIAS <- data.frame(pagina = integer(), tipo = character(), ambito = character(), entidad = character(),
  detalle_entidad = character(), inicio = character(), fin = character(), accion = character(), fuente = character(),
  temas = character(), nota = character())

# Temas por palabras clave. Es una clasificación por reglas, no una interpretación.
TEMAS <- list(
  agua_saneamiento = paste0("AGUA POTABLE|AGUA SEGURA|CISTERNA|DESAGUE|ALCANTARILLAD|SANEAMIENTO BASICO|HIGIENE|LETRINA|",
    "BANOS? (QUIMICO|PORTATIL)|EPS |\\bEPS\\b|OTASS|\\bSUNASS\\b|\\bATU\\b|CLORO|CLORAD|HIDROJET|ABASTECIMIENTO DE AGUA|BUZON|LAVADO DE MANOS|",
    "AGUAS? (SERVIDA|RESIDUAL)|AGUA PARA CONSUMO|COLECTOR|RESIDUOS SOLIDOS|FUMIGA|VECTORES|TANQUES? DE AGUA|BIDON"),
  alojamiento = "ALBERGUE|CARPAS?\\b|TECHO|CALAMINA|REFUGIO|MODULOS? TEMPORAL|VIVIENDAS? TEMPORAL|FRAZADA|COLCHON|\\bBAH\\b|AYUDA HUMANITARIA|DAMNIFICAD[A-Z ]*EVACUA|EVACUA(R|CION) (A |DE )?(LA |LAS )?(PERSONA|FAMILIA|POBLACION)|(PERSONAS|FAMILIAS) EVACUADAS",
  medios_vida = "AGRICUL|AGRARI|AGRICOLA|CULTIVO|GANAD|PECUARI|RIEGO|\\bPESCA|PESQUER|COMERCIO|COMERCIANTE|SEMILLA|FORRAJE|MEDIOS DE VIDA|TRABAJA PERU|LLAMKASUN|EMPLEO|SEGURO AGR")
clasificar_temas <- function(x) {
  t <- normalizar_texto(x)
  # El nombre de ministerios no indica el tema de la acción.
  t <- gsub("MINISTERIO DE [A-Z ]*(SANEAMIENTO|RIEGO)|MINISTERIO DE COMERCIO", " ", t)
  k <- names(TEMAS)[vapply(TEMAS, grepl, NA, x = t)]
  if (length(k) == 0) NA_character_ else paste(k, collapse = ",")
}

# Convierte "11/12/2026" en "2026-12-11"; devuelve NA si no es una fecha válida.
fecha_iso <- function(x) {
  m <- stringr::str_match(x, "(\\d{1,2})\\s*/\\s*(\\d{1,2})\\s*/\\s*(\\d{4})")
  format(as.Date(sprintf("%s-%s-%s", m[, 4], m[, 3], m[, 2]), format = "%Y-%m-%d"))
}

extraer_tabla_acciones <- function(tablas) {
  res <- list(); cols <- NULL; pag <- 0; ancho <- 0
  for (t in tablas) {
    m <- t$texto; cab <- normalizar_texto(m[1, ])
    if (any(grepl("^ENTIDAD", cab)) && any(grepl("^ACCI", cab))) {
      sub <- if (nrow(m) > 1) normalizar_texto(m[2, ]) else cab
      cols <- list(entidad = grep("^ENTIDAD", cab)[1], inicio = grep("^INICIO", sub)[1], fin = grep("^FIN", sub)[1],
                   accion = grep("^ACCI", cab)[1], fuente = grep("^FUENTE", cab)[1])
      ini <- if (is.na(cols$inicio)) 2 else 3
      if (is.na(cols$inicio)) cols$inicio <- grep("^FECHA", cab)[1]
      ancho <- ncol(m)
    } else if (!is.null(cols) && t$pagina == pag + 1 && ncol(m) == ancho &&
               any(!is.na(fecha_iso(m[, cols$inicio])))) {
      ini <- 1                                       # continúa desde la página anterior
    } else next
    pag <- t$pagina
    v <- function(i, k) if (is.na(cols[[k]])) "" else m[i, cols[[k]]]
    for (i in seq_len(nrow(m))[seq_len(nrow(m)) >= ini]) {
      if (v(i, "accion") == "" && v(i, "entidad") == "") next
      f1 <- fecha_iso(v(i, "inicio")); f2 <- fecha_iso(v(i, "fin"))
      nota <- c(if (v(i, "accion") == "") "La acción está vacía en el PDF.",
                if (v(i, "entidad") == "") "La entidad está vacía en el PDF.",
                if (is.na(f1) && v(i, "inicio") != "") paste("Fecha de inicio no reconocida:", v(i, "inicio")),
                if (!is.na(f1) && !is.na(f2) && f2 < f1) "La fecha de fin es anterior a la de inicio.")
      res[[length(res) + 1]] <- data.frame(pagina = t$pagina, tipo = "tabla", ambito = NA_character_, entidad = v(i, "entidad"),
        detalle_entidad = NA_character_, inicio = f1, fin = f2, accion = v(i, "accion"), fuente = v(i, "fuente"),
        temas = clasificar_temas(v(i, "accion")), nota = if (length(nota)) paste(nota, collapse = " ") else NA_character_)
    }
  }
  if (length(res) == 0) ACCIONES_VACIAS else do.call(rbind, res)
}

PIE_PAGINA <- paste0("^\\s*(Distribuci.n:|CENTRO DE OPERACIONES DE EMERGENCIA NACIONAL\\s*$|Av\\. ?El Sol|Tel\\. ?\\+|COEN Per|",
                     "P ?.? ?g ?i ?n ?a \\d+|\\d{1,3}\\s*$)")

# Líneas de las secciones narrativas, con su página y sangría.
lineas_narrativas <- function(paginas) {
  l <- strsplit(paginas, "\n", fixed = TRUE)
  d <- data.frame(pagina = rep(seq_along(l), lengths(l)), linea = unlist(l))
  d <- d[!grepl(PIE_PAGINA, d$linea, ignore.case = TRUE) & trimws(d$linea) != "", ]
  s <- trimws(d$linea)
  marca <- function(p, ...) grep(p, s, ignore.case = TRUE, perl = TRUE, ...)
  ini <- marca("^4\\s*\\.\\s*2\\.?\\s+\\w"); if (length(ini) == 0) ini <- marca("^4\\s*\\.\\s*1\\.?\\s+Acciones")
  if (length(ini) == 0) ini <- marca("^4\\s*\\.\\s*ACCIONES DE RESPUESTA")
  usar <- rep(FALSE, nrow(d))
  if (length(ini) > 0) {
    fin <- marca("^5\\s*\\.\\s*FUENTE"); fin <- fin[fin > ini[1]]
    if (length(fin) > 0) usar[(ini[1] + 1):(fin[1] - 1)] <- TRUE
  }
  cron <- marca("^CRONOLOG.A DE ACCIONES")
  for (k in cron) {
    fin <- marca("^ANEXO\\s*N?.?\\s*\\d"); fin <- c(fin[fin > k], nrow(d) + 1)[1]
    if (fin > k + 1) usar[(k + 1):(fin - 1)] <- TRUE
  }
  d$sangria <- nchar(sub("\\S.*$", "", d$linea)); d$t <- stringr::str_squish(d$linea)
  d[usar, ]
}

INSTITUCION <- paste0("^(Ministerio|Municipalidad|Gobierno|Instituto|Direcci.n|Ej.rcito|Polic.a|Fuerza|Marina|Presidencia|",
  "Superintendencia|Autoridad|Programa|Organismo|Seguro|Cuerpo|Centro de Operaciones|Oficina|MIN[A-Z]+|M[PD]\\.? |GORE|Unidad|Red |Gerencia)")

extraer_texto_acciones <- function(paginas) {
  d <- lineas_narrativas(paginas)
  res <- list(); ambito <- entidad <- sub <- fecha <- NA_character_; intro <- ""; item <- NULL; esperar <- FALSE; sangria_fecha <- Inf
  cerrar <- function() {
    if (!is.null(item)) res[[length(res) + 1]] <<- data.frame(pagina = item$pagina, tipo = "texto", ambito = ambito,
      entidad = entidad, detalle_entidad = if (is.na(sub) || sub == "") NA_character_ else sub, inicio = fecha, fin = NA_character_,
      accion = item$t, fuente = if (intro == "") NA_character_ else intro, temas = clasificar_temas(item$t),
      nota = if (is.na(entidad)) "No se identificó la institución." else NA_character_)
    item <<- NULL
  }
  for (i in seq_len(nrow(d))) {
    t <- d$t[i]
    if (grepl("^(NACIONAL|REGIONAL|LOCAL)$", t)) {
      cerrar(); ambito <- t; entidad <- sub <- fecha <- NA_character_; intro <- ""; esperar <- TRUE; next
    }
    if (grepl("^Actualizado al|^\\d{1,2}:\\d{2} *(horas|hrs)\\.?$|^\\d{1,2}/\\d{1,2}/\\d{4}$|^\\d{1,2} de [a-z]+ (de|del) \\d{4}$", t, ignore.case = TRUE)) {
      cerrar(); next
    }
    if (grepl("^✓", t)) { cerrar(); sub <- NA_character_; esperar <- FALSE; next }
    vineta <- stringr::str_match(t, "^([•▪●\\-–])\\s*(.*)$")
    if (!is.na(vineta[1])) {
      cerrar(); esperar <- FALSE
      if (grepl("^\\d{1,2}\\s*/\\s*\\d{1,2}\\s*/\\s*\\d{4}\\.?$", vineta[3])) { fecha <- fecha_iso(vineta[3]); sub <- NA_character_; sangria_fecha <- d$sangria[i]; next }
      if (vineta[3] != "") item <- list(pagina = d$pagina[i], t = vineta[3], sangria = d$sangria[i])
      next
    }
    if (!is.null(item) && d$sangria[i] > item$sangria) { item$t <- paste(item$t, t); next }
    cerrar()
    if (grepl("inform. que|inform. lo siguiente|informa lo siguiente|informa que", intro) == FALSE &&
        (grepl("^(El|La|Los|Las|Mediante|Seg.n) ", t) || (intro != "" && !grepl(":$", intro)))) {
      intro <- trimws(paste(intro, t)); esperar <- FALSE; next
    }
    if (esperar) { entidad <- if (is.na(entidad)) t else paste(entidad, t); sub <- NA_character_; next }
    # Una institución al nivel de la viñeta de fecha (o más a la izquierda) inicia un
    # bloque nuevo; más a la derecha es una dependencia de la institución actual.
    if (grepl(INSTITUCION, t) && (is.na(fecha) || d$sangria[i] <= sangria_fecha)) {
      entidad <- t; sub <- fecha <- NA_character_; intro <- ""; next
    }
    sub <- if (is.na(sub) || (length(res) > 0 && identical(res[[length(res)]]$detalle_entidad, sub))) t else paste(sub, t)
  }
  cerrar()
  if (length(res) == 0) ACCIONES_VACIAS else do.call(rbind, res)
}

# Los informes omiten datos personales: estos textos remiten al PDF original.
tiene_datos_personales <- function(x) {
  !is.na(x) & grepl(paste0("\\bDNI\\b|identificad[oa]s? (con|como)|en vida fue|iniciales|",
    "(ciudadan|se.or|cuerpo|v.ctima|fallecid|menor|occis)[^.]{0,90}(\\(\\d{1,3}( a.os)?\\)|\\b[A-Z]\\. ?[A-Z]\\.)"),
    x, ignore.case = TRUE, perl = TRUE)
}