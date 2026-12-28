# NOTICIAS, temas: configuración inicial y cambios que hace el usuario desde la pantalla.

LUGARES_PERU <- c("peru", "peruan*", "tumbes", "piura", "lambayeque", "chiclayo", "la libertad", "trujillo", "ancash", "chimbote", "huaraz", "lima", "callao", "ica",
  "arequipa", "moquegua", "tacna", "cajamarca", "amazonas", "san martin", "loreto", "iquitos", "ucayali", "pucallpa", "huanuco", "pasco", "junin", "huancayo", "huancavelica",
  "ayacucho", "apurimac", "cusco", "puno", "juliaca", "madre de dios", "sullana", "talara", "paita", "sechura", "chulucanas", "catacaos", "zarumilla", "chosica", "titicaca",
  "enfen", "indeci", "midagri", "imarpe", "cenepred", "sedapal", "poder ejecutivo", "congreso de la republica")

# Tema inicial. "Fenómeno El Niño" abarca tanto el exceso como la falta de agua.
TEMA_EL_NINO <- list(nombre = "Fenómeno El Niño en Perú", ambito = "Perú", frecuencia = "diaria", desde = "2026-11-01",
  directo = c("fenomeno el nino", "fenomeno del nino", "fenomeno de el nino", "=El Niño", "nino costero", "nino global", "enfen", "=ENSO", "=FEN"),
  asociado = c("lluvias intensas", "lluvias fuertes", "fuertes lluvias", "intensas lluvias", "temporada de lluvias", "lluvias", "huaico*", "inundaci*", "inundad*", "inundo", "desborde*", "desbordo", "crecida*",
    "deslizamiento*", "activacion de quebrada*", "sequia*", "deficit hidrico", "estres hidrico", "escasez de agua", "falta de lluvias", "ausencia de lluvias", "emergencia hidrica",
    "crisis hidrica", "reservorio*", "incendios forestales", "dengue", "oleaje* anomalo*", "temperatura del mar", "ola de calor", "anchoveta"),
  excluir = c("Niño Jesús", "Niño Dios", "Niño Manuelito", "El Niño Compadrito", "El Niño Guerrero", "El Niño y la Virgen", "sequía de títulos", "sequía de goles", "sequía goleadora", "Elmer Cuba"),
  busqueda = c("fenómeno El Niño Perú", "El Niño costero ENFEN", "El Niño sequía déficit hídrico Perú", "El Niño agricultura Perú", "lluvias huaicos inundaciones Perú", "Senamhi lluvias alerta",
    "sequía sur Perú Puno", "El Niño emergencia Piura Tumbes Lambayeque", "El Niño pesca anchoveta Perú", "dengue lluvias Perú"),
  categoria = list(
    "Pronósticos y estado del fenómeno" = c("pronostico*", "preve", "preven", "probabilidad*", "enfen", "=ENSO", "comunicado oficial", "magnitud", "temperatura del mar", "anomalia*", "escenario*", "debilita*", "=NOAA", "climatic*", "meteorolog*", "monitore*"),
    "Alertas" = c("alerta*", "aviso meteorologico", "umbral", "advierte*", "nivel rojo", "nivel naranja", "peligro inminente"),
    "Lluvias, inundaciones y huaicos" = c("lluvia*", "huaico*", "inunda*", "desborde*", "desbordo", "crecida*", "deslizamiento*", "quebrada*"),
    "Sequía y déficit hídrico" = c("sequia*", "deficit hidrico", "estres hidrico", "escasez de agua", "falta de lluvias", "ausencia de lluvias", "emergencia hidrica", "crisis hidrica", "reservorio*", "incendios forestales"),
    "Agricultura y ganadería" = c("agricol*", "agricult*", "agrari*", "agro*", "cultivo*", "cosecha*", "ganader*", "ganado", "hectarea*", "midagri", "seguro agrario", "productores", "uva*", "arroz", "palto*"),
    "Pesca y mar" = c("pesca*", "pesquer*", "anchoveta", "oleaje*", "imarpe", "=Produce", "=PRODUCE", "peces", "conchas de abanico", "aves marinas", "playas", "naviera*", "cabotaje"),
    "Infraestructura y servicios" = c("carretera*", "puente*", "via", "vias", "transito", "luz", "electric*", "aeropuerto*", "panamericana", "vivienda*", "colegio*", "hospital*", "defensas riberenas", "descolmatacion", "cauce*", "presas", "agua potable", "energia electrica", "obras", "infraestructura"),
    "Salud" = c("dengue", "salud", "minsa", "essalud", "enfermedad*", "leptospirosis", "ola de calor"),
    "Preparación y respuesta" = c("prevencion", "simulacro*", "ayuda humanitaria", "damnificad*", "albergue*", "rescat*", "indeci", "coen", "brigada*", "maquinaria", "defensa civil", "evacua*", "capacita*", "preparacion", "prepararse", "se preparan", "preventiv*", "medidas de prevencion", "riesgo de desastres", "conocimiento del riesgo", "simulacion*"),
    "Medidas de gobierno" = c("estado de emergencia", "decreto*", "presupuesto", "ejecutivo", "ministro", "ministra", "ministerio", "gobierno regional", "gobernador*", "congreso", "transferencia*", "contraloria", "gobierno aprueba", "medidas extraordinarias", "autoridades electas"),
    "Economía" = c("=PBI", "econom*", "inflacion", "precio*", "exportaci*", "bcr*", "inversion*", "pobreza", "empleo", "empresas", "laboral*", "=MEF"),
    "Bonos y subsidios" = c("bono*", "subsidio*")))

gobpe <- function(nombre, sigla) data.frame(name = nombre, kind = "institucion", method = "gob.pe", url = paste0("https://www.gob.pe/institucion/", sigla, "/noticias"))
rss <- function(nombre, tipo, url) data.frame(name = nombre, kind = tipo, method = "rss", url = url)
# Fuentes habituales comprobadas el 27/12/2026.
FUENTES_EL_NINO <- function() rbind(
  gobpe("SENAMHI", "senamhi"), gobpe("INDECI", "indeci"), gobpe("Autoridad Nacional del Agua (ANA)", "ana"), gobpe("Instituto Geofísico del Perú (IGP)", "igp"),
  gobpe("IMARPE", "imarpe"), gobpe("CENEPRED", "cenepred"), gobpe("Ministerio de Desarrollo Agrario y Riego", "midagri"), gobpe("Ministerio del Ambiente", "minam"),
  gobpe("Ministerio de Salud", "minsa"), gobpe("Ministerio de Vivienda", "vivienda"), gobpe("Presidencia del Consejo de Ministros", "pcm"),
  rss("ENFEN", "institucion", "https://enfen.imarpe.gob.pe/feed/"),
  data.frame(name = "NOAA, Centro de Predicciones Climáticas", kind = "institucion", method = "noaa", url = "https://www.cpc.ncep.noaa.gov/products/analysis_monitoring/enso_advisory/ensodisc_Sp.shtml"),
  rss("Andina", "medio nacional", "https://andina.pe/agencia/rss.aspx"), rss("El Comercio", "medio nacional", "https://elcomercio.pe/arcio/rss/"),
  rss("Gestión", "medio nacional", "https://gestion.pe/arcio/rss/"), rss("Correo", "medio nacional", "https://diariocorreo.pe/arcio/rss/"),
  rss("Correo, ediciones regionales", "medio regional", "https://diariocorreo.pe/arcio/rss/category/edicion/"), rss("Perú21", "medio nacional", "https://peru21.pe/arcio/rss/"),
  rss("La República", "medio nacional", "https://larepublica.pe/rss/sociedad.xml"), rss("RPP", "medio nacional", "https://rpp.pe/rss"),
  rss("Infobae Perú", "medio nacional", "https://www.infobae.com/arc/outboundfeeds/rss/category/peru/?outputType=xml"),
  rss("Inforegión", "especializado", "https://www.inforegion.pe/feed/"), rss("Actualidad Ambiental", "especializado", "https://www.actualidadambiental.pe/feed/"),
  rss("Mongabay Latam", "especializado", "https://es.mongabay.com/feed/"), rss("El Tiempo (Piura)", "medio regional", "https://eltiempo.pe/feed/"),
  rss("Walac (Piura)", "medio regional", "https://walac.pe/feed/"), rss("Radio Cutivalú (Piura)", "medio regional", "https://www.cutivalu.pe/feed/"),
  rss("BBC Mundo", "medio internacional", "https://feeds.bbci.co.uk/mundo/rss.xml"), rss("RFI Américas", "medio internacional", "https://www.rfi.fr/es/am%C3%A9ricas/rss"))

guardar_terminos <- function(con, tema, tipo, terminos, etiqueta = "") {
  terminos <- unique(trimws(terminos)); terminos <- terminos[nzchar(gsub("[=* ]", "", terminos))]
  DBI::dbExecute(con, "DELETE FROM news_topic_terms WHERE topic_id = ? AND kind = ? AND label = ?", params = list(tema, tipo, etiqueta))
  for (t in terminos) insertar(con, "news_topic_terms", list(topic_id = tema, kind = tipo, label = etiqueta, term = t))
}

# Crea un tema. 'x' tiene la forma de TEMA_EL_NINO.
crear_tema <- function(con, x) {
  if (!nzchar(trimws(x$nombre))) stop("Escriba el nombre del tema.")
  if (length(x$directo) == 0) stop("Escriba al menos una palabra o frase que identifique el tema.")
  if (consulta(con, "SELECT COUNT(*) FROM news_topics WHERE lower(name) = lower(?)", trimws(x$nombre))[[1]] > 0) stop("Ya existe un tema con ese nombre.")
  transaccion(con, {
    id <- insertar(con, "news_topics", list(name = trimws(x$nombre), scope = x$ambito, frequency = x$frecuencia, status = "activo", start_date = x$desde, created_at = ahora_lima()))
    for (k in c("directo", "asociado", "excluir", "busqueda")) guardar_terminos(con, id, k, x[[k]])
    guardar_terminos(con, id, "lugar", LUGARES_PERU)
    for (n in names(x$categoria)) guardar_terminos(con, id, "categoria", x$categoria[[n]], n)
  })
  id
}

# Añade una fuente habitual con RSS o página de gob.pe, tras comprobar que funciona.
agregar_fuente <- function(con, tema, nombre, tipo, url, metodo = NULL, consultar = consultar_noticias) {
  nombre <- trimws(nombre); url <- trimws(url)
  if (!nzchar(nombre)) stop("Escriba el nombre de la fuente.")
  if (!grepl("^https?://[^/]+\\.[^/]+", url)) stop("La dirección debe empezar con https://")
  if (is.null(metodo)) {
    metodo <- if (grepl("gob\\.pe/institucion/[^/]+/noticias", url)) "gob.pe" else "rss"
    r <- consultar(url)[[1]]
    if (inherits(r, "error")) stop("La dirección no responde.")
    n <- tryCatch(nrow(leer_fuente(metodo, r, url)), error = function(e) stop("Esa dirección no es un RSS ni una página de noticias de gob.pe. Busque en el sitio el enlace «RSS» o pruebe añadiendo /feed/."))
    if (n == 0) stop("La dirección responde, pero no contiene noticias.")
  }
  transaccion(con, {
    s <- consulta(con, "SELECT id FROM news_sources WHERE url = ?", url)$id
    if (length(s) == 0) s <- insertar(con, "news_sources", list(name = nombre, kind = tipo, domain = dominio(url), method = metodo, url = url, created_at = ahora_lima()))
    DBI::dbExecute(con, "INSERT INTO news_topic_sources VALUES (?, ?, 'habitual', 'habilitada', ?)
        ON CONFLICT (topic_id, source_id) DO UPDATE SET origin = 'habitual', status = 'habilitada', updated_at = excluded.updated_at", params = list(tema, s, ahora_lima()))
  })
  invisible(s)
}

estado_fuente <- function(con, tema, fuente, estado) DBI::dbExecute(con,
  "UPDATE news_topic_sources SET status = ?, updated_at = ? WHERE topic_id = ? AND source_id = ?", params = list(estado, ahora_lima(), tema, fuente))

# Crea el tema inicial la primera vez. No toca nada si ya hay temas.
preparar_noticias <- function(con) {
  if (DBI::dbGetQuery(con, "SELECT COUNT(*) FROM news_topics")[[1]] > 0) return(invisible(FALSE))
  id <- crear_tema(con, TEMA_EL_NINO); f <- FUENTES_EL_NINO()
  for (i in seq_len(nrow(f))) agregar_fuente(con, id, f$name[i], f$kind[i], f$url[i], f$method[i])
  invisible(TRUE)
}
