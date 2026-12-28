# NOTICIAS, recopilación: consulta las fuentes y devuelve publicaciones con la misma
# forma, sin decidir si interesan. Solo usa canales que las páginas ofrecen para ello
# (RSS y páginas públicas) y que su robots.txt permite. No descarga artículos completos.

NOTICIAS_VACIAS <- data.frame(title = character(), url = character(), published_at = character(), author = character(),
                              excerpt = character(), domain = character(), outlet = character())
MAX_EXTRACTO <- 400
MESES_CORTOS <- c(jan = 1, ene = 1, feb = 2, mar = 3, apr = 4, abr = 4, may = 5, jun = 6, jul = 7, aug = 8, ago = 8, sep = 9, set = 9,
                  oct = 10, nov = 11, dec = 12, dic = 12)
MESES <- c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio", "agosto", "septiembre", "octubre", "noviembre", "diciembre")

# "Sun, 27 Dec 2026 19:17:57 +0000" (o "27 Dic 2026 ...") a hora de Perú. NA si no se entiende.
fecha_rss <- function(x) {
  m <- stringr::str_match(x, "(\\d{1,2})\\s+([A-Za-z]{3})[a-z]*\\.?\\s+(\\d{4})\\s+(\\d{1,2}):(\\d{2})(?::(\\d{2}))?\\s*([+-]\\d{4}|[A-Z]+)?")
  mes <- MESES_CORTOS[tolower(m[, 3])]
  utc <- ISOdatetime(as.integer(m[, 4]), mes, as.integer(m[, 2]), as.integer(m[, 5]), as.integer(m[, 6]), 0, tz = "UTC")
  zona <- m[, 8]; desfase <- rep(0, length(x)); num <- !is.na(zona) & grepl("^[+-]", zona)
  desfase[num] <- ifelse(substr(zona[num], 1, 1) == "-", -1, 1) * (as.integer(substr(zona[num], 2, 3)) * 60 + as.integer(substr(zona[num], 4, 5)))
  format(utc - desfase * 60, "%Y-%m-%d %H:%M:%S", tz = ZONA_HORARIA)
}

# Quita etiquetas HTML y espacios. 'largo' corta por palabra completa.
texto_plano <- function(x, largo = Inf) {
  x <- vapply(x, function(s) {
    if (is.na(s) || !nzchar(trimws(s))) return(NA_character_)
    if (grepl("[<&]", s)) s <- tryCatch(rvest::html_text2(xml2::read_html(paste0("<div>", s, "</div>"))), error = function(e) gsub("<[^>]+>", " ", s))
    s <- stringr::str_squish(gsub("\u00a0", " ", s))
    if (nzchar(s)) s else NA_character_
  }, "", USE.NAMES = FALSE)
  if (is.finite(largo)) x <- ifelse(!is.na(x) & nchar(x) > largo, paste0(sub("\\s+\\S*$", "", substr(x, 1, largo)), "..."), x)
  x
}

dominio <- function(url) sub("^(www|m|amp)\\.", "", tolower(sub("^[a-z]+://([^/:?#]+).*$", "\\1", url, ignore.case = TRUE)))

# Misma página escrita de formas distintas = misma clave.
clave_url <- function(url) {
  fija <- grepl("#emision=", url, fixed = TRUE)
  u <- ifelse(fija, url, sub("#.*$", "", url))
  u <- gsub("([?&])(utm_[^&]*|fbclid=[^&]*|gclid=[^&]*|ocid=[^&]*|outputType=[^&]*)", "\\1", u)
  u <- gsub("[?&]+$", "", gsub("([?&])&+", "\\1", u))
  resto <- sub("^[a-z]+://[^/?#]+", "", u, ignore.case = TRUE)
  paste0(dominio(u), sub("/+$", "", resto))
}

armar_noticias <- function(title, url, published_at, author = NA_character_, excerpt = NA_character_, outlet = NA_character_) {
  if (length(title) == 0) return(NOTICIAS_VACIAS)
  d <- data.frame(title = texto_plano(title), url = trimws(url), published_at = published_at, author = texto_plano(author, 120),
                  excerpt = texto_plano(excerpt, MAX_EXTRACTO), domain = dominio(trimws(url)), outlet = outlet)
  d[!is.na(d$title) & grepl("^https?://", d$url), ]
}

leer_rss <- function(texto) {
  x <- xml2::read_xml(texto, options = c("NOBLANKS", "NOWARNING", "NOERROR"))
  it <- xml2::xml_find_all(x, "//*[local-name()='item']")
  if (length(it) == 0) {
    if (!grepl("rss|RDF|feed", xml2::xml_name(x))) stop("La respuesta no es un RSS.")
    return(NOTICIAS_VACIAS)
  }
  campo <- function(n) xml2::xml_text(xml2::xml_find_first(it, paste0("./*[local-name()='", n, "']")))
  armar_noticias(campo("title"), campo("link"), fecha_rss(campo("pubDate")), campo("creator"), campo("description"), campo("Source"))
}

# Buscador de noticias de Bing (RSS para uso personal y no comercial). El enlace pasa
# por Bing: se recupera la dirección original del medio.
leer_bing <- function(texto) {
  d <- leer_rss(texto)
  m <- stringr::str_match(d$url, "[?&]url=([^&]+)")[, 2]
  d$url <- ifelse(is.na(m), d$url, vapply(m, function(u) if (is.na(u)) "" else utils::URLdecode(u), ""))
  d$domain <- dominio(d$url)
  d[grepl("^https?://", d$url) & d$domain != "bing.com", ]
}

# Página "Noticias" de una institución en gob.pe.
leer_gob_pe <- function(texto) {
  h <- xml2::read_html(texto)
  li <- xml2::xml_find_all(h, "//li[.//time[@datetime] and .//h3//a[contains(@href, '/noticias/')]]")
  if (length(li) == 0) stop("La página de noticias cambió de formato.")
  a <- xml2::xml_find_first(li, ".//h3//a[contains(@href, '/noticias/')]")
  armar_noticias(xml2::xml_text(a), paste0("https://www.gob.pe", xml2::xml_attr(a, "href")),
    substr(xml2::xml_attr(xml2::xml_find_first(li, ".//time"), "datetime"), 1, 19),
    excerpt = xml2::xml_text(xml2::xml_find_first(li, ".//div[contains(@id, '-description')]")))
}

# Discusión diagnóstica mensual de la NOAA, en español. Una publicación por emisión.
leer_noaa <- function(texto, url) {
  t <- stringr::str_squish(gsub("\u00a0", " ", xml2::xml_text(xml2::read_html(texto))))
  f <- stringr::str_match(t, "(\\d{1,2}) de ([a-z]+) de (\\d{4})\\s+Estatus del Sistema de alerta del ENSO:\\s*(.+?)\\s+Sinopsis:\\s*(.+?\\.)\\s")
  if (is.na(f[1])) stop("La página de la NOAA cambió de formato.")
  dia <- sprintf("%s-%02d-%02d", f[4], match(tolower(f[3]), MESES), as.integer(f[2]))
  armar_noticias(paste0("Discusión diagnóstica del ENSO: ", f[5], " (", f[2], " de ", f[3], " de ", f[4], ")"),
                 paste0(url, "#emision=", dia), dia, excerpt = f[6])
}

peticion_noticias <- function(url) {
  httr2::request(url) |>
    httr2::req_user_agent("INDECI-MONITOR/0.1 (uso local)") |>
    httr2::req_timeout(30) |>
    httr2::req_options(http_version = 2L) |>
    httr2::req_throttle(capacity = 2, fill_time_s = 3) |>        # por sitio
    httr2::req_retry(max_tries = 2, retry_on_failure = TRUE)
}
url_bing <- function(consulta) paste0("https://www.bing.com/news/search?q=", utils::URLencode(consulta, reserved = TRUE), "&format=rss&setlang=es&cc=PE")

# Consulta varias direcciones a la vez (como máximo una espera corta por sitio).
# Devuelve una lista: texto de la respuesta, o un error que no detiene a las demás.
consultar_noticias <- function(urls) {
  if (length(urls) == 0) return(list())
  r <- httr2::req_perform_parallel(lapply(urls, peticion_noticias), on_error = "continue", max_active = 6, progress = FALSE)
  lapply(r, function(x) if (inherits(x, "error")) simpleError(conditionMessage(x)) else
    tryCatch(enc2utf8(httr2::resp_body_string(x, "UTF-8")), error = function(e) e))
}

leer_fuente <- function(metodo, texto, url) switch(metodo, rss = leer_rss(texto), `gob.pe` = leer_gob_pe(texto),
  noaa = leer_noaa(texto, url), bing = leer_bing(texto), stop("Mecanismo desconocido: ", metodo))
