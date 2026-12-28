# Recopilación: consulta el portal de INDECI y descarga los PDF.
#
# Se combinan dos vías públicas: la biblioteca de archivos del portal (historial) y
# la página de emergencias (último reporte de cada una).

URL_BIBLIOTECA <- "https://portal.indeci.gob.pe/wp-json/wp/v2/media"
URL_EMERGENCIAS <- "https://portal.indeci.gob.pe/emergencias/"

# Petición con identificación genérica, pausa entre consultas y reintentos.
peticion_indeci <- function(url) {
  httr2::request(url) |>
    httr2::req_user_agent("INDECI-MONITOR/0.1 (uso local)") |>
    httr2::req_timeout(90) |>
    # HTTP/1.1 (valor 2 en curl): el servidor responde mal con HTTP/2.
    httr2::req_options(http_version = 2L) |>
    httr2::req_throttle(capacity = 5, fill_time_s = 5) |>
    httr2::req_retry(max_tries = 4, retry_on_failure = TRUE)
}

# Escribe una URL siempre de la misma forma, para poder comparar direcciones.
url_canonica <- function(url) {
  vapply(url, function(u) utils::URLencode(enc2utf8(utils::URLdecode(u))), "", USE.NAMES = FALSE)
}

tabla_archivos <- function(url = character(), publicado = NA_character_, referencia = character(), via = character()) {
  if (length(url) == 0) publicado <- character()
  data.frame(source_url = url, published_at = publicado, reference_date = referencia, found_via = via)
}

# Vía 1: biblioteca de archivos. Aporta el historial y la fecha de publicación.
# El portal declara más archivos de los que entrega (algunos no son públicos): esa
# diferencia se devuelve en el atributo "no_publicos" para dejar constancia.
listar_biblioteca <- function(departamento, desde) {
  paginas <- list(); pagina <- 1
  repeat {
    resp <- peticion_indeci(URL_BIBLIOTECA) |>
      httr2::req_url_query(search = departamento, media_type = "application",
                           after = paste0(desde, "T00:00:00"), per_page = 100, page = pagina,
                           orderby = "id", order = "asc", `_fields` = "id,date,source_url") |>
      httr2::req_perform()
    paginas[[pagina]] <- jsonlite::fromJSON(httr2::resp_body_string(resp, "UTF-8"))
    total <- as.integer(httr2::resp_header(resp, "X-WP-Total"))
    if (length(total) != 1 || is.na(total)) stop("El portal no informó el total de archivos.")
    if (pagina >= as.integer(httr2::resp_header(resp, "X-WP-TotalPages"))) break
    pagina <- pagina + 1
  }
  tabla <- do.call(rbind, Filter(is.data.frame, paginas))
  if (is.null(tabla)) {
    res <- tabla_archivos()
  } else {
    fecha <- sub("T", " ", tabla$date)
    res <- tabla_archivos(url_canonica(tabla$source_url), fecha, fecha, "biblioteca")
  }
  attr(res, "no_publicos") <- total - nrow(res)
  res
}

# Lee una página de resultados de emergencias (HTML) y devuelve sus reportes.
leer_pagina_emergencias <- function(html) {
  articulos <- rvest::html_elements(html, "section.list-news article")
  if (length(articulos) == 0) return(NULL)
  titulo <- rvest::html_text2(rvest::html_element(articulos, "h3"))
  url <- rvest::html_attr(rvest::html_element(articulos, "a.btn-download"), "href")
  m <- stringr::str_match(titulo, "(\\d{1,2})[/-](\\d{1,2})[/-](\\d{4})(?:.*?(\\d{1,2}):(\\d{2})\\s*HORAS)?")
  hora <- ifelse(is.na(m[, 5]), "00:00:00", sprintf("%02d:%s:00", as.integer(m[, 5]), m[, 6]))
  fecha <- ifelse(is.na(m[, 1]), NA, sprintf("%s-%02d-%02d %s", m[, 4], as.integer(m[, 3]), as.integer(m[, 2]), hora))
  ok <- !is.na(url) & !is.na(fecha)
  ok[ok] <- es_reporte_emergencia(url[ok])
  if (!any(ok)) return(tabla_archivos())
  tabla_archivos(url_canonica(url[ok]), NA_character_, fecha[ok], "pagina")
}

# Vía 2: página pública de emergencias. Muestra solo el último reporte de cada una,
# pero incluye algunos que la biblioteca no entrega. Va de lo más reciente a lo más
# antiguo; se detiene cuando una página ya no trae reportes desde la fecha pedida.
listar_pagina <- function(departamento, desde, max_paginas = 60) {
  res <- tabla_archivos()
  for (pagina in seq_len(max_paginas)) {
    url <- if (pagina == 1) URL_EMERGENCIAS else paste0(URL_EMERGENCIAS, "page/", pagina, "/")
    resp <- peticion_indeci(url) |>
      httr2::req_url_query(title = tolower(departamento), tipo_alerta = "") |>
      httr2::req_error(is_error = \(r) httr2::resp_status(r) >= 400 && !(httr2::resp_status(r) == 404 && pagina > 1)) |>
      httr2::req_perform()
    if (httr2::resp_status(resp) == 404) return(res)
    tabla <- leer_pagina_emergencias(httr2::resp_body_html(resp))
    if (is.null(tabla)) {
      if (pagina == 1) stop("La página de emergencias cambió de formato o llegó vacía.")
      return(res)
    }
    vigentes <- tabla[tabla$reference_date >= desde, ]
    res <- rbind(res, vigentes)
    if (nrow(tabla) > 0 && nrow(vigentes) == 0) return(res)
  }
  stop("La consulta de ", departamento, " superó ", max_paginas, " páginas: use una fecha más reciente.")
}

# Une ambas vías. La biblioteca va primero porque trae la fecha de publicación.
listar_archivos_indeci <- function(departamento, desde) {
  biblioteca <- listar_biblioteca(departamento, desde)
  res <- rbind(biblioteca, listar_pagina(departamento, desde))
  attr(res, "no_publicos") <- attr(biblioteca, "no_publicos")
  res
}

# ¿El nombre corresponde a un reporte de emergencia? (no a boletines ni avisos)
es_reporte_emergencia <- function(url) {
  nombre <- normalizar_texto(utils::URLdecode(basename(url)))
  grepl("^(REPORTE COMPLEMENTARIO|REPORTE PRELIMINAR|INFORME DE EMERGENCIA) ", nombre) &
    grepl("\\.pdf$", url, ignore.case = TRUE)
}

# Descarga un PDF a un archivo temporal y comprueba que realmente sea un PDF.
descargar_pdf <- function(url, destino) {
  peticion_indeci(url_canonica(url)) |> httr2::req_perform(path = destino)
  if (!identical(readBin(destino, "raw", 5), charToRaw("%PDF-"))) stop("El archivo recibido no es un PDF.")
  invisible(destino)
}
