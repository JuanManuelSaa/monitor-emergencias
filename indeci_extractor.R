# Extracción: por ahora, solo el encabezado que identifica cada reporte.
# La extracción de daños y acciones se añadirá tras auditar resumen_indeci.R.

PATRON_NUMERO <- "N\\s*[.,]?\\s*[°ºo]?\\s*[.,]?\\s*"
# "R?": INDECI ha publicado encabezados con la errata "EPORTE".
PATRON_TIPO <- "(R?EPORTE\\s+COMPLEMENTARIO|(?:R?EPORTE|INFORME)\\s+PRELIMINAR|INFORME\\s+DE\\s+EMERGENCIA)"
PATRON_EMISION <- paste0("\\s*[-–—]\\s*(\\d{1,2}/\\d{1,2}/\\d{4})\\s*/\\s*COEN\\s*[-–—]\\s*INDECI\\s*/?\\s*",
                         "(\\d{1,2}:\\d{2})\\s*HORAS?")
PATRON_SECUENCIA <- paste0("\\(\\s*(?:REPORTE|INFORME)\\s*", PATRON_NUMERO, "(\\d+)\\s*\\)")

# "INFORME PRELIMINAR" es la misma serie numerada que "REPORTE PRELIMINAR".
tipo_canonico <- function(x) {
  sub("^(EPORTE|INFORME(?= PRELIMINAR))", "REPORTE", toupper(stringr::str_squish(x)), perl = TRUE)
}

# Lee el texto de un PDF, una cadena por página.
leer_paginas <- function(ruta) suppressMessages(pdftools::pdf_text(ruta))

# Separa "LLUVIAS INTENSAS EN EL DISTRITO DE LA CRUZ - TUMBES" en sus partes.
# Devuelve NULL si el título no sigue esa forma.
interpretar_titulo <- function(titulo) {
  m <- stringr::str_match(titulo, stringr::regex(paste0(
    "^(.+?)\\s+EN\\s+(?:EL|LA|LOS|LAS)\\s+(DISTRITO|PROVINCIA|DEPARTAMENTO)S?\\s+",
    "(?:DE\\s+|DEL\\s+)?(.+?)\\s*[-–—]\\s*([^-–—]+?)\\s*$"), ignore_case = TRUE))
  if (is.na(m[1])) {
    # Los reportes departamentales a veces omiten el guion final.
    d <- stringr::str_match(titulo, stringr::regex(
      "^(.+?)\\s+EN\\s+EL\\s+DEPARTAMENTO\\s+DE\\s+([^-–—]+?)\\s*$", ignore_case = TRUE))
    if (is.na(d[1])) return(NULL)
    m <- c(d[1], d[2], "DEPARTAMENTO", d[3], d[3])
  }
  list(evento = toupper(m[2]), ambito = toupper(m[3]), lugar = toupper(m[4]), departamento = toupper(m[5]))
}

# Interpreta el encabezado a partir del texto de las páginas. Lanza un error
# descriptivo si falta un dato obligatorio: nunca completa datos por su cuenta.
extraer_encabezado <- function(paginas) {
  texto <- stringr::str_squish(paste(utils::head(paginas, 1), collapse = " "))
  m <- stringr::str_match(texto, stringr::regex(paste0(
    PATRON_TIPO, "\\s*", PATRON_NUMERO, "(\\d+)", PATRON_EMISION,
    "\\s*(?:", PATRON_SECUENCIA, ")?\\s*(.+?)\\s*1\\s*\\.\\s*HECHOS"), ignore_case = TRUE))
  if (is.na(m[1])) stop("No se reconoció el encabezado del reporte.")
  titulo <- toupper(m[7])
  partes <- interpretar_titulo(titulo)
  if (is.null(partes)) stop("Título con formato no previsto: ", titulo)
  emitido <- as.POSIXct(paste(m[4], m[5]), format = "%d/%m/%Y %H:%M", tz = ZONA_HORARIA)
  if (is.na(emitido)) stop("Fecha u hora de emisión no válida: ", m[4], " ", m[5])
  tipo <- tipo_canonico(m[2])
  c(list(tipo = tipo, numero = as.integer(m[3]),
         emitido = format(emitido, "%Y-%m-%d %H:%M:%S"),
         secuencia = as.integer(m[6]), titulo = titulo), partes)
}

# Reportes anteriores de la misma serie que el documento cita como fuente.
extraer_citas <- function(paginas) {
  texto <- stringr::str_squish(paste(paginas, collapse = " "))
  m <- stringr::str_match_all(texto, stringr::regex(paste0(
    PATRON_TIPO, "\\s*", PATRON_NUMERO, "(\\d+)", PATRON_EMISION,
    "\\s*(?:", PATRON_SECUENCIA, ")?"), ignore_case = TRUE))[[1]]
  unique(data.frame(tipo = tipo_canonico(m[, 2]), numero = as.integer(m[, 3]),
                    anio = as.integer(substr(m[, 4], nchar(m[, 4]) - 3, nchar(m[, 4]))),
                    secuencia = as.integer(m[, 6])))
}

# Fechas del suceso según la sección HECHOS, ordenadas y separadas por comas.
extraer_ocurrencia <- function(paginas) {
  s <- stringr::str_match(paste(paginas, collapse = "\n"), "(?s)1\\s*\\.\\s*HECHOS(.*?)(?:\n\\s*2\\s*\\.\\s*UBICACI|$)")[2]
  d <- as.Date(stringr::str_extract_all(s, "\\b\\d{1,2}/\\d{1,2}/\\d{4}\\b")[[1]], format = "%d/%m/%Y")
  paste(format(sort(unique(d))), collapse = ",")
}