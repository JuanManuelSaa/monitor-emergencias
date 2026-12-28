# Extracción de cifras: daños por distrito, albergues y ayuda humanitaria.
# Regla general: una celda vacía NO genera registro (dato no reportado); un "0"
# escrito por INDECI sí se guarda como cero.

# Interpreta un número tal como lo escribe INDECI (coma = miles, punto = decimal).
# Devuelve el valor y, si hay duda, una nota. Nunca descarta el texto original.
leer_numero <- function(x) {
  t <- gsub("\\s+", " ", trimws(x))
  r <- function(v, nota = NA_character_) list(valor = v, nota = nota)
  if (grepl("^\\d+$", t)) return(r(as.numeric(t)))
  if (grepl("^\\d{1,3}([ ,]\\d{3})+(\\.\\d+)?$", t)) return(r(as.numeric(gsub("[ ,]", "", t))))
  if (grepl("^\\d+\\.\\d{3}$", t)) return(r(as.numeric(t), "Número ambiguo: el punto puede indicar miles o decimales."))
  if (grepl("^\\d+[.,]\\d+$", t)) return(r(as.numeric(sub(",", ".", t))))
  r(NA_real_, "No se pudo interpretar como número.")
}

# Traduce el encabezado de una columna a un indicador. 'sector' agrupa; 'indicador'
# es el nombre uniforme (corrige variantes de género, número, tildes y erratas).
clasificar_columna <- function(encabezado) {
  partes <- c("", strsplit(encabezado, " > ", fixed = TRUE)[[1]])     # el encabezado puede estar vacío
  hoja <- normalizar_texto(gsub("\\([^)]*\\)", "", partes[length(partes)]))
  todo <- normalizar_texto(encabezado)
  unidad <- tolower(stringr::str_match(partes[length(partes)], "\\((km|m|ha|%)\\)|\\((Km|KM|M|HA)\\)")[1, 1])
  unidad <- if (is.na(unidad)) NA_character_ else gsub("[()]", "", unidad)
  estado <- c(FALLECID = "fallecidas", DESAPARECID = "desaparecidas", "HERID|LESIONAD" = "heridas",
              DAMNIFICAD = "damnificadas", AISLAD = "aisladas", INHABITABLE = "inhabitables",
              DESTRUID = "destruidas", PERDID = "perdidas", "AFE?CTAD" = "afectadas")
  e <- estado[vapply(names(estado), grepl, NA, x = hoja)][1]
  simple <- grepl("^(VIVIENDAS? )?[A-Z]+$", hoja) && !is.na(e)
  if (simple && grepl("VIDA Y SALUD|PERSONA", todo)) return(list(sector = "personas", indicador = paste("personas", e), unidad = NA_character_))
  if (simple && grepl("VIVIENDA", todo)) return(list(sector = "vivienda", indicador = paste("viviendas", e), unidad = NA_character_))
  sector <- if (grepl("AGUA|DESAG|SANEAM|ALCANTAR|RESERVORIO", todo)) "agua_saneamiento"
    else if (grepl("RIEGO|CULTIVO|AGRICOL|PECUARI|ANIMAL|GANAD|PESCA|CALETA|COMERCI|HOTEL|MEDIOS DE VIDA", hoja) ||
             grepl("PRODUCCION|PESCA|MEDIOS DE VIDA", todo)) "medios_vida"
    else if (grepl("ALBERGUE|CARPA", todo)) "alojamiento" else "otros"
  nombre <- hoja
  for (k in list(c("AFCTAD", "AFECTAD"), c("AFECTAD[OA]S?$", "AFECTADO"), c("DESTRUID[OA]S?$", "DESTRUIDO"),
                 c("PERDID[OA]S?$", "PERDIDO"), c("^CULTIVOS", "CULTIVO"))) nombre <- sub(k[1], k[2], nombre)
  list(sector = sector, indicador = tolower(nombre), unidad = unidad)
}

# ¿Es la tabla de daños? Su primera columna nombra departamento, provincia o distrito.
PATRON_LUGAR <- "^(DPTO|DEPARTAMENTO|DEP|PROV|PROVINCIA|DISTR|DIST|DISTRITO)\\b[. ]*(.*)$"
es_tabla_danos <- function(m) any(grepl(PATRON_LUGAR, m[, 1])) && ncol(m) >= 2 && !any(grepl("ALBERGUE|ENTREGADO", m))

DANOS_VACIO <- data.frame(pagina = integer(), nivel = character(), departamento = character(), provincia = character(),
  distrito = character(), sector = character(), indicador = character(), unidad = character(), encabezado = character(),
  texto = character(), valor = numeric(), nota = character())

extraer_danos <- function(tablas) {
  res <- list(); cab_previa <- NULL; dep <- prov <- NA_character_
  for (t in tablas) {
    m <- t$texto
    if (!es_tabla_danos(m)) next
    filas <- grep(paste0(PATRON_LUGAR, "|^(SUB ?)?TOTAL"), m[, 1])
    if (filas[1] > 1) {
      cab <- apply(m[seq_len(filas[1] - 1), , drop = FALSE], 2, function(x) paste(unique(x[x != ""]), collapse = " > "))
      cab_previa <- cab
    } else if (length(cab_previa) == ncol(m)) {
      cab <- cab_previa                             # continúa desde la página anterior
    } else {
      cab <- rep("", ncol(m))
    }
    for (i in seq(filas[1], nrow(m))) {
      lugar <- m[i, 1]
      if (lugar == "" && all(m[i, ] == "")) next
      l <- stringr::str_match(lugar, PATRON_LUGAR)
      nota_fila <- NA_character_; dist <- NA_character_
      if (grepl("^(SUB ?)?TOTAL", lugar)) next      # repite el total departamental
      if (is.na(l[1])) { nivel <- "otro"; dist <- lugar; nota_fila <- "Fila con ubicación no reconocida."
      } else if (startsWith(l[2], "DEP") || l[2] == "DPTO") { nivel <- "departamento"; dep <- l[3]; prov <- NA_character_
      } else if (startsWith(l[2], "PROV")) { nivel <- "provincia"; prov <- l[3]
      } else { nivel <- "distrito"; dist <- l[3] }
      vistas <- integer()
      for (j in seq_len(ncol(m))[-1]) {
        g <- t$grupo[i, j]
        if (m[i, j] == "" || g %in% vistas || g == t$grupo[i, 1] || grepl("^[-–—. ]+$", m[i, j])) next
        vistas <- c(vistas, g)
        n <- leer_numero(m[i, j]); k <- clasificar_columna(cab[j])
        notas <- c(nota_fila, n$nota, if (sum(t$grupo[i, ] == g) > 1) "La cifra ocupa varias columnas en el PDF.",
                   if (cab[j] == "") "Columna sin encabezado reconocido.")
        notas <- notas[!is.na(notas)]
        res[[length(res) + 1]] <- data.frame(pagina = t$pagina, nivel = nivel, departamento = dep, provincia = prov,
          distrito = dist, sector = k$sector, indicador = k$indicador, unidad = k$unidad, encabezado = cab[j],
          texto = m[i, j], valor = n$valor, nota = if (length(notas)) paste(notas, collapse = " ") else NA_character_)
      }
    }
  }
  if (length(res) == 0) return(DANOS_VACIO)
  verificar_sumas(do.call(rbind, res))
}

anotar <- function(nota, extra) ifelse(is.na(nota), extra, paste(nota, extra))

# Compara cada subtotal con la suma de su detalle. No corrige: solo avisa.
verificar_sumas <- function(d) {
  revisar <- function(d, i, detalle, nombre) {
    if (length(detalle) == 0 || anyNA(d$valor[c(i, detalle)])) return(d)
    s <- sum(d$valor[detalle])
    if (abs(s - d$valor[i]) > 0.051) d$nota[i] <- anotar(d$nota[i],
      sprintf("INDECI reporta %s, pero la suma de %s es %s.", d$texto[i], nombre, format(s)))
    d
  }
  clave <- paste(d$sector, d$indicador, d$unidad)
  igual <- function(a, b) !is.na(a) & !is.na(b) & a == b
  for (i in which(d$nivel == "provincia")) d <- revisar(d, i,
    which(d$nivel == "distrito" & clave == clave[i] & igual(d$provincia, d$provincia[i])), "sus distritos")
  for (i in which(d$nivel == "departamento")) {
    det <- which(d$nivel == "provincia" & clave == clave[i] & igual(d$departamento, d$departamento[i]))
    if (length(det) == 0) det <- which(d$nivel == "distrito" & clave == clave[i] & igual(d$departamento, d$departamento[i]))
    d <- revisar(d, i, det, "sus provincias")
  }
  d
}

# Evaluación preliminar: lista de daños sin tabla. Las cifras que contenga se
# guardan siempre como "por verificar".
extraer_preliminar <- function(paginas) {
  for (p in seq_along(paginas)) {
    b <- stringr::str_match(paginas[p], stringr::regex(
      "3\\s*\\.\\s*1\\.?\\s+(?:Evaluaci.n\\s+preliminar|Reporte\\s+de\\s+da.os)(.*?)(?:Nota|Fuentes?)\\s*:", dotall = TRUE, ignore_case = TRUE))[1, 2]
    if (is.na(b)) next
    l <- stringr::str_squish(sub("^\\s*(•|▪|–|-|o)\\s+", "", strsplit(b, "\n")[[1]]))
    l <- l[l != "" & !grepl("^Actualizado", l)]
    m <- stringr::str_match(tolower(l), paste0("^(?:\\(?\\d+\\)?\\s+)?\\(?(\\d+)\\)?\\s+(personas?|viviendas?)\\s+",
      "(fallecida|desaparecida|herida|lesionada|damnificada|afectada|aislada|inhabitable|destruida)s?\\b"))
    ok <- !is.na(m[, 1])
    cifras <- DANOS_VACIO
    if (any(ok)) {
      viv <- startsWith(m[ok, 3], "viv")
      cifras <- data.frame(pagina = p, nivel = "documento", departamento = NA_character_, provincia = NA_character_,
        distrito = NA_character_, sector = ifelse(viv, "vivienda", "personas"),
        indicador = paste0(ifelse(viv, "viviendas ", "personas "), sub("lesionada", "herida", m[ok, 4]), "s"),
        unidad = NA_character_, encabezado = "Evaluación preliminar", texto = l[ok], valor = as.numeric(m[ok, 2]),
        nota = "Cifra de una evaluación preliminar, sin tabla de daños.")
    }
    return(list(pagina = p, texto = paste(l, collapse = "; "), cifras = cifras))
  }
  NULL
}

AYUDA_VACIA <- data.frame(pagina = integer(), tipo = character(), sector = character(), entrega = character(),
  recibe = character(), lugar = character(), concepto = character(), unidad = character(), texto = character(),
  valor = numeric(), nota = character())

sector_bien <- function(grupo, bien) {
  t <- normalizar_texto(paste(grupo, bien))
  if (grepl("HIGIENE|JABON|PAPEL HIGIENICO|PANAL|TOALLA|AGUA|BIDON|BALDE|BANO|LETRINA|CLORO|LEJIA|SANITARI|DESINFECT", t)) "agua_saneamiento"
  else if (grepl("HERRAMIENTA|SEMILLA|FORRAJE|ABONO|FERTILIZANTE|PICO|PALA |LAMPA|CARRETILLA", t)) "medios_vida"
  else if (grepl("TECHO|ABRIGO|ENSERES|CARPA", t)) "alojamiento"
  else if (grepl("ALIMENTO", t)) "alimentos" else "otros"
}

# Albergues temporales y bienes de ayuda humanitaria (anexo de recursos).
extraer_ayuda <- function(tablas) {
  res <- list()
  agregar <- function(...) res[[length(res) + 1]] <<- data.frame(...)
  for (t in tablas) {
    m <- t$texto; cab <- normalizar_texto(m[1, ])
    if (any(grepl("^ALBERGUE", cab)) && any(cab %in% c("FAMILIAS", "PERSONAS"))) {
      col <- function(p) { j <- grep(p, cab)[1]; if (is.na(j)) rep(NA_character_, nrow(m)) else m[, j] }
      for (i in seq_len(nrow(m))[-1]) {
        if (!grepl("^\\d+$", m[i, 1])) next
        for (k in c("FAMILIAS", "PERSONAS", "CARPAS")) {
          x <- col(paste0("^", k)); if (is.na(x[i]) || x[i] == "") next
          n <- leer_numero(x[i])
          agregar(pagina = t$pagina, tipo = "albergue", sector = "alojamiento", entrega = NA_character_, recibe = NA_character_,
            lugar = paste(stats::na.omit(c(col("^ALBERGUE")[i], col("^DISTRITO")[i])), collapse = ", "),
            concepto = tolower(k), unidad = NA_character_, texto = x[i], valor = n$valor, nota = n$nota)
        }
      }
    }
    if (nrow(m) >= 4 && grepl("^ENTREGADO POR", cab[1])) {
      datos <- which(!grepl("^(ENTREGADO|TOTAL|PESO)", normalizar_texto(m[, 1])))
      total <- grep("^TOTAL", m[, 1])[1]
      for (j in seq_len(ncol(m))[-(1:2)]) {
        antes <- length(res)
        for (i in datos) {
          if (m[i, j] == "" || t$grupo[i, j] == t$grupo[i, 2]) next
          n <- leer_numero(m[i, j]); varias <- sum(t$grupo[i, ] == t$grupo[i, j]) > 1
          if (varias && j > 1 && t$grupo[i, j] == t$grupo[i, j - 1]) next
          agregar(pagina = t$pagina, tipo = "bien", sector = sector_bien(m[1, j], m[2, j]), entrega = m[i, 1], recibe = m[i, 2],
            lugar = NA_character_, concepto = m[2, j], unidad = tolower(m[3, j]), texto = m[i, j], valor = n$valor,
            nota = if (varias) anotar(n$nota, "La cifra ocupa varias columnas en el PDF.") else n$nota)
        }
        nuevos <- seq_len(length(res) - antes) + antes
        if (length(nuevos) > 0 && !is.na(total)) {
          esperado <- leer_numero(m[total, j])$valor; suma <- sum(vapply(res[nuevos], function(r) r$valor, 0))
          if (!is.na(esperado) && !is.na(suma) && abs(esperado - suma) > 0.051) for (q in nuevos) res[[q]]$nota <- anotar(res[[q]]$nota,
            sprintf("El total de INDECI (%s) no coincide con la suma (%s).", m[total, j], format(suma)))
        }
      }
    }
  }
  if (length(res) == 0) AYUDA_VACIA else do.call(rbind, res)
}

# Evaluación rápida: formulario con respuestas SI/NO y algunas cantidades. Es la
# única parte de los reportes que informa sobre agua y desagüe interrumpidos.
extraer_evaluacion_rapida <- function(tablas) {
  campos <- list(
    list("^AGUA$", "agua_saneamiento", "servicio de agua interrumpido"),
    list("^DESAGUE$", "agua_saneamiento", "servicio de desagüe interrumpido"),
    list("^AGRICULTURA$", "medios_vida", "agricultura afectada"), list("^GANADERIA$", "medios_vida", "ganadería afectada"),
    list("^COMERCIO$", "medios_vida", "comercio afectado"), list("^PESCA$", "medios_vida", "pesca afectada"),
    list("^TURISMO$", "medios_vida", "turismo afectado"),
    list("^LESIONADOS", "personas", "personas heridas"), list("^PERSONAS AISLADAS", "personas", "personas aisladas"),
    list("^DESAPARECIDOS", "personas", "personas desaparecidas"), list("^FALLECIDOS", "personas", "personas fallecidas"),
    list("^AFECTADAS$", "personas", "personas afectadas"), list("^DAMNIFICADAS$", "personas", "personas damnificadas"))
  res <- list()
  for (t in tablas) {
    m <- t$texto; if (!any(grepl("Servicios p.blicos b.sicos", m)) || ncol(m) < 5) next
    n <- matrix(normalizar_texto(m), nrow(m))
    for (k in campos) {
      pos <- which(array(grepl(k[[1]], n), dim(n)), arr.ind = TRUE); if (nrow(pos) == 0) next
      i <- pos[1, 1]; j <- pos[1, 2]
      # En la columna izquierda la cantidad está dos celdas a la derecha; el SI/NO, una.
      cifra <- if (j == 1) m[i, 3] else ""
      texto <- if (cifra != "") cifra else if (n[i, j + 1] %in% c("SI", "NO")) n[i, j + 1] else next
      if (k[[2]] == "personas" && cifra == "") next   # "SI/NO" sin cantidad no es una cifra
      x <- if (cifra != "") leer_numero(cifra) else list(valor = NA_real_, nota = NA_character_)
      res[[length(res) + 1]] <- data.frame(pagina = t$pagina, nivel = "documento", departamento = NA_character_,
        provincia = NA_character_, distrito = NA_character_, sector = k[[2]], indicador = k[[3]], unidad = NA_character_,
        encabezado = "Evaluación rápida", texto = texto, valor = x$valor, nota = x$nota)
    }
  }
  if (length(res) == 0) DANOS_VACIO else do.call(rbind, res)
}
# Fecha de los datos de daños ("Actualizado al 8 de diciembre de 2026, a las 10:41 horas").
# INDECI puede repetir en un reporte nuevo una tabla de días anteriores.
extraer_corte_danos <- function(paginas) {
  s <- stringr::str_match(paste(paginas, collapse = "\n"), "(?s)EVALUACI.N\\s+DE\\s+DA.OS(.*?)(?:\n\\s*3\\s*\\.\\s*2|\n\\s*4\\s*\\.|$)")[2]
  m <- stringr::str_match(s, stringr::regex(paste0("Actualizad[oa]\\s+(?:al|el)\\s+(\\d{1,2})\\s+de\\s+([a-z]+)\\s+(?:del?\\s+)?(\\d{4})",
    "(?:\\s*,?\\s*a\\s+las\\s+(\\d{1,2}):(\\d{2}))?"), ignore_case = TRUE))
  mes <- match(tolower(m[3]), c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio", "agosto", "septiembre", "octubre", "noviembre", "diciembre"))
  if (identical(tolower(m[3]), "setiembre")) mes <- 9L
  if (is.na(mes)) return(NA_character_)
  fecha <- as.Date(sprintf("%s-%02d-%02d", m[4], mes, as.integer(m[2])), optional = TRUE)
  if (is.na(fecha)) return(NA_character_)
  paste0(format(fecha), if (!is.na(m[5])) sprintf(" %02d:%s", as.integer(m[5]), m[6]))
}