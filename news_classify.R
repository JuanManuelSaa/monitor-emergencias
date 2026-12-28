# NOTICIAS, clasificación por reglas: palabras clave, lugar y parecido entre títulos.
# No interpreta el contenido: solo comprueba qué palabras aparecen.

# Países cuya mención, sin ninguna del Perú, indica una noticia del exterior.
OTROS_PAISES <- c("ecuador*", "guayaquil", "=Quito", "colombia*", "bogota", "bolivia*", "la paz", "chile*", "argentin*", "buenos aires", "brasil*",
  "mexic*", "venez*", "caracas", "paraguay*", "uruguay*", "panama", "panamen*", "costa rica*", "guatemal*", "hondur*", "nicaragua*", "el salvador", "cuba*", "haiti*",
  "republica dominicana", "estados unidos", "eeuu", "ee uu", "california", "florida", "texas", "canada", "espana", "espanol*", "francia", "italia", "alemania", "reino unido",
  "portugal", "india", "indonesia", "filipinas", "japon", "australia*", "africa*", "kenia", "somalia", "etiopia", "tailandia", "vietnam", "malasia",
  "sri lanka", "pakistan", "bangladesh", "europa", "asia", "centroamerica*", "union europea", "israel*", "gaza", "ucrania", "rusia", "turquia")

# ¿Qué términos aparecen? '*' al final = cualquier terminación (inundaci* = inundación,
# inundaciones). '=' al inicio = respeta mayúsculas y tildes (=El Niño no es "el niño").
terminos_en <- function(texto, terminos) {
  if (length(terminos) == 0) return(character())
  abierto <- grepl("\\*$", terminos); base <- sub("\\*$", "", terminos); exacto <- startsWith(base, "=")
  hay <- stringi::stri_detect_fixed(paste0(" ", normalizar_texto(texto), " "), paste0(" ", normalizar_texto(base), ifelse(abierto, "", " ")))
  hay[exacto] <- stringi::stri_detect_regex(texto, paste0("(?<!\\p{L})\\Q", substring(base[exacto], 2), "\\E", ifelse(abierto[exacto], "", "(?!\\p{L})")))
  terminos[hay]
}

quitar_frases <- function(texto, frases) {
  for (f in frases) texto <- gsub(paste0("\\Q", f, "\\E"), " ", texto, ignore.case = TRUE, perl = TRUE)
  texto
}

# Decide si una publicación interesa al tema. Devuelve NULL si no.
#  directa  = nombra el tema;  asociada = nombra un efecto habitual, en el Perú, sin
#  mencionar el tema: puede no tener relación con él.
clasificar_noticia <- function(titulo, extracto, terminos, fuente_peruana) {
  de <- function(k) terminos$term[terminos$kind == k]
  titulo <- quitar_frases(titulo, de("excluir"))
  texto <- quitar_frases(paste(titulo, if (is.na(extracto)) "" else extracto, sep = ". "), de("excluir"))
  directos <- terminos_en(texto, de("directo")); asociados <- terminos_en(texto, de("asociado"))
  if (length(directos) + length(asociados) == 0) return(NULL)
  # El título manda. Un medio peruano que no nombra otro país en el título habla del
  # Perú; en uno del exterior decide el extracto.
  lugar <- function(t) if (length(terminos_en(t, de("lugar"))) > 0) "peru" else if (length(terminos_en(t, OTROS_PAISES)) > 0) "internacional" else NA
  area <- lugar(titulo)
  if (is.na(area)) area <- if (fuente_peruana) "peru" else lugar(texto)
  if (is.na(area)) area <- "internacional"
  if (length(directos) == 0 && (area != "peru" || length(terminos_en(titulo, de("asociado"))) == 0)) return(NULL)
  cat <- terminos[terminos$kind == "categoria", ]
  nombres <- Filter(function(n) length(terminos_en(texto, cat$term[cat$label == n])) > 0, unique(cat$label))
  list(relevancia = if (length(directos) > 0) "directa" else "asociada", ambito = area,
       categorias = if (length(nombres) > 0) nombres else "Sin clasificar", terminos = c(directos, asociados))
}

PALABRAS_VACIAS <- c("DE", "LA", "EL", "LOS", "LAS", "EN", "Y", "A", "POR", "CON", "DEL", "AL", "UN", "UNA", "PARA", "SE", "SU", "SUS", "QUE", "ES", "O", "E",
  "MAS", "TRAS", "ANTE", "SOBRE", "COMO", "HOY", "ESTE", "ESTA", "SEGUN", "ENTRE", "SER", "HAY", "SI", "NO", "LO", "DESDE", "HASTA", "VIDEO", "FOTOS", "PERU")
palabras_titulo <- function(titulo) setdiff(unique(strsplit(normalizar_texto(titulo), " ", fixed = TRUE)[[1]]), c(PALABRAS_VACIAS, ""))

# Parecido entre dos títulos: palabras comunes / palabras totales (0 a 1).
parecido <- function(a, b) if (length(a) == 0 || length(b) == 0) 0 else length(intersect(a, b)) / length(union(a, b))
UMBRAL_PARECIDO <- 0.55
DIAS_MISMA_HISTORIA <- 3

# Busca entre publicaciones ya guardadas la que cuenta lo mismo. 'previas' tiene
# story_id, title y fecha. NA si no hay. Es solo una agrupación para leer mejor:
# varios medios pueden repetir un mismo comunicado, así que no son confirmaciones.
historia_previa <- function(titulo, fecha, previas) {
  if (nrow(previas) == 0) return(NA_integer_)
  cerca <- abs(as.numeric(as.Date(substr(previas$fecha, 1, 10)) - as.Date(substr(fecha, 1, 10)))) <= DIAS_MISMA_HISTORIA
  previas <- previas[which(cerca), ]; if (nrow(previas) == 0) return(NA_integer_)
  mias <- palabras_titulo(titulo)
  # Cifras distintas son noticias distintas ("12 distritos" frente a "30 distritos").
  cifras <- function(p) sort(p[grepl("^[0-9]+$", p)])
  p <- vapply(previas$title, function(t) { o <- palabras_titulo(t); if (length(cifras(mias)) && length(cifras(o)) && !identical(cifras(mias), cifras(o))) 0 else parecido(mias, o) }, 0)
  if (max(p) >= UMBRAL_PARECIDO) previas$story_id[which.max(p)] else NA_integer_
}
