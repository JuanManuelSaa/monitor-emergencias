# NOTICIAS, resumen del día por "bola de nieve". No redacta ni interpreta: elige frases
# publicadas por los medios, y se detiene cuando las noticias restantes ya no aportan.
#
# 1. Se agrupan las publicaciones del día que hablan de lo mismo (un "hecho").
# 2. Se reúne el vocabulario del día: palabras que usan al menos dos fuentes.
# 3. Se añade el hecho que más vocabulario nuevo aporta, dando más peso a lo que más
#    fuentes repiten; se recalcula y se repite. También entra lo que trae una categoría
#    que todavía no aparece.
#    Los hechos con fallecidos o desaparecidos entran aunque los cuente un solo medio.
# 4. Se cierra cuando ninguno de los restantes aporta ni palabras ni categorías nuevas.

UMBRAL_MISMO_HECHO <- 0.18    # parecido medio entre publicaciones de un mismo hecho
MIN_PALABRAS_NUEVAS <- 4      # palabras compartidas nuevas que debe aportar un hecho
VICTIMAS <- c("muert*", "fallec*", "murio", "murieron", "mueren", "muere", "mata", "mato", "desaparecid*", "victimas", "decesos")
MAX_PUNTOS <- 20              # tope de seguridad para que siga siendo un resumen

# Palabras frecuentes que no distinguen una noticia de otra.
PALABRAS_COMUNES <- c("HAN", "HA", "HABER", "SON", "FUE", "SIDO", "ESTAN", "TIENE", "TIENEN", "PUEDE", "PODRIA", "CADA", "TODO", "TODOS", "OTRO", "OTRA", "OTROS", "OTRAS", "LES", "LE", "ESTOS", "ESTAS",
  "ESE", "ESA", "ASI", "TAMBIEN", "DONDE", "CUANDO", "QUIENES", "CUAL", "DOS", "TRES", "MUY", "SIN", "DURANTE", "DEBIDO", "MIENTRAS", "PARTE", "LUEGO", "ANOS", "ANO", "DIA", "DIAS", "DICIEMBRE", "ENERO", "FEBRERO", "MARZO",
  "ABRIL", "MAYO", "JUNIO", "JULIO", "AGOSTO", "SETIEMBRE", "SEPTIEMBRE", "OCTUBRE", "NOVIEMBRE", "DOMINGO", "LUNES", "MARTES", "MIERCOLES", "JUEVES", "VIERNES", "SABADO", "2026", "2027", "FENOMENO", "NINO", "PAIS", "NUEVO", "NUEVA", "CONOCE", "REVISA")
# Raíz aproximada: une "lluvia" con "lluvias" y "vacuna" con "vacunación".
raices <- function(texto) {
  p <- setdiff(palabras_titulo(texto), PALABRAS_COMUNES); p <- p[nchar(p) > 2 | grepl("^[0-9]+$", p)]
  unique(ifelse(grepl("^[0-9]+$", p), p, substr(sub("(ES|S)$", "", p), 1, 7)))
}
lugares_hecho <- function() setdiff(LUGARES_PERU, c("peru", "peruan*", "enfen", "indeci", "midagri", "imarpe", "cenepred", "sedapal", "poder ejecutivo", "congreso de la republica"))

# Junta las publicaciones que hablan de lo mismo. Devuelve el número de grupo de cada una.
agrupar_hechos <- function(d) {
  if (nrow(d) == 1) return(1L)
  titulo <- lapply(d$title, raices); extracto <- lapply(substr(ifelse(is.na(d$excerpt), "", d$excerpt), 1, 250), raices)
  v <- unique(unlist(c(titulo, extracto))); if (length(v) == 0) return(seq_len(nrow(d)))
  m <- vapply(seq_along(titulo), function(i) ifelse(v %in% titulo[[i]], 1, ifelse(v %in% extracto[[i]], 0.4, 0)), numeric(length(v)))
  m <- matrix(m, nrow = length(v)); m <- m * log((ncol(m) + 1) / rowSums(m > 0))
  m <- sweep(m, 2, pmax(sqrt(colSums(m^2)), 1e-9), "/"); s <- crossprod(m)
  # Si los títulos nombran lugares y no coinciden en ninguno, son hechos distintos.
  lugares <- lapply(gsub("Cuzco", "Cusco", d$title), terminos_en, terminos = lugares_hecho())
  for (i in seq_along(lugares)) for (j in seq_len(i - 1)) if (length(lugares[[i]]) && length(lugares[[j]]) && !any(lugares[[i]] %in% lugares[[j]])) s[i, j] <- s[j, i] <- 0
  # Los que ya se agruparon por título siguen juntos.
  s[outer(d$story_id, d$story_id, "==")] <- 1
  unname(stats::cutree(stats::hclust(stats::as.dist(1 - s), "average"), h = 1 - UMBRAL_MISMO_HECHO))
}

# Medio de una publicación: dos RSS del mismo diario cuentan como uno; en gob.pe cada
# institución es una fuente.
medio_de <- function(d) ifelse(dominio(d$url) == "gob.pe", d$source, dominio(d$url))

# Título que mejor representa al grupo, evitando los que son gancho o pregunta.
titulo_central <- function(g) {
  r <- lapply(g$title, raices); comun <- table(unlist(r))
  puntos <- vapply(r, function(x) if (length(x) == 0) 0 else mean(comun[x]), 0) / nrow(g)
  gancho <- stringr::str_count(g$title, stringr::regex("[\u00bf\u25b7\u25c9]|\\blink\\b|en vivo|video|\\b(consulta|revisa|verifica|conoce)\\b", ignore_case = TRUE)) +
    (stringr::str_count(g$title, "\\b[A-ZÁÉÍÓÚÑ]{5,}\\b") > 1) + grepl("^(Sigue|Conoce|Revisa|Consulta)\\b", g$excerpt)
  which.max(puntos - 0.4 * gancho + 0.1 * (g$source_kind == "institucion") + 0.25 * !is.na(g$excerpt))
}
# Primera oración completa del extracto, si dice algo más que el título.
frase_extracto <- function(titulo, extracto) {
  if (is.na(extracto)) return(NA_character_)
  # Un punto cierra la oración si sigue mayúscula y no viene de una abreviatura o inicial.
  f <- strsplit(extracto, "(?<=[a-záéíóúñ0-9)»”]{3}[.!?])\\s+(?=[\"«“¿A-ZÁÉÍÓÚÑ])", perl = TRUE)[[1]][1]
  if (nchar(f) > 320 || grepl("(\\.\\.\\.|…)$", f) || !grepl("[.!?»”]$", f)) f <- if (nchar(f) > 320) paste0(sub("\\s+\\S*$", "", substr(f, 1, 300)), "...") else f
  if (length(setdiff(raices(f), raices(titulo))) < 3) NA_character_ else f
}

# Resumen de un día. 'd' son publicaciones de noticias_tema(). NULL si no hay ninguna.
resumen_dia <- function(d, dia) {
  d <- d[substr(d$fecha, 1, 10) == dia, ]; if (nrow(d) == 0) return(NULL)
  # Textos fijos que algunos medios anteponen a sus extractos.
  d$excerpt <- sub("^(https?://\\S+ es el medio de prensa digital de Piura|Fotos?: \\S+)\\s+", "", d$excerpt)
  d$medio <- medio_de(d); hechos <- unname(split(d, agrupar_hechos(d)))
  palabras <- lapply(hechos, function(g) unique(unlist(lapply(paste(g$title, substr(ifelse(is.na(g$excerpt), "", g$excerpt), 1, 250)), raices))))
  medios <- vapply(hechos, function(g) length(unique(g$medio)), 0L)
  # Cuántos medios usan cada palabra; solo cuentan las que usan dos o más.
  uso <- unlist(lapply(split(d, d$medio), function(g) unique(unlist(lapply(paste(g$title, substr(ifelse(is.na(g$excerpt), "", g$excerpt), 1, 250)), raices)))), use.names = FALSE)
  uso <- table(uso); uso <- uso[uso >= 2]
  categorias <- lapply(hechos, function(g) setdiff(unique(unlist(strsplit(g$categories, "|", fixed = TRUE))), "Sin clasificar"))
  victimas <- vapply(hechos, function(g) any(vapply(g$title, function(t) length(terminos_en(t, VICTIMAS)) > 0, NA)), NA)
  vistas <- character(); temas <- character(); elegidos <- integer(); quedan <- seq_along(hechos)
  repeat {
    if (length(quedan) == 0 || length(elegidos) >= MAX_PUNTOS) break
    nuevas <- lapply(palabras[quedan], function(p) setdiff(intersect(p, names(uso)), vistas))
    # Una categoría nueva no cuenta si el título ya está casi todo dicho.
    dicho <- vapply(hechos[quedan], function(g) { p <- unique(unlist(lapply(g$title, raices))); if (length(p) == 0) 1 else mean(p %in% vistas) }, 0)
    otro_tema <- lengths(lapply(categorias[quedan], setdiff, temas)) > 0 & dicho < 0.6
    grave <- victimas[quedan] & dicho < 0.6
    aporta <- (1 + vapply(nuevas, function(p) sum(uso[p]), 0)) * sqrt(medios[quedan]) * ifelse(grave, 10, 1)     # lo grave no debe quedar fuera por el tope
    # Lo que cuentan dos medios o más entra con menos palabras nuevas que lo de uno solo.
    basta <- lengths(nuevas) >= ifelse(medios[quedan] >= 2, 2, MIN_PALABRAS_NUEVAS) | otro_tema | grave
    if (!any(basta)) { if (length(elegidos) > 0) break; basta[] <- TRUE }
    k <- quedan[basta][which.max(aporta[basta])]
    elegidos <- c(elegidos, k); vistas <- union(vistas, palabras[[k]]); temas <- union(temas, categorias[[k]]); quedan <- setdiff(quedan, k)
  }
  # Primero lo que cuentan más medios.
  elegidos <- elegidos[order(-medios[elegidos], -vapply(hechos[elegidos], nrow, 0L))]
  puntos <- lapply(hechos[elegidos], function(g) {
    i <- titulo_central(g); g <- g[c(i, setdiff(seq_len(nrow(g)), i)), ]
    list(titulo = g$title[1], frase = frase_extracto(g$title[1], g$excerpt[1]), publicaciones = g, medios = length(unique(g$medio)))
  })
  resto <- if (length(quedan) > 0) do.call(rbind, hechos[quedan][order(-medios[quedan])]) else d[0, ]
  list(dia = dia, publicaciones = nrow(d), medios = length(unique(d$medio)), hechos = length(hechos), puntos = puntos, resto = resto,
       hechos_resto = length(quedan), tope = length(elegidos) >= MAX_PUNTOS && length(quedan) > 0)
}
# Textos que acompañan al resumen, iguales en la pantalla y en el Word. 'consultado' es
# la hora de la última búsqueda; se usa si el día aún no termina.
textos_resumen <- function(r, consultado = NA) {
  cuenta <- function(n, uno, muchos) paste(n, if (n == 1) uno else muchos)
  parcial <- if (r$dia == substr(ahora_lima(), 1, 10) && !is.na(consultado)) paste0(" El día no ha terminado: datos hasta las ", substr(consultado, 12, 16), ".") else ""
  resto <- nrow(r$resto)
  list(alcance = paste0(cuenta(r$publicaciones, "publicación", "publicaciones"), " de ", cuenta(r$medios, "medio", "medios"), " sobre el Perú, reunidas en ",
      cuenta(r$hechos, "hecho", "hechos"), " y resumidas en ", cuenta(length(r$puntos), "punto", "puntos"), ".", parcial),
    cierre = if (r$hechos_resto == 0) "Incluye todos los hechos del día."
      else if (r$tope) paste0("Se cortó en ", MAX_PUNTOS, " puntos para que siga siendo breve: todavía podía haber información nueva en lo que no entró (", cuenta(resto, "publicación", "publicaciones"), ").")
      else paste0("Se cerró aquí porque lo que queda (", cuenta(resto, "publicación", "publicaciones"), ") repite lo anterior o cuenta casos sueltos de una categoría ya incluida."),
    nota = "Hecho con reglas: los títulos y las frases son textuales del primer medio citado en cada punto, sin interpretar ni contrastar cifras. Que varios medios coincidan no lo confirma: pueden repetir el mismo comunicado.")
}

# Resumen del día en Word, editable y con enlaces a cada publicación.
generar_resumen_word <- function(r, tema, archivo, consultado = NA) {
  letra <- function(...) officer::fp_text(font.family = "Calibri", ...)
  limpio <- function(x) gsub("[\\x01-\\x08\\x0b\\x0c\\x0e-\\x1f]", "", x, perl = TRUE)     # Word no admite estos caracteres
  normal <- letra(font.size = 10.5); negrita <- letra(font.size = 10.5, bold = TRUE); chico <- letra(font.size = 9, color = "#595959")
  vinculo <- letra(font.size = 9, color = "#0563C1", underlined = TRUE); x <- textos_resumen(r, consultado)
  doc <- officer::read_docx()
  agregar <- function(..., abajo = 5, unir = FALSE, izquierda = 0) doc <<- officer::body_add_fpar(doc, officer::fpar(..., fp_p = officer::fp_par(padding.bottom = abajo, padding.left = izquierda, keep_with_next = unir)))
  txt <- function(t, f = normal) officer::ftext(limpio(t), f)
  # officer no protege estos signos en el texto de los enlaces.
  enlazar <- function(d, i) officer::hyperlink_ftext(text = as.character(htmltools::htmlEscape(limpio(d$title[i]))), href = d$url[i], prop = vinculo)
  agregar(txt(paste("Resumen del día", fecha_pe(r$dia)), letra(font.size = 20, bold = TRUE, color = COLOR_TITULO)))
  agregar(txt(tema, letra(font.size = 13, color = COLOR_TITULO)))
  agregar(txt(x$alcance)); agregar(txt(x$nota, chico), abajo = 8)
  # Sin el estilo "heading", que añade una numeración propia.
  encabezado <- function(t) doc <<- officer::body_add_fpar(doc, officer::fpar(txt(t, letra(font.size = 14, bold = TRUE, color = COLOR_TITULO)), fp_p = officer::fp_par(padding.top = 10, padding.bottom = 6, keep_with_next = TRUE)))
  varios <- vapply(r$puntos, function(p) p$medios > 1, NA); k <- 0
  seccion <- function(titulo, puntos) {
    if (length(puntos) == 0) return()
    encabezado(titulo)
    for (p in puntos) {
      k <<- k + 1; g <- p$publicaciones; v <- g[!duplicated(g$medio), ]
      agregar(txt(paste0(k, ". ", p$titulo), negrita), abajo = 2, unir = TRUE)
      if (!is.na(p$frase)) agregar(txt(p$frase), abajo = 2, unir = TRUE)
      # Un título por medio: así se ve si dan datos distintos.
      for (i in seq_len(nrow(v))) agregar(txt(paste0(v$source[i], ", ", if (nchar(v$fecha[i]) > 10) substr(v$fecha[i], 12, 16) else "sin hora", ": "), chico), enlazar(v, i), abajo = if (i == nrow(v)) 9 else 0, unir = i < nrow(v), izquierda = 12)
    }
  }
  seccion("Lo que cuentan varios medios", r$puntos[varios])
  seccion(if (any(varios)) "Además, en un solo medio" else "Cada hecho lo cuenta un solo medio", r$puntos[!varios])
  agregar(txt(x$cierre))
  if (nrow(r$resto) > 0) {
    encabezado("Publicaciones que no entraron")
    for (i in seq_len(nrow(r$resto))) agregar(txt(paste0(r$resto$source[i], ": "), chico), enlazar(r$resto, i), abajo = 2)
  }
  print(pagina_word(doc, paste0(tema, ", ", fecha_pe(r$dia)), chico), target = archivo)
  invisible(archivo)
}