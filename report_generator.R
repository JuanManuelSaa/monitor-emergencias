# Exportación: consolidado por departamento en Word, editable.

COLOR_TITULO <- "#1F3864"

numero <- function(x, duda = FALSE) {
  s <- ifelse(is.na(x), "—", format(round(x, 2), big.mark = ",", trim = TRUE, scientific = FALSE, drop0trailing = TRUE))
  ifelse(duda & !is.na(x), paste0(s, "*"), s)
}
fecha_pe <- function(x) { f <- as.Date(substr(x, 1, 10)); ifelse(is.na(f), "—", format(f, "%d/%m/%Y")) }
vacio <- function(x) ifelse(is.na(x) | x == "", "—", x)
nombre_emergencia <- function(e) paste0(oracion(e$event_type), " – ", ifelse(e$place_scope == "DISTRITO", "", paste0(tolower(e$place_scope), " de ")),
                                        stringr::str_to_title(e$place_name))
oracion <- function(x) paste0(toupper(substr(x, 1, 1)), tolower(substr(x, 2, nchar(x))))

# Tabla con el estilo del informe. 'anchos' en centímetros (suma máxima: 17).
tabla_word <- function(d, anchos, numericas = integer(), tamano = 8) {
  t <- flextable::flextable(d)
  t <- flextable::font(t, fontname = "Calibri", part = "all")
  t <- flextable::fontsize(t, size = tamano, part = "all")
  t <- flextable::bg(t, bg = COLOR_TITULO, part = "header")
  t <- flextable::color(t, color = "white", part = "header")
  t <- flextable::bold(t, part = "header")
  t <- flextable::border_remove(t)
  t <- flextable::hline(t, border = officer::fp_border(color = "#BFBFBF", width = 0.5), part = "body")
  t <- flextable::valign(t, valign = "top", part = "body")
  t <- flextable::padding(t, padding.top = 2, padding.bottom = 2, padding.left = 3, padding.right = 3, part = "all")
  if (length(numericas) > 0) t <- flextable::align(t, j = numericas, align = "right", part = "all")
  t <- flextable::width(t, j = seq_along(anchos), width = anchos / 2.54)
  t <- flextable::set_table_properties(t, layout = "fixed", opts_word = list(split = FALSE, repeat_headers = TRUE))
  t
}

# Hoja A4 con el nombre del documento y el número de página al pie.
pagina_word <- function(doc, nombre, fmt) {
  pie <- officer::block_list(officer::fpar(officer::ftext(paste0(nombre, "  |  Página "), fmt),
                                           officer::run_word_field("PAGE", prop = fmt), fp_p = officer::fp_par(text.align = "right")))
  officer::body_set_default_section(doc, officer::prop_section(
    page_size = officer::page_size(width = 21 / 2.54, height = 29.7 / 2.54, orient = "portrait"),
    page_margins = officer::page_mar(top = 0.79, bottom = 0.79, left = 0.79, right = 0.79, header = 0.4, footer = 0.4, gutter = 0),
    footer_default = pie))
}

generar_consolidado <- function(con, departamento, desde, hasta, carpeta) {
  x <- datos_consolidado(con, departamento, desde, hasta)
  if (is.null(x)) stop("No hay reportes de ", departamento, " en ese periodo.")
  e <- x$emergencias
  normal <- officer::fp_text(font.family = "Calibri", font.size = 10.5)
  chico <- officer::fp_text(font.family = "Calibri", font.size = 9, color = "#595959", italic = TRUE)
  negrita <- officer::fp_text(font.family = "Calibri", font.size = 10.5, bold = TRUE)
  esp <- officer::fp_par(padding.bottom = 5)
  junto <- officer::fp_par(padding.bottom = 3, keep_with_next = TRUE)   # no separar de su tabla
  doc <- officer::read_docx()
  h <- function(texto, nivel = 1) doc <<- officer::body_add_par(doc, texto, style = paste("heading", nivel))
  p <- function(texto, fmt = normal, par = esp) doc <<- officer::body_add_fpar(doc, officer::fpar(officer::ftext(texto, fmt), fp_p = par))
  tb <- function(...) { doc <<- flextable::body_add_flextable(doc, tabla_word(...), align = "left"); p("", chico) }
  nombre <- function(id) nombre_emergencia(e[match(id, e$emergency_id), ])
  periodo <- paste("del", fecha_pe(format(x$desde)), "al", fecha_pe(format(x$hasta)))
  dep <- stringr::str_to_title(x$departamento)

  p(paste("Consolidado de emergencias –", dep), officer::fp_text(font.family = "Calibri", font.size = 20, bold = TRUE, color = COLOR_TITULO))
  p(paste0("Periodo ", periodo, ". Generado el ", fecha_pe(ahora_lima()), " a las ", substr(ahora_lima(), 12, 16),
           " con reportes públicos de INDECI/COEN."), chico)

  h("Situación por emergencia")
  p(paste0("Se registran ", nrow(e), " emergencias con reportes emitidos en el periodo. De cada una se muestra la última cifra publicada y el reporte de donde sale. ",
    "Cada reporte reemplaza al anterior: sus cifras pueden subir o bajar y no se suman."))
  p("— significa que INDECI no reporta el dato; no equivale a cero. * indica una cifra por verificar (sección 6).", chico)
  cortos <- c("personas fallecidas" = "Fallec.", "personas desaparecidas" = "Desap.", "personas heridas" = "Herid.",
              "personas damnificadas" = "Damnif.", "personas afectadas" = "Afect.", "personas aisladas" = "Aislad.",
              "viviendas destruidas" = "Viv. destr.", "viviendas inhabitables" = "Viv. inhab.", "viviendas afectadas" = "Viv. afect.")
  ec <- e[!e$sin_cifras, ]
  # Desaparecidos y aislados son poco frecuentes: solo ocupan columna si hay datos.
  cortos <- cortos[!names(cortos) %in% c("personas desaparecidas", "personas aisladas") | vapply(names(cortos), function(i) any(!is.na(ec[[i]])), NA)]
  if (nrow(ec) > 0) {
    t2 <- data.frame(Emergencia = paste0(nombre_emergencia(ec), ifelse(ec$comparte, " †", ""), "\n", texto_suceso(ec)),
      Reporte = paste0("N.° ", ec$report_number, "\ndel ", fecha_pe(ec$issued_at), "\nDatos al ", fecha_pe(ec$corte)))
    duda_en <- function(ind) paste(ec$document_id, ind) %in% paste(x$avisos$document_id, x$avisos$indicator)
    for (i in names(cortos)) t2[[cortos[[i]]]] <- numero(ec[[i]], duda_en(i))
    tb(t2, c(3.8, 2.8, rep(10.4 / length(cortos), length(cortos))), seq_along(cortos) + 2)
    p("«Datos al» es la fecha que declara la tabla de daños; puede ser anterior a la del reporte.", chico)
    if (any(ec$comparte)) p("† El distrito figura también en un reporte departamental del mismo evento.", chico)
  }
  for (k in seq_len(nrow(ec))) {
    dd <- x$detalle[[as.character(ec$emergency_id[k])]]
    if (is.null(dd)) next
    p(paste0("Detalle por distrito: ", nombre_emergencia(ec[k, ])), negrita, junto)
    p(paste0("Tal como lo publica INDECI en el reporte N.° ", ec$report_number[k], " del ", fecha_pe(ec$issued_at[k]), ", p. ", attr(dd, "paginas"),
      ". Datos al ", fecha_pe(ec$corte[k]), ". Son parte de las cifras de esa emergencia, no adicionales. Solo figuran los distritos con cifras de personas o viviendas."), chico, junto)
    n <- ncol(dd) - 2; names(dd)[-(1:2)] <- cortos[names(dd)[-(1:2)]]
    tb(dd, c(3.1, 3.5, rep(10.4 / max(n, 5), n)), seq_len(n) + 2)
  }
  # Evolución: desde el primer reporte guardado hasta el fin del periodo.
  primera <- TRUE
  for (id in ec$emergency_id) {
    f <- ficha_emergencia(con, id); r <- f$reportes[substr(f$reportes$issued_at, 1, 10) <= format(x$hasta), ]
    g <- datos_evolucion(r, f$avisos)
    if (length(g$series) == 0) next
    if (primera) { p("Evolución de las cifras", negrita, junto)
      p(paste0("Solo las emergencias cuyas cifras cambiaron entre reportes. Incluye los reportes guardados anteriores al periodo. ", LEYENDA_EVOLUCION, LEYENDA_CORTE), chico, junto) }
    primera <- FALSE; img <- imagen_evolucion(g)
    p(paste0(nombre_emergencia(ec[ec$emergency_id == id, ]), " (", fecha_pe(g$rango[1]), " a ", fecha_pe(g$rango[2]), ")"), normal, junto)
    doc <- officer::body_add_fpar(doc, officer::fpar(officer::external_img(img$archivo, width = img$ancho, height = img$alto, alt = img$texto), fp_p = esp))
    if (!is.null(c(g$igual, g$ausentes))) p(paste(c(g$igual, g$ausentes), collapse = " "), chico)
  }
  es <- e[e$sin_cifras, ]
  if (nrow(es) > 0) {
    p(paste0("Emergencias sin cifras de personas ni viviendas (", nrow(es), "). INDECI reporta o enumera:"), negrita, junto)
    tb(data.frame(Emergencia = nombre_emergencia(es), Reporte = paste0("N.° ", es$report_number, "\n", fecha_pe(es$issued_at)),
                  `Daños mencionados` = oracion(vacio(es$otros_danos)), check.names = FALSE), c(5.2, 2.3, 9.5))
  }
  tema <- function(titulo, sector, introduccion, clave) {
    h(titulo); p(introduccion)
    o <- x$otros[x$otros$sector == sector, ]
    if (nrow(o) > 0) {
      p("Daños y servicios reportados", negrita, junto)
      tb(data.frame(Lugar = stringr::str_to_title(ifelse(is.na(o$district), ifelse(is.na(o$province), e$place_name[match(o$emergency_id, e$emergency_id)], o$province), o$district)),
        Dato = oracion(o$indicator), Valor = paste0(ifelse(is.na(o$value), oracion(o$raw_value), numero(o$value, !is.na(o$note))), ifelse(is.na(o$unit), "", paste0(" ", o$unit))),
        Fuente = paste0("Rep. ", o$reporte, ", p. ", o$page)), c(4.5, 6, 3, 3.5), 3, 9)
    }
    al <- x$ayuda[x$ayuda$kind == "albergue" & sector == "alojamiento", ]
    if (nrow(al) > 0) {
      p("Albergues temporales", negrita, junto)
      tb(data.frame(Albergue = stringr::str_to_title(al$place), Concepto = oracion(al$item), Cantidad = numero(al$value, !is.na(al$note)),
        Fuente = paste0("Rep. ", al$reporte, ", p. ", al$page)), c(7, 3.5, 3, 3.5), 3, 9)
    }
    b <- x$ayuda[x$ayuda$kind == "bien" & x$ayuda$sector == sector, ]
    if (nrow(b) > 0) {
      p("Bienes de ayuda humanitaria", negrita, junto)
      # Una fila por entrega. No se suman reportes: pueden repetir la misma ayuda.
      lote <- factor(paste(b$given_by, b$reporte), levels = unique(paste(b$given_by, b$reporte)))
      filas <- lapply(split(b, lote), function(g) data.frame(`Entregado por` = g$given_by[1],
        `Bienes y cantidades` = paste0(oracion(g$item), ": ", numero(g$value, !is.na(g$note)), ifelse(is.na(g$unit) | g$unit == "", "", paste0(" ", g$unit)), collapse = "; "),
        Fuente = paste0("Rep. ", g$reporte[1], ", p. ", paste(unique(g$page), collapse = " y ")), check.names = FALSE))
      tb(do.call(rbind, filas), c(3.6, 10.4, 3))
    }
    a <- x$acciones[!is.na(x$acciones$topics) & grepl(sector, x$acciones$topics, fixed = TRUE) & !x$acciones$omitido, ]
    a <- a[!duplicated(paste(normalizar_texto(a$action), a$start_date)), ]
    a <- a[order(a$start_date, decreasing = TRUE), ]
    if (nrow(a) > 0) {
      p("Acciones relacionadas", negrita, junto)
      tope <- 25
      if (nrow(a) > tope) p(paste0("Se muestran las ", tope, " más recientes de ", nrow(a), ". Las demás están en la sección 5 y en el anexo."), chico, junto)
      a <- utils::head(a, tope)
      tb(data.frame(Fecha = fecha_pe(a$start_date), Entidad = vacio(a$entity), `Acción (texto de INDECI)` = a$action,
        Fuente = paste0("Rep. ", a$reporte, ", p. ", a$page), check.names = FALSE), c(1.9, 3.6, 9, 2.5))
    }
    if (nrow(o) + nrow(b) + nrow(a) + nrow(al) == 0) p("Los reportes del periodo no contienen información sobre este tema.")
  }
  tema("Agua, saneamiento e higiene", "agua_saneamiento", paste("Las tablas de daños de INDECI no incluyen una columna de agua o saneamiento.",
    "Esta sección reúne lo que aparece en evaluaciones rápidas, ayuda entregada y acciones, seleccionado por palabras clave."))
  tema("Alojamiento", "alojamiento", "Albergues, bienes para techo y abrigo, y acciones relacionadas. Las viviendas dañadas figuran en la sección 1.")
  tema("Medios de vida", "medios_vida", "Agricultura, ganadería, pesca, comercio y riego, según lo reportado.")

  h("Acciones de respuesta y rehabilitación")
  p("Acciones iniciadas dentro del periodo, o sin fecha indicada. Las iniciadas antes no se muestran, aunque sigan en curso.")
  for (id in e$emergency_id) {
    a <- x$acciones[x$acciones$emergency_id == id & x$acciones$kind == "tabla", ]
    if (nrow(a) == 0) next
    h(nombre(id), 2)
    p(paste0("Reporte N.° ", a$reporte[1], ", tabla 4.1."), chico, junto)
    tb(data.frame(Entidad = vacio(a$entity), Inicio = fecha_pe(a$start_date), Fin = fecha_pe(a$end_date), `Acción` = vacio(a$action),
                  Fuente = vacio(a$source), check.names = FALSE), c(3.6, 1.9, 1.9, 5.2, 4.4))
  }

  h("Datos por verificar")
  av <- x$avisos
  if (nrow(av) > 0) {
    p("El programa conserva la cifra de INDECI y señala el motivo de la duda.")
    tb(data.frame(Fuente = paste0("Rep. ", av$reporte, ", p. ", av$page), Lugar = stringr::str_to_title(vacio(ifelse(!is.na(av$district), av$district, ifelse(!is.na(av$province), av$province, av$department)))),
      Dato = oracion(av$indicator), Cifra = av$raw_value, Motivo = av$note), c(2.6, 3.2, 3.6, 1.6, 6), 4)
  } else p("No se detectaron cifras dudosas en los reportes usados.")
  rv <- x$reportes[x$reportes$needs_review == 1, ]
  if (nrow(rv) > 0) {
    p("Reportes cuya asociación a una emergencia conviene revisar", negrita, junto)
    tb(data.frame(Reporte = paste("N.°", rv$report_number), Emergencia = nombre_emergencia(rv), Motivo = rv$review_note), c(2.2, 6, 8.8))
  }
  ex <- e[!is.na(e$extraction_note), ]
  if (nrow(ex) > 0) {
    p("Reportes con problemas de lectura", negrita, junto)
    tb(data.frame(Reporte = paste("N.°", ex$ultimo_report_number), Motivo = ex$extraction_note), c(3, 14))
  }

  h("Fuentes")
  fu <- unique(rbind(data.frame(n = e$report_number, f = e$issued_at, u = e$source_url, em = nombre_emergencia(e)),
                     data.frame(n = e$ultimo_report_number, f = e$ultimo_issued_at, u = e$ultimo_source_url, em = nombre_emergencia(e))))
  for (i in order(fu$f, decreasing = TRUE)) doc <- officer::body_add_fpar(doc, officer::fpar(
    officer::ftext(paste0("N.° ", fu$n[i], ", ", fecha_pe(fu$f[i]), ". ", fu$em[i], ". "), officer::fp_text(font.family = "Calibri", font.size = 9)),
    officer::hyperlink_ftext(text = "Abrir PDF", href = fu$u[i], prop = officer::fp_text(font.family = "Calibri", font.size = 9, color = "#0563C1", underlined = TRUE))))

  doc <- officer::body_add_break(doc)
  h("Anexo. Desarrollo de acciones")
  p("Texto literal de los reportes de INDECI, ordenado por emergencia e institución. Se omiten los textos con datos personales.", chico)
  for (id in e$emergency_id) {
    a <- x$acciones[x$acciones$emergency_id == id & x$acciones$kind == "texto", ]
    a <- a[!duplicated(paste(a$entity, a$start_date, normalizar_texto(a$action))), ]
    if (nrow(a) == 0) next
    h(nombre(id), 2)
    a$entity <- ifelse(is.na(a$entity), "Institución no identificada", a$entity)
    for (en in unique(a$entity)) {
      h(en, 3); g <- a[a$entity == en, ]
      g <- g[order(g$start_date, decreasing = TRUE), ]
      for (i in seq_len(nrow(g))) doc <- officer::body_add_fpar(doc, officer::fpar(
        officer::ftext(paste0(fecha_pe(g$start_date[i]), ". "), officer::fp_text(font.family = "Calibri", font.size = 9.5, bold = TRUE)),
        officer::ftext(paste0(if (!is.na(g$sub_entity[i])) paste0(g$sub_entity[i], ": "), g$action[i]), officer::fp_text(font.family = "Calibri", font.size = 9.5)),
        officer::ftext(paste0(" (Rep. ", g$reporte[i], ", p. ", g$page[i], ")"), officer::fp_text(font.family = "Calibri", font.size = 8.5, color = "#7F7F7F")),
        fp_p = officer::fp_par(padding.bottom = 3)))
    }
  }

  doc <- pagina_word(doc, paste0("Consolidado ", dep, ", ", periodo), chico)
  dir.create(carpeta, showWarnings = FALSE, recursive = TRUE)
  archivo <- file.path(carpeta, sprintf("Consolidado_%s_%s_a_%s.docx", dep, format(x$desde), format(x$hasta)))
  # Nunca se reemplaza un informe existente: el usuario puede haberlo editado.
  if (file.exists(archivo)) archivo <- sub("\\.docx$", paste0("_", format(Sys.time(), "%Y%m%d-%H%M%S"), ".docx"), archivo)
  print(doc, target = archivo)
  archivo
}
