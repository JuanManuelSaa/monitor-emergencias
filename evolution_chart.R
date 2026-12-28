# Gráfico de evolución de una emergencia: un recuadro por cifra, con su propia escala.
#
# La línea es escalonada porque cada cifra vale hasta que otro reporte la reemplaza; no
# se suma ni se estima nada entre reportes. Si un reporte con cifras no trae una de
# ellas, la línea se corta: «no reportado» no es cero.

# Serie de un indicador, un renglón por reporte que trae alguna cifra. 'tramo' cambia
# donde la línea debe cortarse; 'repetida' marca datos con la misma fecha y valor que antes.
serie_evolucion <- function(r, indicador, avisos = NULL) {
  r <- r[rowSums(!is.na(r[CIFRAS_CLAVE])) > 0, ]; v <- r[[indicador]]
  d <- data.frame(reporte = r$report_number, fecha = r$issued_at, corte = r$damage_updated_at, valor = v, tramo = cumsum(is.na(v)),
    dudosa = paste(r$document_id, rep(indicador, nrow(r))) %in% paste(avisos$document_id, avisos$indicator))
  d <- d[!is.na(d$valor), ]; n <- nrow(d)
  d$repetida <- if (n == 0) logical() else c(FALSE, !is.na(d$corte[-1]) & !is.na(d$corte[-n]) & d$corte[-1] == d$corte[-n] & d$valor[-1] == d$valor[-n])
  d
}

# Descripción para lectores de pantalla. Añade el mínimo y el máximo si no están en los extremos.
describir_serie <- function(s, titulo) {
  n <- nrow(s); v <- s$valor
  paste0(titulo, ": de ", numero(v[1]), " (", fecha_pe(s$fecha[1]), ") a ", numero(v[n]), " (", fecha_pe(s$fecha[n]), ")",
    if (min(v) < min(v[c(1, n)]) || max(v) > max(v[c(1, n)])) paste0(", con valores entre ", numero(min(v)), " y ", numero(max(v))))
}

# Un recuadro en SVG. Al pasar el puntero se ve el valor de cada reporte.
recuadro_evolucion <- function(s, titulo, rango) {
  ancho <- 320; alto <- 172; izq <- 42; der <- 278; arriba <- 58; abajo <- 146     # a la derecha queda sitio para el último valor
  t <- as.numeric(as.POSIXct(s$fecha, tz = "UTC")); lim <- as.numeric(as.POSIXct(rango, tz = "UTC"))
  marcas <- pretty(c(0, max(s$valor, 1)), n = 3); marcas <- marcas[marcas == round(marcas)]; tope <- max(marcas, s$valor)
  px <- function(z) round(izq + 6 + (z - lim[1]) / max(diff(lim), 1) * (der - izq - 12), 1)
  py <- function(z) round(abajo - z / tope * (abajo - arriba), 1)
  x <- px(t); y <- py(s$valor); n <- nrow(s); tg <- htmltools::tag
  texto <- function(tx, x, y, ancla = "start", clase = "eje") tg("text", list(x = x, y = y, `text-anchor` = ancla, class = clase, tx))
  lineas <- lapply(split(seq_len(n), s$tramo), function(k) if (length(k) > 1)
    tg("path", list(class = "linea", d = paste0("M", x[k[1]], ",", y[k[1]], paste0("H", x[k[-1]], "V", y[k[-1]], collapse = "")))))
  # Franja de cada reporte: llega hasta la mitad del camino a sus vecinos.
  medio <- if (n > 1) (x[-1] + x[-n]) / 2 else numeric(); desde <- c(izq, medio); hasta <- c(medio, der)
  htmltools::tags$figure(class = "evolucion", tg("svg", list(viewBox = paste(0, 0, ancho, alto), role = "img",
    `aria-label` = paste0(describir_serie(s, titulo), ". El detalle está en la tabla."),
    texto(titulo, 4, 16, clase = "titulo"),
    lapply(marcas, function(m) htmltools::tagList(tg("line", list(class = if (m == 0) "base" else "guia", x1 = izq, x2 = der, y1 = py(m), y2 = py(m))), texto(numero(m), izq - 6, py(m) + 4, "end"))),
    texto(sub("/\\d{4}$", "", fecha_pe(rango[1])), izq + 6, abajo + 18, "start"), texto(sub("/\\d{4}$", "", fecha_pe(rango[2])), der - 6, abajo + 18, "end"),
    lineas,
    lapply(order(!s$repetida), function(k) tg("circle", list(class = if (s$repetida[k]) "punto repetido" else "punto", cx = x[k], cy = y[k], r = if (s$repetida[k]) 3 else 4.5))),
    texto(numero(s$valor[n]), x[n] + 9, y[n] + 4, clase = "valor"),
    lapply(seq_len(n), function(k) tg("g", list(class = "franja",
      tg("rect", list(x = desde[k], y = 22, width = max(hasta[k] - desde[k], 1), height = abajo - 22, class = "zona")),
      tg("line", list(class = "cursor", x1 = x[k], x2 = x[k], y1 = arriba - 6, y2 = abajo)),
      texto(paste0(numero(s$valor[k]), if (s$dudosa[k]) " (por verificar)", " · Rep. ", s$reporte[k], ", ", sub("/\\d{4}$", "", fecha_pe(s$fecha[k])), " ", substr(s$fecha[k], 12, 16)), 4, 33, clase = "lectura"),
      if (!is.na(s$corte[k])) texto(paste0("Datos al ", fecha_pe(s$corte[k]), if (s$repetida[k]) " (repite los anteriores)"), 4, 46, clase = "lectura menor")))))))
}

# Lo que muestran la pantalla y el Word: series que cambian, rango de fechas y frases sobre
# las que no. NULL si no hay al menos dos reportes con una misma cifra.
datos_evolucion <- function(reportes, avisos = NULL) {
  series <- stats::setNames(lapply(CIFRAS_CLAVE, function(i) serie_evolucion(reportes, i, avisos)), CIFRAS_CLAVE)
  series <- Filter(function(s) nrow(s) > 1, series); if (length(series) == 0) return(NULL)
  cambia <- vapply(series, function(s) length(unique(s$valor)) > 1, NA); fijas <- series[!cambia]
  # Se dice en cuántos reportes aparece cada cifra: un fallecido y un desaparecido que se
  # alternan de un reporte a otro pueden ser la misma persona.
  con_cifras <- reportes$report_number[rowSums(!is.na(reportes[CIFRAS_CLAVE])) > 0]; total <- length(con_cifras); ultimo <- con_cifras[total]
  ausentes <- names(series)[vapply(series, function(s) utils::tail(s$reporte, 1) != ultimo, NA)]
  igual <- paste0(oracion(names(fijas)), " (", vapply(fijas, function(s) paste0(numero(s$valor[1]), if (nrow(s) < total) paste0(", en ", nrow(s), " de ", total, " reportes con cifras")), ""), ")", collapse = "; ")
  list(series = series[cambia], rango = range(unlist(lapply(series, function(s) s$fecha))),
    cortada = any(vapply(series[cambia], function(s) length(unique(s$tramo)) > 1, NA)),
    igual = if (length(fijas) > 0) paste0(if (any(cambia)) "Sin cambios en los reportes que las incluyen: " else "Las cifras no han cambiado entre reportes: ", igual, "."),
    ausentes = if (length(ausentes) > 0) paste0("No figuran en el último reporte con cifras (N.° ", ultimo, "): ", paste(ausentes, collapse = ", "), "."))
}
LEYENDA_EVOLUCION <- "Cada recuadro tiene su propia escala: no compare alturas entre ellos. Un punto es un reporte, en su fecha de publicación; el punto pequeño y hueco repite datos ya publicados."
LEYENDA_CORTE <- " La línea se corta donde un reporte no trae esa cifra."

# Gráfico interactivo para la pantalla.
grafico_evolucion <- function(reportes, avisos = NULL) {
  g <- datos_evolucion(reportes, avisos); if (is.null(g)) return(NULL)
  htmltools::tagList(
    if (length(g$series) > 0) htmltools::tagList(
      htmltools::div(class = "evoluciones", Map(function(s, i) recuadro_evolucion(s, oracion(i), g$rango), g$series, names(g$series))),
      htmltools::p(class = "nota", paste0(LEYENDA_EVOLUCION, if (g$cortada) LEYENDA_CORTE, " Pase el puntero para ver cada valor."))),
    if (!is.null(g$igual)) htmltools::p(g$igual), if (!is.null(g$ausentes)) htmltools::p(g$ausentes))
}

# El mismo gráfico como imagen PNG para el Word. 'g' sale de datos_evolucion(). Devuelve el
# archivo, su tamaño en pulgadas y una descripción para lectores de pantalla.
imagen_evolucion <- function(g, archivo = tempfile(fileext = ".png")) {
  s <- g$series; columnas <- min(length(s), 3); filas <- ceiling(length(s) / 3)
  d <- do.call(rbind, Map(function(x, i) cbind(x, cifra = i, final = seq_len(nrow(x)) == nrow(x)), s, oracion(names(s))))
  d$cifra <- factor(d$cifra, oracion(names(s))); d$t <- as.POSIXct(d$fecha, tz = "UTC"); d$grupo <- paste(d$cifra, d$tramo)
  extremos <- as.POSIXct(g$rango, tz = "UTC"); azul <- "#2a5fb0"; aes <- ggplot2::aes; .data <- ggplot2::.data
  dibujo <- ggplot2::ggplot(d, aes(.data$t, .data$valor)) +
    ggplot2::geom_step(data = d[d$grupo %in% d$grupo[duplicated(d$grupo)], ], aes(group = .data$grupo), colour = azul, linewidth = 0.6) +
    ggplot2::geom_point(data = d[d$repetida, ], shape = 21, size = 1.3, colour = azul, fill = "white", stroke = 0.5) +
    ggplot2::geom_point(data = d[!d$repetida, ], shape = 21, size = 2.1, colour = "white", fill = azul, stroke = 0.4) +
    ggplot2::geom_text(data = d[d$final, ], aes(label = paste0("   ", numero(.data$valor))), hjust = 0, size = 3, fontface = "bold", family = "Calibri", colour = "#1d2433") +
    ggplot2::facet_wrap(~cifra, ncol = columnas, scales = "free_y", axes = "all_x") +
    ggplot2::scale_y_continuous(limits = c(0, NA), expand = ggplot2::expansion(c(0, 0.12)), labels = numero, breaks = function(l) { m <- pretty(c(0, l[2]), 3); m[m == round(m) & m <= l[2]] }) +
    ggplot2::scale_x_datetime(breaks = extremos, labels = function(z) format(z, "%d/%m"), limits = extremos, expand = ggplot2::expansion(c(0.06, 0.28))) +
    ggplot2::coord_cartesian(clip = "off") + ggplot2::labs(x = NULL, y = NULL) + ggplot2::theme_minimal(base_size = 8.5, base_family = "Calibri") +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), panel.grid.major.x = ggplot2::element_blank(), panel.grid.major.y = ggplot2::element_line(colour = "#e3e7ee", linewidth = 0.3),
      axis.line.x = ggplot2::element_line(colour = "#aab3c2", linewidth = 0.3), axis.text = ggplot2::element_text(colour = "#5b6575"), panel.spacing.y = ggplot2::unit(8, "pt"),
      strip.text = ggplot2::element_text(face = "bold", hjust = 0, size = 9, colour = "#1d2433"))
  ancho <- 17 / 2.54 * columnas / 3; alto <- 1.45 * filas
  grDevices::png(archivo, width = ancho, height = alto, units = "in", res = 220, type = "cairo"); on.exit(grDevices::dev.off())
  print(dibujo)
  list(archivo = archivo, ancho = ancho, alto = alto, texto = paste0(vapply(seq_along(s), function(k) { x <- s[[k]]
    describir_serie(x, oracion(names(s)[k])) }, ""), collapse = ". "))
}