# Página fija: un solo archivo HTML con lo esencial, para publicarlo en internet.
#
# No tiene servidor ni base de datos detrás: es una foto de los datos en un momento, y lo
# dice arriba. Usa las mismas funciones que la aplicación, así que muestra las mismas cifras.
# Solo incluye lo que puede ser público: cifras y enlaces a INDECI, y títulos de noticias con
# su enlace. No lleva textos de los reportes (pueden tener datos personales), ni extractos
# de los medios, ni rutas de esta computadora.

DIAS_PAGINA <- 30      # emergencias con reportes en los últimos 30 días
DIAS_NOTICIAS <- 7

ESTILOS_PAGINA <- "
:root { color-scheme: light dark; --fondo:#f6f7f9; --panel:#fff; --suave:#eef2f8; --tinta:#1d2433; --tinta2:#4a5568; --linea:#dde2ea; --acento:#2a5fb0; --marca:#1f3864; --aviso:#fff0c2; --aviso-t:#6b4a00; }
@media (prefers-color-scheme: dark) { :root { --fondo:#101318; --panel:#191d24; --suave:#242b36; --tinta:#eef1f6; --tinta2:#aab4c3; --linea:#303845; --acento:#86b0f2; --marca:#c9dafa; --aviso:#4a3a10; --aviso-t:#ffe3a0; } }
* { box-sizing: border-box; }
body { margin: 0; background: var(--fondo); color: var(--tinta); font: 15px/1.45 'Segoe UI', system-ui, -apple-system, Roboto, sans-serif; }
a { color: var(--acento); } a:focus-visible, summary:focus-visible { outline: 2px solid var(--acento); outline-offset: 2px; border-radius: 4px; }
.ancho { max-width: 1320px; margin: 0 auto; padding: 0 1.25rem; }
header .ancho { display: flex; flex-wrap: wrap; gap: .4rem 1.5rem; align-items: baseline; padding-top: 1.1rem; }
h1 { font-size: 1.35rem; margin: 0; color: var(--marca); } h2 { font-size: 1.25rem; margin: 0 0 .2rem; } h3 { font-size: 1rem; margin: 1.5rem 0 .5rem; }
.nota { color: var(--tinta2); font-size: .87rem; } p { margin: 0 0 .5rem; }
.marca { display: inline-block; font-size: .78rem; padding: 0 .45rem; border-radius: 4px; background: var(--aviso); color: var(--aviso-t); }
#estado[data-viejo] { background: var(--aviso); color: var(--aviso-t); padding: 0 .5rem; border-radius: 4px; }
.pestanas { display: flex; flex-wrap: wrap; gap: .35rem; margin: .9rem 0 1rem; }
.pestanas a { padding: .4rem .85rem; border-radius: 8px; text-decoration: none; color: var(--tinta2); background: var(--suave); }
.pestanas a[aria-current] { background: var(--acento); color: var(--panel); font-weight: 600; }
.js [data-vista][hidden] { display: none; }
.lista { list-style: none; margin: 0; padding: 0; }
.lista a { display: block; padding: .6rem .8rem; border-bottom: 1px solid var(--linea); text-decoration: none; color: var(--tinta); }
.lista a:hover { background: var(--suave); } .lista a[aria-current] { background: var(--suave); box-shadow: inset 0 0 0 1px var(--acento); border-radius: 8px; }
.lista strong { display: block; font-weight: 600; } .lista .dato { font-variant-numeric: tabular-nums; }
.panel { background: var(--panel); border: 1px solid var(--linea); border-radius: 12px; }
.novedades { max-width: 62rem; } .novedades .lista li:last-child a { border-bottom: 0; } .lateral summary { padding: .7rem .8rem; } .ficha, .noticias { padding: 1.1rem 1.25rem; }
.js .volver { display: none; } .volver { display: inline-block; margin-bottom: .7rem; }
.valores { display: grid; grid-template-columns: repeat(auto-fill, minmax(135px, 1fr)); gap: .8rem 1.1rem; margin: .9rem 0; }
.valores b { display: block; font-size: 1.6rem; line-height: 1.15; font-variant-numeric: tabular-nums; }
summary { cursor: pointer; } details { margin: 1rem 0 0; } .lateral details { margin: 0; }
.tabla-ancha { overflow-x: auto; margin: .5rem 0; } .tabla { border-collapse: collapse; width: 100%; font-size: .87rem; }
.tabla th { text-align: left; background: var(--suave); } .tabla th, .tabla td { padding: .35rem .5rem; border-bottom: 1px solid var(--linea); }
.tabla .num { text-align: right; font-variant-numeric: tabular-nums; } .tabla .fija { white-space: nowrap; }
.evoluciones { display: grid; grid-template-columns: repeat(auto-fill, minmax(260px, 1fr)); gap: .75rem 1.25rem; }
.evolucion { margin: 0; } .evolucion svg { width: 100%; height: auto; display: block; }
.evolucion text { font-size: 11px; fill: var(--tinta2); } .evolucion .titulo { font-size: 13px; font-weight: 600; fill: var(--tinta); }
.evolucion .valor { font-size: 12.5px; font-weight: 600; fill: var(--tinta); } .evolucion .lectura { font-size: 11.5px; fill: var(--tinta); }
.evolucion .guia { stroke: var(--linea); } .evolucion .base, .evolucion .cursor { stroke: var(--tinta2); }
.evolucion .linea { fill: none; stroke: var(--acento); stroke-width: 2; stroke-linejoin: round; }
.evolucion .punto { fill: var(--acento); stroke: var(--panel); stroke-width: 1.5; } .evolucion .punto.repetido { fill: var(--panel); stroke: var(--acento); }
.evolucion .zona { fill: transparent; } .evolucion .franja .cursor, .evolucion .franja .lectura { visibility: hidden; pointer-events: none; }
.evolucion .franja:hover .cursor, .evolucion .franja:hover .lectura { visibility: visible; }
.noticias { max-width: 62rem; } .noticias ol { padding-left: 1.6rem; } .noticias li { margin-bottom: .75rem; }
footer { margin: 2rem 0; }
@media (min-width: 900px) { .doble { display: grid; grid-template-columns: 340px minmax(0, 1fr); gap: 1.1rem; align-items: start; }
  .js .lateral { position: sticky; top: .75rem; max-height: calc(100vh - 1.5rem); overflow-y: auto; } }
@media (max-width: 899px) { .ancho { padding: 0 .8rem; } .js .volver { display: inline-block; } .js .doble[data-detalle] .lateral, .js .doble:not([data-detalle]) .detalles { display: none; } .ficha, .noticias { padding: .9rem; } .ficha { margin-top: 0; } .detalles .ficha + .ficha { margin-top: 1rem; } }
@media print { .pestanas, .volver { display: none; } }
"

# La dirección (#piura, #e12, #noticias-2026-12-27) decide qué se ve: se puede compartir y
# funciona el botón de volver. Sin JavaScript se muestra todo seguido.
PROGRAMA_PAGINA <- "
(function () {
  var d = document, raiz = d.documentElement, vistas = d.querySelectorAll('[data-vista]'), alto = 0, por = {}; raiz.className = 'js';
  // Sin identificadores, el navegador no desplaza la página por su cuenta al cambiar de sección.
  d.querySelectorAll('[data-vista], .parte').forEach(function (x) { por[x.id] = x; x.dataset.id = x.id; x.removeAttribute('id'); });
  function marcar(a, si) { if (si) a.setAttribute('aria-current', 'true'); else a.removeAttribute('aria-current'); }
  function ver() {
    var h = decodeURIComponent(location.hash.slice(1)), el = por[h], vista = el && el.closest('[data-vista]') || vistas[0];
    vistas.forEach(function (v) { v.hidden = v !== vista; });
    d.querySelectorAll('.principal a').forEach(function (a) { marcar(a, a.getAttribute('href') === '#' + vista.dataset.id); });
    var partes = vista.querySelectorAll('.parte'), una = el && el.classList.contains('parte') ? el : partes[0];
    partes.forEach(function (p) { p.hidden = p !== una; });
    vista.querySelectorAll('.lista a, .dias a').forEach(function (a) { marcar(a, una && a.getAttribute('href') === '#' + una.dataset.id); });
    var doble = vista.querySelector('.doble'), dentro = !!(el && el.classList.contains('ficha')), antes = doble && doble.hasAttribute('data-detalle');
    if (doble) doble.toggleAttribute('data-detalle', dentro);
    scrollTo(0, !dentro && antes && innerWidth < 900 ? alto : 0);
  }
  d.addEventListener('click', function (e) { if (e.target.closest('.lista a')) alto = scrollY; });
  addEventListener('hashchange', ver); ver();
  var s = d.getElementById('estado'), horas = (Date.now() - Date.parse(s.dataset.hora)) / 36e5;
  if (horas > 26) { s.dataset.viejo = ''; s.textContent += ' · sin actualizar desde hace ' + (horas < 48 ? 'más de un día' : Math.floor(horas / 24) + ' días'); }
})();
"

# Emergencias con algún reporte de hoy o de ayer, de todos los departamentos: qué cifra
# cambió respecto del reporte anterior. Es lo primero que se ve.
novedades_pagina <- function(con, datos, hasta) {
  corto <- function(i) sub("^personas ", "", i); limite <- format(hasta - 1); total <- 0
  grupos <- lapply(names(datos), function(dep) {
    e <- datos[[dep]]$emergencias; if (is.null(e)) return(NULL)
    e <- e[substr(e$ultimo_issued_at, 1, 10) >= limite, ]; if (nrow(e) == 0) return(NULL)
    a <- cifras_anteriores(con, dep, e); total <<- total + nrow(e)
    cambio <- substr(e$issued_at, 1, 10) >= limite & rowSums(a[CIFRAS_CLAVE] != e[CIFRAS_CLAVE], na.rm = TRUE) > 0
    primero <- order(!cambio, e$sin_cifras); e <- e[primero, ]; a <- a[primero, ]          # lo que cambió, arriba
    htmltools::tagList(htmltools::h3(paste0(stringr::str_to_title(dep), " (", nrow(e), ")")), htmltools::tags$ul(class = "lista panel", lapply(seq_len(nrow(e)), function(k) {
      reciente <- !e$sin_cifras[k] && substr(e$issued_at[k], 1, 10) >= limite
      cambian <- if (reciente) Filter(function(i) !is.na(a[[i]][k]) && !is.na(e[[i]][k]) && a[[i]][k] != e[[i]][k], CIFRAS_CLAVE)
      situacion <- if (e$sin_cifras[k]) NULL else if (!reciente) "El último reporte no trae cifras; se mantienen las anteriores"
        else if (is.na(a$issued_at[k])) "Primeras cifras" else if (length(cambian) == 0) "Sin cambios en las cifras"
        else paste0("Cambió: ", paste0(corto(cambian), " ", vapply(cambian, function(i) paste(numero(a[[i]][k]), "→", numero(e[[i]][k])), ""), collapse = "; "))
      htmltools::tags$li(htmltools::tags$a(href = paste0("#e", e$emergency_id[k]), htmltools::strong(nombre_emergencia(e[k, ])), htmltools::div(class = "dato", cifras_breves(e[k, ])),
        if (!is.null(situacion)) htmltools::div(class = if (length(cambian) > 0) "marca" else "nota", situacion), htmltools::div(class = "nota", paste0("Reporte N.° ", e$ultimo_report_number[k], " del ", hora_pe(e$ultimo_issued_at[k])))))
    })))
  })
  htmltools::tags$section(id = "novedades", `data-vista` = NA, `aria-label` = "Novedades",
    htmltools::p(if (total == 0) "No hay reportes de hoy ni de ayer." else htmltools::tagList(htmltools::strong(paste(total, if (total == 1) "emergencia" else "emergencias")), paste0(" con reportes del ", fecha_pe(hasta - 1), " o del ", fecha_pe(hasta), "."))),
    htmltools::div(class = "novedades", grupos))
}

# "1 fallecida · 340 afectadas": hasta tres cifras mayores que cero, primero las personas.
cifras_breves <- function(e) {
  v <- unlist(e[1, CIFRAS_CLAVE]); v <- v[!is.na(v)]
  if (length(v) == 0) return("Sin cifras de personas o viviendas")
  v <- utils::head(v[v > 0], 3); if (length(v) == 0) return("Cifras en cero")
  n <- sub("^personas ", "", names(v)); n[v == 1] <- gsub("s\\b", "", n[v == 1])
  paste(numero(v), n, collapse = " · ")
}
enlace_web <- function(texto, url) if (grepl("^https?://", url)) htmltools::tags$a(href = utils::URLencode(url), rel = "noopener noreferrer", texto, .noWS = "outside") else texto

ficha_pagina <- function(con, e, previo, volver) {
  f <- ficha_emergencia(con, e$emergency_id); r <- f$reportes; usados <- CIFRAS_CLAVE[!is.na(unlist(e[1, CIFRAS_CLAVE]))]
  con_datos <- CIFRAS_CLAVE[vapply(CIFRAS_CLAVE, function(i) any(!is.na(r[[i]])), NA)]
  g <- datos_evolucion(r, f$avisos); dd <- f$detalle; if (!is.null(dd)) names(dd)[-(1:2)] <- ROTULOS_CIFRAS[names(dd)[-(1:2)]]
  t <- data.frame(Reporte = I(lapply(seq_len(nrow(r)), function(k) enlace_web(paste("N.°", r$report_number[k]), r$source_url[k]))), Fecha = paste(fecha_pe(r$issued_at), substr(r$issued_at, 12, 16)), `Datos al` = fecha_pe(r$damage_updated_at), check.names = FALSE)
  for (i in con_datos) t[[ROTULOS_CIFRAS[[i]]]] <- numero(r[[i]])
  htmltools::tags$article(class = "ficha panel parte", id = paste0("e", e$emergency_id),
    htmltools::tags$a(class = "volver", href = paste0("#", volver), "← Volver a la lista"),
    htmltools::h2(nombre_emergencia(e)), htmltools::p(class = "nota", texto_suceso(e), if (e$dudosa) htmltools::span(class = "marca", "Cifra por verificar")),
    if (length(usados) > 0) htmltools::div(class = "valores", lapply(usados, function(i) htmltools::div(htmltools::tags$b(numero(e[[i]])), oracion(i),
      if (!is.na(previo[[i]]) && previo[[i]] != e[[i]]) htmltools::div(class = "nota", paste0("Antes: ", numero(previo[[i]]), " (", fecha_pe(previo$issued_at), ")"))))) else htmltools::p("Los reportes del periodo no traen cifras de personas ni viviendas."),
    htmltools::p(class = "nota", if (length(usados) > 0) htmltools::tagList(paste0("Datos al ", hora_pe(e$corte), ", según el "), enlace_web(paste("reporte N.°", e$report_number), e$source_url), paste0(" del ", fecha_pe(e$issued_at), "."))
      else htmltools::tagList("Último: ", enlace_web(paste("reporte N.°", e$ultimo_report_number), e$ultimo_source_url), paste0(" del ", fecha_pe(e$ultimo_issued_at), ".")),
      if (e$corte_errata) " La fecha de corte que dice el PDF no puede ser correcta; se usa la del reporte.",
      if (length(usados) > 0 && e$ultimo_document_id != e$document_id) htmltools::tagList(" El más reciente, ", enlace_web(paste("N.°", e$ultimo_report_number), e$ultimo_source_url), paste0(" del ", fecha_pe(e$ultimo_issued_at), ", no trae cifras."))),
    if (!is.null(g)) htmltools::tagList(htmltools::h3("Evolución"),
      if (length(g$series) > 0) htmltools::tagList(htmltools::div(class = "evoluciones", Map(function(s, i) recuadro_evolucion(s, oracion(i), g$rango), unname(g$series), names(g$series))),
        htmltools::p(class = "nota", paste0(LEYENDA_EVOLUCION, if (g$cortada) LEYENDA_CORTE, " Pase el puntero, o toque, para ver cada valor."))),
      if (!is.null(g$igual)) htmltools::p(class = "nota", g$igual), if (!is.null(g$ausentes)) htmltools::p(class = "nota", g$ausentes)),
    htmltools::tags$details(htmltools::tags$summary(paste0("Cifras en cada reporte (", nrow(r), ")")), tabla_simple(t[rev(seq_len(nrow(t))), , drop = FALSE], numeros = unname(ROTULOS_CIFRAS[con_datos]), fija = c("Reporte", "Fecha", "Datos al")),
      htmltools::p(class = "nota", "Cada reporte reemplaza al anterior; no se suman. — es dato no reportado.")),
    if (!is.null(dd)) htmltools::tags$details(htmltools::tags$summary(paste0("Detalle por distrito (", nrow(dd), ")")), tabla_simple(dd, numeros = names(dd)[-(1:2)], fija = "Distrito"),
      htmltools::p(class = "nota", paste0("Tal como lo publica el reporte N.° ", f$con_cifras$report_number, " del ", fecha_pe(f$con_cifras$issued_at), ". Son parte de las cifras de esta emergencia, no adicionales."))))
}

departamento_pagina <- function(con, dep, x) {
  id <- tolower(dep); nombre <- stringr::str_to_title(dep)
  if (is.null(x)) return(htmltools::tags$section(id = id, `data-vista` = NA, htmltools::p(paste0("No hay reportes de ", nombre, " en este periodo."))))
  e <- x$emergencias; e <- e[order(e$sin_cifras), ]; a <- cifras_anteriores(con, dep, e); con_c <- which(!e$sin_cifras); sin_c <- which(e$sin_cifras)
  fila <- function(k) htmltools::tags$li(htmltools::tags$a(href = paste0("#e", e$emergency_id[k]), htmltools::strong(nombre_emergencia(e[k, ])),
    htmltools::div(class = "dato", cifras_breves(e[k, ])), htmltools::span(class = "nota", if (e$sin_cifras[k]) paste("Reporte del", fecha_pe(e$ultimo_issued_at[k])) else paste("Datos al", fecha_pe(e$corte[k])), if (!is.na(e$suceso[k])) paste0(" · ", sub("^O", "o", sub("^S", "s", texto_suceso(e)[k]))))))
  htmltools::tags$section(id = id, `data-vista` = NA, `aria-label` = nombre, htmltools::p(htmltools::strong(paste(nrow(e), if (nrow(e) == 1) "emergencia" else "emergencias")),
      paste0("en ", nombre, ", con reportes del ", fecha_pe(x$desde), " al ", fecha_pe(x$hasta), ". Primero, las de más personas afectadas.")),
    htmltools::div(class = "doble",
      htmltools::div(class = "lateral panel", if (length(con_c) > 0) htmltools::tags$ul(class = "lista", lapply(con_c, fila)),
        if (length(sin_c) > 0) htmltools::tags$details(open = if (length(con_c) == 0) NA, htmltools::tags$summary(paste0("Sin cifras de personas o viviendas (", length(sin_c), ")")), htmltools::tags$ul(class = "lista", lapply(sin_c, fila)))),
      htmltools::div(class = "detalles", lapply(seq_len(nrow(e)), function(k) ficha_pagina(con, e[k, ], a[k, ], id)))))
}

noticias_pagina <- function(con) {
  tema <- DBI::dbGetQuery(con, "SELECT id, name FROM news_topics WHERE status <> 'cerrado' ORDER BY id LIMIT 1"); if (nrow(tema) == 0) return(NULL)
  d <- noticias_tema(con, tema$id); d <- d[d$area == "peru" | d$access_method == "noaa", ]; if (nrow(d) == 0) return(NULL)
  dias <- utils::head(sort(unique(substr(d$fecha, 1, 10)), decreasing = TRUE), DIAS_NOTICIAS)
  consultado <- c(consulta(con, "SELECT finished_at FROM news_runs WHERE topic_id = ? AND status IN ('correcto', 'con_errores') ORDER BY id DESC LIMIT 1", tema$id)$finished_at, NA)[1]
  punto <- function(p) { v <- p$publicaciones; v <- v[!duplicated(v$medio), ]
    htmltools::tags$li(htmltools::strong(p$titulo), htmltools::div(class = "nota", if (nrow(v) > 1) paste0(nrow(v), " medios: "), lapply(seq_len(nrow(v)), function(j) htmltools::tagList(if (j > 1) ", ", enlace_web(v$source[j], v$url[j]))))) }
  htmltools::tags$section(id = "noticias", `data-vista` = NA, `aria-label` = "Noticias",
    htmltools::tags$nav(class = "pestanas dias", `aria-label` = "Día", lapply(dias, function(z) htmltools::tags$a(href = paste0("#noticias-", z), sub("/\\d{4}$", "", fecha_pe(z))))),
    lapply(dias, function(z) { r <- resumen_dia(d, z); varios <- vapply(r$puntos, function(p) p$medios > 1, NA)
      grupo <- function(titulo, p, desde = 1) if (length(p) > 0) htmltools::tagList(htmltools::h3(titulo), htmltools::tags$ol(start = desde, lapply(p, punto)))
      htmltools::tags$article(class = "noticias panel parte", id = paste0("noticias-", z), htmltools::h2(paste0(tema$name, ", ", fecha_pe(z))), htmltools::p(class = "nota", textos_resumen(r, consultado)$alcance),
        grupo("Lo que cuentan varios medios", r$puntos[varios]), grupo(if (any(varios)) "Además, en un solo medio" else "Cada hecho lo cuenta un solo medio", r$puntos[!varios], sum(varios) + 1),
        htmltools::p(class = "nota", "Selección hecha con reglas, sin interpretar ni contrastar cifras. Los títulos son textuales de los medios. Que varios coincidan no lo confirma: pueden repetir el mismo comunicado.")) }))
}

# Página completa como texto. 'hoy' permite reproducirla en las pruebas.
pagina_fija <- function(con, hoy = substr(ahora_lima(), 1, 10)) {
  hasta <- as.Date(hoy); ultima <- DBI::dbGetQuery(con, "SELECT MAX(finished_at) AS f FROM execution_logs WHERE process = 'indeci' AND status IN ('correcto', 'con_errores')")$f
  noticias <- noticias_pagina(con); datos <- lapply(stats::setNames(nm = names(DEPARTAMENTOS)), function(z) datos_consolidado(con, z, hasta - DIAS_PAGINA + 1, hasta))
  secciones <- c(list(novedades_pagina(con, datos, hasta)), lapply(names(datos), function(z) departamento_pagina(con, z, datos[[z]])))
  menu <- c("Novedades" = "novedades", stats::setNames(tolower(names(DEPARTAMENTOS)), stringr::str_to_title(names(DEPARTAMENTOS))), if (!is.null(noticias)) c("Noticias" = "noticias"))
  cuerpo <- htmltools::tagList(
    htmltools::tags$header(htmltools::div(class = "ancho", htmltools::h1("Monitor de emergencias"),
      htmltools::span(id = "estado", class = "nota", `data-hora` = if (is.na(ultima)) "" else paste0(sub(" ", "T", substr(ultima, 1, 19)), "-05:00"), if (is.na(ultima)) "Sin búsquedas registradas" else paste0("Actualizado el ", hora_pe(ultima), " (hora de Perú)")))),
    htmltools::tags$main(class = "ancho", htmltools::tags$nav(class = "pestanas principal", `aria-label` = "Secciones", Map(function(n, h) htmltools::tags$a(href = paste0("#", h), n), names(menu), unname(menu)) |> unname()),
      secciones, noticias,
      htmltools::tags$footer(class = "nota", htmltools::p("Página no oficial, elaborada con los reportes que publica INDECI. Cada cifra es la del reporte más reciente y reemplaza a la anterior: puede subir o bajar. No se suman reportes ni emergencias. Ante cualquier duda, vale el reporte original enlazado."))))
  # Solo se permite el programa incluido aquí; la página no puede cargar nada externo.
  huella_js <- openssl::base64_encode(openssl::sha256(charToRaw(enc2utf8(PROGRAMA_PAGINA))))
  paste0("<!DOCTYPE html>\n<html lang=\"es\"><head><meta charset=\"utf-8\"><meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
    "<meta http-equiv=\"Content-Security-Policy\" content=\"default-src 'none'; style-src 'unsafe-inline'; img-src data:; script-src 'sha256-", huella_js, "'; base-uri 'none'; form-action 'none'\">",
    "<meta name=\"referrer\" content=\"no-referrer\"><meta name=\"robots\" content=\"noindex\"><link rel=\"icon\" href=\"data:,\"><title>Monitor de emergencias</title><style>", ESTILOS_PAGINA, "</style></head><body>",
    as.character(cuerpo), "<script>", PROGRAMA_PAGINA, "</script></body></html>\n")
}

# Escribe la página. Primero en un archivo aparte: si algo falla, queda la anterior.
generar_pagina <- function(con, archivo) {
  dir.create(dirname(archivo), recursive = TRUE, showWarnings = FALSE); nuevo <- paste0(archivo, ".nuevo")
  writeBin(charToRaw(enc2utf8(pagina_fija(con))), nuevo)
  if (!file.rename(nuevo, archivo)) stop("No se pudo guardar la página en ", archivo)
  invisible(archivo)
}
