# Interfaz: elementos comunes (tema, tablas, enlaces y procesos en segundo plano).

ESTILOS <- "
body { font-size: .95rem; }
.navbar { --bs-navbar-padding-y: .4rem; }
.emergencia { border-top: 1px solid #c6cfdd; padding: 1rem 0; }
.emergencia h3 { font-size: 1.1rem; margin: 0 0 .5rem; }
.emergencia .suceso { color: #5b6575; font-size: .85rem; font-weight: 400; margin-left: .6rem; }
.emergencia .valores { display: grid; grid-template-columns: repeat(auto-fill, minmax(150px, 1fr)); gap: .5rem 1.25rem; }
.emergencia .valor { font-size: 1.5rem; font-weight: 600; line-height: 1.2; font-variant-numeric: tabular-nums; }
.emergencia .rotulo { font-size: .85rem; }
.emergencia .detalle { color: #5b6575; font-size: .8rem; }
.emergencia .origen { margin: .6rem 0 .5rem; font-size: .9rem; }
.nota { color: #4a5568; font-size: .87rem; }
.tabla { width: 100%; font-size: .88rem; border-collapse: collapse; }
.tabla th { text-align: left; background: #eef2f8; padding: .4rem .5rem; border-bottom: 2px solid #c6cfdd; }
details { margin: .75rem 0; }
summary { cursor: pointer; margin-bottom: .4rem; }
.tabla td { padding: .35rem .4rem; border-bottom: 1px solid #e3e7ee; vertical-align: top; }
.tabla .num { text-align: right; font-variant-numeric: tabular-nums; white-space: nowrap; }
.tabla .fija { white-space: nowrap; }
.tabla th.num { white-space: normal; }
.input-daterange input { padding-left: .3rem; padding-right: .3rem; }
.tabla tr.actual td { background: #fff6dd; }
.tabla-ancha { overflow-x: auto; margin-bottom: 1.25rem; }
.cambio { color: #5b6575; font-size: .8rem; display: block; }
.marca { display: inline-block; font-size: .78rem; padding: 0 .4rem; border-radius: 4px; background: #fff0c2; color: #6b4a00; white-space: nowrap; }
.evoluciones { display: grid; grid-template-columns: repeat(auto-fill, minmax(270px, 1fr)); gap: .75rem 1.25rem; max-width: 68rem; }
.evolucion { margin: 0; }
.evolucion svg { width: 100%; height: auto; display: block; }
.evolucion text { font-size: 11px; fill: #5b6575; font-variant-numeric: tabular-nums; }
.evolucion .titulo { font-size: 13px; font-weight: 600; fill: #1d2433; }
.evolucion .valor { font-size: 12.5px; font-weight: 600; fill: #1d2433; }
.evolucion .lectura { font-size: 11.5px; fill: #1d2433; }
.evolucion .menor { font-size: 11px; fill: #5b6575; }
.evolucion .guia { stroke: #e3e7ee; stroke-width: 1; }
.evolucion .base { stroke: #aab3c2; stroke-width: 1; }
.evolucion .linea { fill: none; stroke: #2a5fb0; stroke-width: 2; stroke-linejoin: round; }
.evolucion .punto { fill: #2a5fb0; stroke: #fff; stroke-width: 1.5; }
.evolucion .punto.repetido { fill: #fff; stroke: #2a5fb0; }
.evolucion .zona { fill: transparent; }
.evolucion .cursor { stroke: #5b6575; stroke-width: 1; }
.evolucion .franja .cursor, .evolucion .franja .lectura { visibility: hidden; pointer-events: none; }
.evolucion .franja:hover .cursor, .evolucion .franja:hover .lectura { visibility: visible; }
h2.dia { font-size: 1.05rem; margin: 1.5rem 0 0; padding-bottom: .35rem; }
.noticia { border-top: 1px solid #c6cfdd; padding: .75rem 0; max-width: 60rem; }
.noticia h3 { font-size: 1.02rem; margin: 0 0 .25rem; line-height: 1.35; }
.noticia p { margin: 0 0 .25rem; }
.noticia .extracto { font-size: .92rem; }
.noticia .btn-link { font-size: .82rem; }
.resumen { max-width: 60rem; }
.resumen ol > li { margin-bottom: .8rem; }
h3.seccion { font-size: 1.1rem; margin: 1.25rem 0 .5rem; }
table.dataTable { font-size: .84rem; }
.datatables { overflow-x: auto; }
.datatables table.dataTable thead > tr > th { padding: .35rem 1.05rem .35rem .35rem; font-size: .8rem; background-color: #eef2f8; }
.datatables table.dataTable tbody td { padding: .3rem .4rem; }
.datatables table.dataTable tbody td.ancha { min-width: 190px; }
table.dataTable.elegible tbody tr { cursor: pointer; }
"

tema_app <- function() bslib::bs_theme(version = 5, primary = "#1F3864", base_font = "'Segoe UI', system-ui, sans-serif",
                                       heading_font = "'Segoe UI', system-ui, sans-serif")

IDIOMA_TABLA <- list(search = "Buscar:", lengthMenu = "Mostrar _MENU_ filas", info = "_START_ a _END_ de _TOTAL_",
  infoEmpty = "Sin filas", infoFiltered = "(de _MAX_ en total)", zeroRecords = "Ninguna fila coincide", emptyTable = "No hay datos",
  processing = "Cargando...", paginate = list(first = "Primera", last = "Última", `next` = "Siguiente", previous = "Anterior"))

# Los valores se ordenan como números o fechas y solo se da formato al mostrarlos.
VER_NUMERO <- "function(d,t){ if(t!=='display') return d; return (d===null||d==='') ? '\u2014' : Number(d).toLocaleString('en-US'); }"
VER_FECHA <- "function(d,t){ if(t!=='display') return d; return d ? d.substring(8,10)+'/'+d.substring(5,7)+'/'+d.substring(0,4) : '\u2014'; }"

# Tabla interactiva. 'numeros', 'fechas' y 'html' son nombres de columnas.
tabla_interactiva <- function(d, numeros = NULL, fechas = NULL, html = NULL, ancha = NULL, elegir = FALSE, filas = 15, orden = list()) {
  pos <- function(x) as.list(match(x, names(d)) - 1)
  defs <- list(list(targets = "_all", defaultContent = "\u2014"))
  if (length(numeros)) defs <- c(list(list(targets = pos(numeros), render = DT::JS(VER_NUMERO), className = "dt-right")), defs)
  if (length(ancha)) defs <- c(list(list(targets = pos(ancha), className = "ancha")), defs)
  if (length(fechas)) defs <- c(list(list(targets = pos(fechas), render = DT::JS(VER_FECHA))), defs)
  escapar <- setdiff(seq_along(d), match(html, names(d)))
  DT::datatable(d, rownames = FALSE, selection = if (elegir) "single" else "none", escape = escapar,
    class = paste("display compact", if (elegir) "elegible"),
    options = list(language = IDIOMA_TABLA, pageLength = filas, lengthChange = FALSE, columnDefs = defs, order = orden,
                   autoWidth = FALSE, dom = if (nrow(d) > filas) "ftip" else "ft"))
}

# Tabla sencilla. Las celdas que ya son HTML se pasan con htmltools::HTML o como lista.
tabla_simple <- function(d, numeros = NULL, resaltar = NULL, fija = NULL) {
  clase <- ifelse(names(d) %in% numeros, "num", ifelse(names(d) %in% fija, "fija", ""))
  htmltools::div(class = "tabla-ancha", htmltools::tags$table(class = "tabla",
    htmltools::tags$thead(htmltools::tags$tr(Map(function(n, k) htmltools::tags$th(class = k, scope = "col", n), names(d), clase))),
    htmltools::tags$tbody(lapply(seq_len(nrow(d)), function(i) htmltools::tags$tr(class = if (i %in% resaltar) "actual",
      Map(function(col, k) htmltools::tags$td(class = k, col[[i]]), unname(as.list(d)), clase))))))
}

# Enlaces al PDF guardado (servido solo a esta computadora) y a la página de INDECI.
# En el acceso compartido se enlaza la publicación original en lugar de la copia.
url_pdf <- function(file_path, pagina = NULL) paste0(if (solo_lectura()) url_publica(file_path) else paste0("pdf/", utils::URLencode(sub("^data/raw/indeci/", "", file_path))),
                                                     if (!is.null(pagina)) paste0("#page=", pagina))
enlace <- function(texto, url) htmltools::tags$a(href = url, target = "_blank", rel = "noopener", texto)

# Ejecuta un script del proyecto sin detener la pantalla. Continúa aunque se cierre.
lanzar_script <- function(raiz, script, args = character()) {
  salida <- tempfile(fileext = ".log")
  p <- processx::process$new(file.path(R.home("bin"), "Rscript.exe"), c(file.path(raiz, "scripts", script), args),
    stdout = salida, stderr = "2>&1", cleanup = FALSE, windows_hide_window = TRUE)
  list(proceso = p, salida = salida)
}
leer_salida <- function(tarea) if (file.exists(tarea$salida)) readLines(tarea$salida, warn = FALSE, encoding = "UTF-8") else character()
