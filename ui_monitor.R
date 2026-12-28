# Interfaz del módulo MONITOR. Solo muestra datos y recoge decisiones: los cálculos
# están en consolidated_data.R e indeci_review.R.

TEMAS_ACCION <- c("Todos" = "", "Agua, saneamiento e higiene" = "agua_saneamiento", "Alojamiento" = "alojamiento", "Medios de vida" = "medios_vida")
# Encabezados breves para que las tablas quepan en pantallas pequeñas.
ROTULOS_CIFRAS <- c("personas fallecidas" = "Fallec.", "personas desaparecidas" = "Desap.", "personas heridas" = "Heridos", "personas damnificadas" = "Damnif.",
  "personas afectadas" = "Afect.", "personas aisladas" = "Aislados", "viviendas destruidas" = "Viv. destr.", "viviendas inhabitables" = "Viv. inhab.",
  "viviendas afectadas" = "Viv. afect.")
numero_reporte <- function(r) paste0("N.° ", r$report_number, ifelse(is.na(r$sequence_number), "", paste0(" (serie ", r$sequence_number, ")")))

monitor_ui <- function(id) {
  ns <- shiny::NS(id); hoy <- as.Date(substr(ahora_lima(), 1, 10)); editable <- !solo_lectura()
  bslib::page_sidebar(fillable = FALSE,
    sidebar = bslib::sidebar(width = 275, open = list(desktop = "open", mobile = "always-above"),
      shiny::selectInput(ns("departamento"), "Departamento", stats::setNames(names(DEPARTAMENTOS), stringr::str_to_title(names(DEPARTAMENTOS))), selectize = FALSE),
      shiny::uiOutput(ns("inicio_departamento")),
      shiny::dateRangeInput(ns("periodo"), "Periodo de los reportes", start = format(hoy, "%Y-%m-01"), end = hoy, max = hoy,
                            format = "dd/mm/yyyy", language = "es", separator = "a", weekstart = 1),
      shiny::actionButton(ns("word"), "Preparar informe", class = "btn-primary"),
      shiny::uiOutput(ns("estado_word")),
      htmltools::hr(style = "margin:.25rem 0"),
      if (editable) shiny::actionButton(ns("actualizar"), "Buscar reportes nuevos", class = "btn-outline-primary"),
      shiny::uiOutput(ns("estado_datos"))),
    do.call(bslib::navset_tab, Filter(Negate(is.null), list(id = ns("pestana"),
      bslib::nav_panel("Resumen", value = "resumen", htmltools::br(), shiny::uiOutput(ns("encabezado")),
        shiny::radioButtons(ns("orden"), "Mostrar primero", c("Más personas afectadas" = "danos", "Datos más recientes" = "fecha"), inline = TRUE),
        shiny::uiOutput(ns("resumen"))),
      bslib::nav_panel("Emergencias", value = "emergencias", htmltools::br(),
        bslib::navset_hidden(id = ns("vista"),
          bslib::nav_panel_hidden("lista", htmltools::p(class = "nota", "Haga clic en una emergencia para ver su ficha."), DT::DTOutput(ns("emergencias"))),
          bslib::nav_panel_hidden("ficha", shiny::actionButton(ns("volver"), "Volver a la lista", class = "btn-sm btn-outline-primary"),
            shiny::uiOutput(ns("ficha")),
            htmltools::h3(class = "seccion", "Acciones del último reporte"),
            shiny::selectInput(ns("tema"), "Tema", TEMAS_ACCION, width = "280px"), DT::DTOutput(ns("acciones"))))),
      if (editable) bslib::nav_panel(shiny::textOutput(ns("titulo_revisar"), inline = TRUE), value = "revisar", htmltools::br(),
        htmltools::p("El programa agrupa los reportes en emergencias con reglas. Aquí puede corregir los casos dudosos; cada corrección se puede deshacer."),
        shiny::checkboxInput(ns("ver_todos"), "Mostrar también los reportes sin dudas", FALSE),
        DT::DTOutput(ns("pendientes")), shiny::uiOutput(ns("revision")), shiny::uiOutput(ns("historial")))))))
}

monitor_server <- function(id, raiz) shiny::moduleServer(id, function(input, output, session) {
  ns <- session$ns
  editable <- !solo_lectura(); con <- conectar(raiz)
  session$onSessionEnded(function() DBI::dbDisconnect(con))
  cambios <- shiny::reactiveVal(0)                      # aumenta con cada corrección hecha aquí
  # data_version cambia cuando otro proceso (la recopilación) escribe en la base.
  externo <- shiny::reactivePoll(5000, session, function() DBI::dbGetQuery(con, "PRAGMA data_version")[[1]], function() Sys.time())
  al_dia <- function() { cambios(); externo() }
  avisar <- function(texto, tipo = "message") shiny::showNotification(texto, type = tipo, duration = 6)

  periodo <- shiny::reactive({
    f <- input$periodo
    shiny::validate(shiny::need(length(f) == 2 && !anyNA(f), "Elija la fecha inicial y la final."),
                    shiny::need(length(f) == 2 && !anyNA(f) && f[1] <= f[2], "La fecha inicial debe ser anterior a la final."))
    f
  })
  datos <- shiny::reactive({
    al_dia()
    x <- datos_consolidado(con, input$departamento, periodo()[1], periodo()[2])
    shiny::validate(shiny::need(!is.null(x), "No hay reportes de este departamento en el periodo elegido."))
    x
  })

  # --- Resumen: última cifra de cada emergencia, sin sumar ------------------------
  LIMITE_TARJETAS <- 10
  mostrar_todas <- shiny::reactiveVal(FALSE)
  shiny::observeEvent(input$todas, mostrar_todas(TRUE))
  shiny::observeEvent(list(input$departamento, input$periodo), mostrar_todas(FALSE))
  output$inicio_departamento <- shiny::renderUI(htmltools::p(class = "nota", style = "margin:-.5rem 0 0",
    paste0("Reportes guardados desde el ", fecha_pe(DEPARTAMENTOS[[input$departamento]]), ".")))
  output$encabezado <- shiny::renderUI({
    x <- datos(); e <- x$emergencias
    htmltools::tagList(
      htmltools::p(htmltools::strong(paste0(nrow(e), if (nrow(e) == 1) " emergencia" else " emergencias")), paste0("con ", nrow(x$reportes), " reportes en el periodo."),
        if (any(e$sin_cifras)) paste0(sum(!e$sin_cifras), " tienen cifras de personas o viviendas; las demás están en la pestaña Emergencias.")),
      htmltools::p(class = "nota", "Cada cifra es la del reporte más reciente del periodo y reemplaza a la anterior: puede subir o bajar. No se suman reportes ni emergencias."))
  })
  output$resumen <- shiny::renderUI({
    e <- datos()$emergencias; e <- e[!e$sin_cifras, ]
    if (nrow(e) == 0) return(htmltools::p("Ninguna emergencia del periodo tiene cifras de personas ni viviendas."))
    if (identical(input$orden, "fecha")) e <- e[order(e$corte, decreasing = TRUE), ]
    total <- nrow(e); if (!mostrar_todas()) e <- utils::head(e, LIMITE_TARJETAS)
    a <- cifras_anteriores(con, input$departamento, e)
    momento <- function(f) paste0(fecha_pe(f), ifelse(nchar(f) > 10, paste0(", ", substr(f, 12, 16)), ""))
    htmltools::tagList(lapply(seq_len(nrow(e)), function(k) {
      usados <- CIFRAS_CLAVE[!is.na(unlist(e[k, CIFRAS_CLAVE]))]
      htmltools::tags$article(class = "emergencia",
        htmltools::h3(nombre_emergencia(e[k, ]), htmltools::span(class = "suceso", texto_suceso(e)[k]), if (e$dudosa[k]) htmltools::span(class = "marca", "Cifra por verificar")),
        htmltools::div(class = "valores", lapply(usados, function(i) htmltools::div(htmltools::div(class = "valor", numero(e[[i]][k])),
          htmltools::div(class = "rotulo", oracion(i)),
          if (!is.na(a[[i]][k]) && a[[i]][k] != e[[i]][k]) htmltools::div(class = "detalle", paste0("Antes: ", numero(a[[i]][k]), " (", fecha_pe(a$issued_at[k]), ")"))))),
        htmltools::p(class = "origen", htmltools::strong("Última actualización: "), paste0(momento(e$corte[k]), ", según el reporte N.° ", e$report_number[k],
            " del ", fecha_pe(e$issued_at[k]), ". "), enlace("Ver PDF", url_pdf(e$file_path[k])),
          if (e$corte_errata[k]) paste0(" El PDF dice «actualizado al ", fecha_pe(e$damage_updated_at[k]), "», que no puede ser correcto; se usa la fecha del reporte."),
          if (e$ultimo_document_id[k] != e$document_id[k]) paste0(" El reporte más reciente, N.° ", e$ultimo_report_number[k], " del ", fecha_pe(e$ultimo_issued_at[k]), ", no trae cifras.")),
        htmltools::tags$button(type = "button", class = "btn btn-sm btn-outline-primary",
          onclick = sprintf("Shiny.setInputValue('%s', %d, {priority: 'event'})", ns("abrir_ficha"), e$emergency_id[k]), "Ver evolución y acciones"))
    }), if (total > nrow(e)) shiny::actionButton(ns("todas"), paste0("Mostrar las ", total, " emergencias con cifras"), class = "btn-outline-primary"))
  })
  shiny::observeEvent(input$abrir_ficha, {
    elegida(as.integer(input$abrir_ficha))
    bslib::nav_select("vista", "ficha", session); bslib::nav_select("pestana", "emergencias", session)
  })
  # --- Emergencias y ficha -----------------------------------------------------
  output$emergencias <- DT::renderDT({
    e <- datos()$emergencias
    nombre <- paste0(htmltools::htmlEscape(nombre_emergencia(e)), "<br><span class='nota'>", texto_suceso(e), "</span>", ifelse(e$dudosa, "<br><span class='marca'>Cifra por verificar</span>", ""),
                     ifelse(e$comparte, "<br><span class='marca'>También en reporte departamental</span>", ""))
    d <- data.frame(Emergencia = nombre, `Último reporte` = substr(e$ultimo_issued_at, 1, 10), `Datos al` = ifelse(e$sin_cifras, NA, substr(e$corte, 1, 10)),
      check.names = FALSE)
    # Desaparecidos y aislados solo ocupan columna si hay datos.
    for (i in CIFRAS_CLAVE) if (!i %in% c("personas desaparecidas", "personas aisladas") || any(!is.na(e[[i]]))) d[[ROTULOS_CIFRAS[[i]]]] <- e[[i]]
    tabla_interactiva(d, numeros = names(d)[-(1:3)], fechas = c("Último reporte", "Datos al"), html = "Emergencia", elegir = TRUE, ancha = "Emergencia")
  })
  elegida <- shiny::reactiveVal(NULL)
  ver_lista <- function() { elegida(NULL); bslib::nav_select("vista", "lista", session) }
  shiny::observeEvent(input$emergencias_rows_selected, {
    elegida(datos()$emergencias$emergency_id[input$emergencias_rows_selected])
    bslib::nav_select("vista", "ficha", session)
  })
  shiny::observeEvent(input$volver, { ver_lista(); DT::selectRows(DT::dataTableProxy("emergencias"), NULL) })
  shiny::observeEvent(input$departamento, ver_lista(), ignoreInit = TRUE)
  ficha <- shiny::reactive({
    shiny::req(elegida()); al_dia()
    f <- ficha_emergencia(con, elegida())
    shiny::validate(shiny::need(!is.null(f), "Esta emergencia ya no tiene reportes. Vuelva a la lista."))
    f
  })
  output$ficha <- shiny::renderUI({
    f <- ficha(); r <- f$reportes; u <- f$ultimo
    usados <- CIFRAS_CLAVE[vapply(CIFRAS_CLAVE, function(i) any(!is.na(r[[i]])), NA)]
    evolucion <- data.frame(Reporte = paste("N.°", r$report_number), Serie = vacio(as.character(r$sequence_number)), Fecha = paste(fecha_pe(r$issued_at), substr(r$issued_at, 12, 16)),
      `Datos al` = fecha_pe(r$damage_updated_at), check.names = FALSE)
    for (i in usados) {
      cambio <- cambio_previo(r[[i]]); valores <- numero(r[[i]])
      evolucion[[ROTULOS_CIFRAS[[i]]]] <- lapply(seq_len(nrow(r)), function(k) htmltools::tagList(valores[k],
        if (!is.na(cambio[k]) && cambio[k] != 0) htmltools::span(class = "cambio", paste0(if (cambio[k] > 0) "+", numero(cambio[k])))))
    }
    evolucion$PDF <- lapply(seq_len(nrow(r)), function(k) htmltools::tagList(if (editable) htmltools::tagList(enlace("Copia", url_pdf(r$file_path[k])), " · "), enlace("INDECI", r$source_url[k])))
    evolucion <- evolucion[rev(seq_len(nrow(r))), , drop = FALSE]
    grafico <- grafico_evolucion(r, f$avisos)
    ay <- f$ayuda; dd <- f$detalle; rd <- f$con_cifras
    if (!is.null(dd)) names(dd)[-(1:2)] <- ROTULOS_CIFRAS[names(dd)[-(1:2)]]
    htmltools::tagList(
      htmltools::h2(style = "font-size:1.35rem;margin-top:.75rem", nombre_emergencia(u)),
      htmltools::p(class = "nota", paste0(nrow(r), if (nrow(r) == 1) " reporte guardado" else " reportes guardados", ", del ", fecha_pe(r$issued_at[1]), " al ", fecha_pe(u$issued_at),
        ". Incluye los que están fuera del periodo elegido. INDECI puede haber publicado otros que no se pudieron obtener.")),
      if (!is.null(grafico)) htmltools::tagList(htmltools::h3(class = "seccion", "Evolución de las cifras"), grafico),
      htmltools::h3(class = "seccion", "Cifras en cada reporte"),
      if (length(usados) == 0) htmltools::p("Ningún reporte contiene cifras de personas ni viviendas."),
      tabla_simple(evolucion, numeros = c("Serie", ROTULOS_CIFRAS[usados]), fija = c("Reporte", "Fecha", "Datos al", "PDF")),
      if (length(usados) > 0) htmltools::p(class = "nota", "Cada reporte reemplaza al anterior; las cifras no se suman. «Datos al» es la fecha que declara la tabla de daños. El número pequeño es la diferencia con la cifra anterior. Una variación no significa que haya un error. — es dato no reportado."),
      if (!is.null(dd)) htmltools::tagList(htmltools::h3(class = "seccion", "Detalle por distrito"),
        htmltools::p(paste0("Tal como lo publica INDECI en el reporte N.° ", rd$report_number, " del ", fecha_pe(rd$issued_at), ". Son parte de las cifras de esta emergencia, no adicionales. Solo figuran los distritos con cifras de personas o viviendas. "),
          enlace("Ver en el PDF", url_pdf(rd$file_path, sub(" .*", "", attr(f$detalle, "paginas"))))),
        tabla_simple(dd, numeros = names(dd)[-(1:2)], fija = "Distrito")),
      if (!is.na(u$preliminary_text)) htmltools::tagList(htmltools::h3(class = "seccion", "Daños en evaluación, según el último reporte"), htmltools::p(u$preliminary_text)),
      if (nrow(f$avisos) > 0) htmltools::tags$details(htmltools::tags$summary(paste0("Cifras por verificar en estos reportes (", nrow(f$avisos), ")")),
        tabla_simple(data.frame(Fuente = I(lapply(seq_len(nrow(f$avisos)), function(k) { a <- f$avisos[k, ]
            enlace(paste0("Rep. ", a$report_number, ", p. ", a$page), url_pdf(r$file_path[r$document_id == a$document_id], a$page)) })),
          Dato = oracion(f$avisos$indicator), Cifra = f$avisos$raw_value, Motivo = f$avisos$note), numeros = "Cifra", fija = "Fuente")),
      if (nrow(ay) > 0) htmltools::tags$details(htmltools::tags$summary(paste0("Ayuda entregada y albergues (", nrow(ay), " registros del último reporte)")),
        tabla_simple(data.frame(Concepto = ifelse(ay$kind == "albergue", paste0("Albergue ", ay$place, ": ", ay$item), oracion(ay$item)),
          Cantidad = paste(numero(ay$value, !is.na(ay$note)), ifelse(is.na(ay$unit), "", ay$unit)), `Entregado por` = vacio(ay$given_by),
          Fuente = I(lapply(ay$page, function(p) enlace(paste("p.", p), url_pdf(u$file_path, p)))), check.names = FALSE), numeros = "Cantidad")))
  })
  output$acciones <- DT::renderDT({
    f <- ficha(); a <- f$acciones
    if (input$tema != "") a <- a[!is.na(a$topics) & grepl(input$tema, a$topics, fixed = TRUE), ]
    d <- data.frame(Fecha = a$start_date, Entidad = a$entity, `Acción` = a$action, Origen = ifelse(a$kind == "tabla", "Tabla", "Texto"),
      PDF = if (nrow(a) > 0) vapply(a$page, function(p) as.character(enlace(paste("p.", p), url_pdf(f$ultimo$file_path, p))), "") else character(), check.names = FALSE)
    tabla_interactiva(d, fechas = "Fecha", html = "PDF", ancha = "Acción", filas = 10, orden = list(list(0, "desc")))
  })

  # --- Revisión de asociaciones -------------------------------------------------
  dudosos <- shiny::reactive({ al_dia(); reportes_vigentes(con, "m.department = ? AND r.needs_review = 1", input$departamento) })
  output$titulo_revisar <- shiny::renderText(paste0("Por revisar (", nrow(dudosos()), ")"))
  revisables <- shiny::reactive({
    r <- if (isTRUE(input$ver_todos)) { al_dia(); reportes_vigentes(con, "m.department = ?", input$departamento) } else dudosos()
    r[rev(seq_len(nrow(r))), ]
  })
  output$pendientes <- DT::renderDT({
    r <- revisables()
    tabla_interactiva(data.frame(Reporte = numero_reporte(r), Fecha = substr(r$issued_at, 1, 10), `Emergencia asignada` = nombre_emergencia(r),
      Motivo = r$review_note, check.names = FALSE), fechas = "Fecha", elegir = TRUE, filas = 10)
  })
  en_revision <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$pendientes_rows_selected, en_revision(revisables()$report_id[input$pendientes_rows_selected]), ignoreNULL = FALSE)
  shiny::observeEvent(input$departamento, en_revision(NULL), ignoreInit = TRUE)

  tabla_serie <- function(id, actual = NULL) {
    s <- reportes_vigentes(con, "m.id = ?", id)
    tabla_simple(data.frame(Reporte = numero_reporte(s), Fecha = paste(fecha_pe(s$issued_at), substr(s$issued_at, 12, 16)), `Título del PDF` = s$title,
      PDF = I(lapply(s$file_path, function(p) enlace("Abrir", url_pdf(p)))), check.names = FALSE), resaltar = which(s$report_id %in% actual))
  }
  output$revision <- shiny::renderUI({
    shiny::req(en_revision())
    r <- reportes_vigentes(con, "r.id = ?", en_revision()); shiny::req(nrow(r) == 1)
    m <- emergencias_disponibles(con, r$department); n_actual <- m$n[m$id == r$emergency_id]; m <- m[m$id != r$emergency_id, ]
    # Primero las del mismo lugar y evento, que son las candidatas habituales.
    parecido <- (lugar_compacto(m$place_name) == lugar_compacto(r$place_name)) * 2 + (m$event_type == r$event_type)
    m <- m[order(-parecido), ]
    opciones <- stats::setNames(m$id, paste0(nombre_emergencia(m), " · ", m$n, ifelse(m$n == 1, " reporte", " reportes"), ", ", fecha_pe(m$desde), " a ", fecha_pe(m$hasta)))
    htmltools::tagList(
      htmltools::h3(id = ns("titulo_revision"), class = "seccion", paste0("Reporte ", numero_reporte(r), " del ", fecha_pe(r$issued_at))),
      if (!is.na(r$review_note)) htmltools::p(htmltools::strong("Motivo de la duda: "), r$review_note),
      htmltools::p("Emergencia asignada: ", htmltools::strong(nombre_emergencia(r), .noWS = "after"), ". Estos son todos sus reportes; el que revisa está resaltado."),
      tabla_serie(r$emergency_id, r$report_id),
      shiny::radioButtons(ns("decision"), "¿A qué emergencia pertenece?", width = "100%",
        choices = c("A la asignada: es correcta" = "confirmar", "A otra emergencia ya registrada" = "mover", if (n_actual > 1) c("A una emergencia nueva" = "separar"))),
      shiny::conditionalPanel("input.decision == 'mover'", ns = ns,
        shiny::selectizeInput(ns("destino"), "Emergencia de destino", c("Elija una emergencia" = "", opciones), width = "100%"), shiny::uiOutput(ns("serie_destino"))),
      shiny::textInput(ns("comentario"), "Comentario (opcional)", width = "100%"),
      shiny::actionButton(ns("guardar"), "Guardar decisión", class = "btn-primary"),
      htmltools::tags$script(htmltools::HTML(sprintf("setTimeout(function() { document.getElementById('%s').scrollIntoView({block: 'start'}); }, 150);", ns("titulo_revision")))))
  })
  output$serie_destino <- shiny::renderUI({ shiny::req(input$destino); tabla_serie(as.integer(input$destino)) })
  if (editable) shiny::observeEvent(input$guardar, {
    shiny::req(en_revision())
    tryCatch({
      decidir_asociacion(con, en_revision(), input$decision, input$destino, input$comentario)
      en_revision(NULL); cambios(cambios() + 1); avisar("Decisión guardada. Las cifras ya la tienen en cuenta.")
    }, error = function(e) avisar(conditionMessage(e), "error"))
  })
  output$historial <- shiny::renderUI({
    al_dia(); h <- historial_decisiones(con, input$departamento)
    if (nrow(h) == 0) return(NULL)
    hecho <- c(confirmar = "Confirmado en", mover = "Movido a", separar = "Separado como")
    htmltools::tagList(htmltools::h3(class = "seccion", "Correcciones hechas"),
      tabla_simple(data.frame(Fecha = paste(fecha_pe(h$decided_at), substr(h$decided_at, 12, 16)), Reporte = paste("N.°", h$report_number),
        `Decisión` = paste(hecho[h$decision], nombre_emergencia(h)), Comentario = vacio(h$comment),
        ` ` = I(lapply(seq_len(nrow(h)), function(k) if (h$se_puede_deshacer[k] == 1) htmltools::tags$button(type = "button", class = "btn btn-sm btn-outline-primary",
          onclick = sprintf("Shiny.setInputValue('%s', %d, {priority: 'event'})", ns("deshacer"), h$id[k]), "Deshacer"))), check.names = FALSE)))
  })
  if (editable) shiny::observeEvent(input$deshacer, tryCatch({
    deshacer_decision(con, as.integer(input$deshacer)); cambios(cambios() + 1); avisar("Corrección deshecha.")
  }, error = function(e) avisar(conditionMessage(e), "error")))

  # --- Informe Word, en segundo plano --------------------------------------------
  tarea_word <- shiny::reactiveVal(NULL); informe <- shiny::reactiveVal(NULL); error_word <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$word, {
    shiny::req(is.null(tarea_word())); datos(); p <- periodo()
    informe(NULL); error_word(NULL)
    tarea_word(lanzar_script(raiz, "generar_consolidado.R", c(input$departamento, format(p[1]), format(p[2]), if (!editable) tempdir())))
    shiny::updateActionButton(session, "word", disabled = TRUE)
  })
  shiny::observe({
    t <- shiny::req(tarea_word())
    if (t$proceso$is_alive()) { shiny::invalidateLater(1000); return() }
    s <- leer_salida(t); archivo <- sub("^Informe creado: *(.*?) *$", "\\1", grep("^Informe creado:", s, value = TRUE))
    if (length(archivo) == 1 && file.exists(archivo)) informe(archivo) else error_word(paste(utils::tail(s, 3), collapse = " "))
    tarea_word(NULL); shiny::updateActionButton(session, "word", disabled = FALSE)
  })
  output$estado_word <- shiny::renderUI({
    if (!is.null(tarea_word())) return(htmltools::p(class = "nota", role = "status", "Preparando el informe. Tarda cerca de medio minuto; puede seguir usando la pantalla."))
    if (!is.null(error_word())) return(htmltools::p(class = "text-danger", "No se pudo crear el informe: ", error_word()))
    if (is.null(informe())) return(NULL)
    htmltools::div(botones_descarga(ns, "informe"),
      htmltools::p(class = "nota", style = "overflow-wrap:anywhere", paste0(basename(informe()), if (editable) ". El Word también queda en outputs/indeci. Revise el anexo antes de difundirlo.")))
  })
  descargas(output, session, "informe", function() basename(informe()), function(file) file.copy(informe(), file, overwrite = TRUE))

  # --- Recopilación, en segundo plano --------------------------------------------
  tarea_datos <- shiny::reactiveVal(NULL); aviso_datos <- shiny::reactiveVal(NULL)
  if (editable) shiny::observeEvent(input$actualizar, {
    shiny::req(is.null(tarea_datos())); aviso_datos(NULL)
    tarea_datos(lanzar_script(raiz, "run_indeci.R")); shiny::updateActionButton(session, "actualizar", disabled = TRUE)
  })
  shiny::observe({
    t <- shiny::req(tarea_datos())
    if (t$proceso$is_alive()) { shiny::invalidateLater(1500); return() }
    codigo <- t$proceso$get_exit_status()
    aviso_datos(if (any(grepl("Ya hay una recopilaci", leer_salida(t)))) "Ya había otra búsqueda en curso. Espere a que termine."
                else if (!identical(codigo, 0L)) "La búsqueda no pudo completarse. Compruebe la conexión a internet y vuelva a intentarlo; el detalle está en la carpeta logs.")
    tarea_datos(NULL); cambios(cambios() + 1); shiny::updateActionButton(session, "actualizar", disabled = FALSE)
  })
  output$estado_datos <- shiny::renderUI({
    al_dia()
    if (!is.null(tarea_datos())) return(htmltools::p(class = "nota", role = "status", "Buscando en INDECI..."))
    u <- DBI::dbGetQuery(con, "SELECT * FROM execution_logs WHERE process = 'indeci' AND status <> 'en_curso' ORDER BY id DESC LIMIT 1")
    p <- DBI::dbGetQuery(con, "SELECT * FROM execution_logs WHERE process = 'pagina' AND status <> 'en_curso' ORDER BY id DESC LIMIT 1")
    htmltools::tagList(if (!is.null(aviso_datos())) htmltools::p(class = "text-danger", aviso_datos()),
      if (nrow(u) == 1) htmltools::p(class = "nota", paste0("Última búsqueda: ", fecha_pe(u$finished_at), " a las ", substr(u$finished_at, 12, 16), ". "),
        if (u$status == "fallido") "No se completó." else paste0("Reportes nuevos: ", u$new_reports, ". Errores: ", u$errors, ".")),
      if (editable && nrow(p) == 1) { if (p$status == "fallido") htmltools::p(class = "text-danger", paste0("La página pública no se actualizó: ", p$message)) else htmltools::p(class = "nota", paste0("Página pública al día: ", hora_pe(p$finished_at), ".")) })
  })
})
