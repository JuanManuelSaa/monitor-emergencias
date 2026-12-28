# Interfaz del módulo NOTICIAS. Solo muestra datos y recoge decisiones: la recopilación
# está en news_registry.R y las reglas en news_classify.R.

RELEVANCIAS <- c("Todas" = "", "Solo las que nombran el tema" = "directa", "Solo efectos asociados" = "asociada")
FRECUENCIAS <- c("Diaria" = "diaria", "Cada dos días" = "dos_dias", "Semanal" = "semanal")
ESTADOS_TEMA <- c("Activo" = "activo", "Estabilizado (sin novedades)" = "estabilizado", "Pausado" = "pausado", "Cerrado" = "cerrado")
TIPOS_FUENTE <- c("Medio nacional" = "medio nacional", "Medio regional" = "medio regional", "Medio internacional" = "medio internacional", "Institución" = "institucion", "Especializado" = "especializado")
MECANISMOS <- c(rss = "RSS", `gob.pe` = "Página de noticias (gob.pe)", noaa = "Página de la NOAA", bing = "Buscador")
oracion_tipo <- function(x) { x <- sub("institucion", "institución", x); paste0(toupper(substr(x, 1, 1)), substring(x, 2)) }
hora_pe <- function(x) paste0(fecha_pe(x), ifelse(nchar(x) > 10, paste0(", ", substr(x, 12, 16)), ""))

noticias_ui <- function(id) {
  ns <- shiny::NS(id); hoy <- as.Date(substr(ahora_lima(), 1, 10)); editable <- !solo_lectura()
  bslib::page_sidebar(fillable = FALSE,
    sidebar = bslib::sidebar(width = 275, open = list(desktop = "open", mobile = "always-above"),
      shiny::selectInput(ns("tema"), "Tema", NULL, selectize = FALSE),
      if (editable) shiny::actionButton(ns("buscar"), "Buscar noticias ahora", class = "btn-primary"),
      shiny::uiOutput(ns("estado")),
      htmltools::hr(style = "margin:.25rem 0"),
      # Los filtros no intervienen en el resumen del día.
      shiny::conditionalPanel("input.pestana == 'noticias' || input.pestana == 'tabla'", ns = ns,
      shiny::checkboxInput(ns("solo_nuevas"), "Solo las nuevas de la última búsqueda", FALSE),
      shiny::dateRangeInput(ns("periodo"), "Fecha de publicación", start = hoy - 6, end = hoy, format = "dd/mm/yyyy", language = "es", separator = "a", weekstart = 1),
      shiny::selectInput(ns("categoria"), "Categoría", c("Todas" = ""), selectize = FALSE),
      shiny::selectInput(ns("relevancia"), "Relación con el tema", RELEVANCIAS, selectize = FALSE),
      shiny::selectInput(ns("ambito"), "Ámbito", c("Perú y pronóstico global" = "peru", "Otros países" = "internacional", "Todos" = ""), selectize = FALSE),
      shiny::selectInput(ns("fuente"), "Fuente", c("Todas" = ""), selectize = FALSE))),
    do.call(bslib::navset_tab, Filter(Negate(is.null), list(id = ns("pestana"),
      bslib::nav_panel("Resumen del día", value = "resumen", htmltools::br(), shiny::selectInput(ns("dia"), "Día", NULL, selectize = FALSE), shiny::uiOutput(ns("resumen"))),
      bslib::nav_panel("Noticias", value = "noticias", htmltools::br(), shiny::uiOutput(ns("encabezado")), shiny::uiOutput(ns("lista"))),
      bslib::nav_panel("Tabla", value = "tabla", htmltools::br(), DT::DTOutput(ns("tabla"))),
      if (editable) bslib::nav_panel(shiny::textOutput(ns("titulo_fuentes"), inline = TRUE), value = "fuentes", htmltools::br(), shiny::uiOutput(ns("fuentes")),
        htmltools::h3(class = "seccion", "Agregar una fuente habitual"),
        htmltools::p(class = "nota", "Se necesita la dirección de su RSS (suele terminar en /feed/ o /rss) o la página de noticias de una institución en gob.pe. El programa comprueba que funcione antes de guardarla."),
        bslib::layout_columns(col_widths = c(4, 3, 5), shiny::textInput(ns("f_nombre"), "Nombre", width = "100%"), shiny::selectInput(ns("f_tipo"), "Tipo", TIPOS_FUENTE, selectize = FALSE, width = "100%"),
          shiny::textInput(ns("f_url"), "Dirección", placeholder = "https://", width = "100%")),
        shiny::actionButton(ns("f_agregar"), "Comprobar y agregar", class = "btn-outline-primary")),
      if (editable) bslib::nav_panel("Ajustes del tema", value = "ajustes", htmltools::br(), shiny::uiOutput(ns("ajustes")), shiny::uiOutput(ns("descartadas")))))))
}

noticias_server <- function(id, raiz) shiny::moduleServer(id, function(input, output, session) {
  ns <- session$ns
  editable <- !solo_lectura(); con <- conectar(raiz)
  session$onSessionEnded(function() DBI::dbDisconnect(con))
  if (editable) preparar_noticias(con)
  cambios <- shiny::reactiveVal(0)
  externo <- shiny::reactivePoll(5000, session, function() DBI::dbGetQuery(con, "PRAGMA data_version")[[1]], function() Sys.time())
  al_dia <- function() { cambios(); externo() }
  avisar <- function(texto, tipo = "message") shiny::showNotification(texto, type = tipo, duration = 6)
  intentar <- function(expr, hecho) tryCatch({ force(expr); cambios(cambios() + 1); avisar(hecho) }, error = function(e) avisar(conditionMessage(e), "error"))
  boton <- function(entrada, valor, texto, clase = "btn-outline-primary") htmltools::tags$button(type = "button", class = paste("btn btn-sm", clase),
    onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns(entrada), valor), texto)

  temas <- DBI::dbGetQuery(con, "SELECT id, name FROM news_topics ORDER BY id")
  shiny::updateSelectInput(session, "tema", choices = stats::setNames(temas$id, temas$name))
  tema <- shiny::reactive(as.integer(shiny::req(input$tema)))
  datos_tema <- shiny::reactive({ al_dia(); consulta(con, "SELECT * FROM news_topics WHERE id = ?", tema()) })
  todas <- shiny::reactive({ al_dia(); noticias_tema(con, tema()) })
  ultimo <- shiny::reactive({ al_dia(); consulta(con, "SELECT * FROM news_runs WHERE topic_id = ? AND status <> 'en_curso' ORDER BY id DESC LIMIT 1", tema()) })
  ciclo_ok <- shiny::reactive({ al_dia(); consulta(con, "SELECT MAX(id) AS id FROM news_runs WHERE topic_id = ? AND status IN ('correcto','con_errores')", tema())$id })

  # --- Resumen del día --------------------------------------------------------------
  peruanas <- shiny::reactive({ d <- todas(); d[d$area == "peru" | d$access_method == "noaa", ] })
  shiny::observe({
    n <- rev(utils::tail(table(substr(peruanas()$fecha, 1, 10)), 60)); actual <- shiny::isolate(input$dia)
    dias <- if (length(n) == 0) character() else stats::setNames(names(n), paste0(fecha_pe(names(n)), " (", n, ")"))
    shiny::updateSelectInput(session, "dia", choices = dias, selected = if (length(dias) == 0) character() else if (isTRUE(actual %in% dias) && actual != ultimo_dia()) actual else dias[[1]])
    if (length(dias) > 0) ultimo_dia(dias[[1]])
  })
  ultimo_dia <- shiny::reactiveVal("")                    # si se miraba el más reciente, se pasa al nuevo
  resumen <- shiny::reactive({ r <- resumen_dia(peruanas(), shiny::req(input$dia)); shiny::req(!is.null(r)); r })
  consultado <- function() c(ultimo()$finished_at, NA)[1]
  descargas(output, session, "resumen",
    function() paste0("Resumen_", gsub(" ", "_", stringr::str_to_title(normalizar_texto(datos_tema()$name))), "_", input$dia, ".docx"),
    function(file) generar_resumen_word(resumen(), datos_tema()$name, file, consultado()))
  output$resumen <- shiny::renderUI({
    if (nrow(peruanas()) == 0) return(htmltools::p("Todavía no hay noticias. Pulse «Buscar noticias ahora»."))
    r <- resumen(); x <- textos_resumen(r, consultado())
    varios <- Filter(function(p) p$medios > 1, r$puntos); uno <- Filter(function(p) p$medios == 1, r$puntos)
    cuenta <- function(n, uno, muchos) paste(n, if (n == 1) uno else muchos)
    punto <- function(p) { g <- p$publicaciones; v <- g[!duplicated(g$medio), ]; repetidas <- nrow(g) - nrow(v)
      htmltools::tags$li(htmltools::strong(p$titulo), if (!is.na(p$frase)) htmltools::div(p$frase),
        htmltools::div(class = "nota", if (nrow(v) > 1) paste0(nrow(v), " medios: "), lapply(seq_len(nrow(v)), function(j) htmltools::tagList(if (j > 1) ", ", enlace(v$source[j], v$url[j]))),
          if (repetidas > 0) paste0(" (y ", cuenta(repetidas, "publicación más", "publicaciones más"), " de los mismos medios)")),
        if (nrow(g) > 1) htmltools::tags$details(style = "margin:.15rem 0", htmltools::tags$summary(class = "nota", paste0("Comparar los ", nrow(g), " títulos")),
          htmltools::tags$ul(lapply(seq_len(nrow(g)), function(j) htmltools::tags$li(enlace(g$title[j], g$url[j]), htmltools::span(class = "nota", paste0(" ", g$source[j]))))))) }
    htmltools::div(class = "resumen",
      htmltools::p(x$alcance), botones_descarga(ns, "resumen"),
      if (length(varios) > 0) htmltools::tagList(htmltools::h3(class = "seccion", "Lo que cuentan varios medios"), htmltools::tags$ol(lapply(varios, punto))),
      if (length(uno) > 0) htmltools::tagList(htmltools::h3(class = "seccion", if (length(varios) > 0) "Además, en un solo medio" else "Cada hecho lo cuenta un solo medio"), htmltools::tags$ol(start = length(varios) + 1, lapply(uno, punto))),
      htmltools::p(x$cierre),
      if (nrow(r$resto) > 0) htmltools::tags$details(htmltools::tags$summary(paste0("Ver las publicaciones que no entraron (", nrow(r$resto), ")")),
        htmltools::tags$ul(lapply(seq_len(nrow(r$resto)), function(i) htmltools::tags$li(enlace(r$resto$title[i], r$resto$url[i]), htmltools::span(class = "nota", paste0(" ", r$resto$source[i])))))),
      htmltools::p(class = "nota", x$nota))
  })

  # --- Filtros ------------------------------------------------------------------
  # Todos salvo categoría y fuente, cuyas listas muestran cuántas noticias hay.
  base <- shiny::reactive({
    d <- todas(); f <- input$periodo
    if (isTRUE(input$solo_nuevas)) d <- d[d$run_id %in% ciclo_ok(), ]
    else {
      shiny::validate(shiny::need(length(f) == 2 && !anyNA(f), "Elija la fecha inicial y la final."), shiny::need(length(f) == 2 && !anyNA(f) && f[1] <= f[2], "La fecha inicial debe ser anterior a la final."))
      dia <- substr(d$fecha, 1, 10); d <- d[dia >= format(f[1]) & dia <= format(f[2]), ]
    }
    if (nzchar(input$relevancia)) d <- d[d$relevance == input$relevancia, ]
    if (nzchar(input$ambito)) d <- d[d$area == input$ambito | (input$ambito == "peru" & d$access_method == "noaa"), ]
    d
  })
  shiny::observe({
    d <- base(); elegida <- shiny::isolate(input$categoria); medio <- shiny::isolate(input$fuente)
    n <- sort(table(unlist(strsplit(d$categories, "|", fixed = TRUE))), decreasing = TRUE); m <- sort(table(d$source), decreasing = TRUE)
    opciones <- function(x, actual) { v <- union(names(x), actual[nzchar(actual)]); if (length(v) == 0) return(c("Todas" = "")); k <- ifelse(is.na(x[v]), 0, x[v]); c("Todas" = "", stats::setNames(v, paste0(v, " (", k, ")"))) }
    shiny::updateSelectInput(session, "categoria", choices = opciones(n, elegida), selected = elegida)
    shiny::updateSelectInput(session, "fuente", choices = opciones(m, medio), selected = medio)
  })
  filtradas <- shiny::reactive({
    d <- base()
    if (nzchar(input$categoria)) d <- d[vapply(strsplit(d$categories, "|", fixed = TRUE), function(x) input$categoria %in% x, NA), ]
    if (nzchar(input$fuente)) d <- d[d$source == input$fuente, ]
    d
  })
  historias <- shiny::reactive(agrupar_historias(filtradas()))

  # --- Lista por día --------------------------------------------------------------
  POR_PAGINA <- 40; limite <- shiny::reactiveVal(POR_PAGINA)
  shiny::observeEvent(input$mas, limite(limite() + POR_PAGINA))
  shiny::observeEvent(list(input$tema, input$periodo, input$categoria, input$relevancia, input$ambito, input$fuente, input$solo_nuevas), limite(POR_PAGINA))
  output$encabezado <- shiny::renderUI({
    d <- filtradas(); h <- historias()
    if (nrow(d) == 0) return(htmltools::p(if (nrow(todas()) == 0) "Todavía no hay noticias. Pulse «Buscar noticias ahora»." else if (isTRUE(input$solo_nuevas)) "La última búsqueda no trajo noticias nuevas con estos filtros." else "Ninguna noticia coincide con los filtros."))
    htmltools::tagList(
      htmltools::p(htmltools::strong(paste(length(h), if (length(h) == 1) "noticia" else "noticias")), paste0("en ", nrow(d), if (nrow(d) == 1) " publicación" else " publicaciones", " de ", length(unique(d$source)), " fuentes.")),
      htmltools::p(class = "nota", "Clasificadas con palabras clave, sin interpretar el contenido: puede haber errores. Las de título parecido se agrupan; pueden repetir un mismo comunicado, así que no son confirmaciones independientes."))
  })
  output$lista <- shiny::renderUI({
    h <- historias(); if (length(h) == 0) return(NULL)
    total <- length(h); h <- utils::head(h, limite()); dia <- vapply(h, function(x) substr(x$fecha[1], 1, 10), ""); nuevo <- ciclo_ok()
    primera <- length(unique(todas()$run_id)) <= 1             # en la primera búsqueda todo sería "nuevo"
    htmltools::tagList(lapply(seq_along(h), function(k) {
      x <- h[[k]]; n <- x[1, ]; otras <- x[-1, ]
      cat <- strsplit(n$categories, "|", fixed = TRUE)[[1]]
      htmltools::tagList(
        if (k == 1 || dia[k] != dia[k - 1]) htmltools::h2(class = "dia", fecha_pe(dia[k])),
        htmltools::tags$article(class = "noticia",
          htmltools::h3(enlace(n$title, n$url), if (!primera && n$run_id %in% nuevo) htmltools::span(class = "marca", "Nueva")),
          htmltools::p(class = "nota", htmltools::strong(n$source), paste0(" · ", if (is.na(n$published_at)) "sin fecha de publicación; consultada el " else "", hora_pe(n$fecha), if (!is.na(n$author)) paste0(" · ", n$author)),
            if (n$source_status == "pendiente") htmltools::span(class = "marca", "Fuente por revisar")),
          if (!is.na(n$excerpt)) htmltools::p(class = "extracto", n$excerpt),
          htmltools::p(class = "nota", paste(cat, collapse = " · "), if (n$relevance == "asociada") " · Efecto asociado: no nombra el tema"),
          if (nrow(otras) > 0) htmltools::p(class = "nota", "También en: ", lapply(seq_len(nrow(otras)), function(j) htmltools::tagList(if (j > 1) ", ", enlace(otras$source[j], otras$url[j])))),
          if (editable) boton("descartar", paste(x$id, collapse = ","), "No corresponde al tema", "btn-link p-0")))
    }), if (total > length(h)) shiny::actionButton(ns("mas"), paste0("Mostrar más (quedan ", total - length(h), ")"), class = "btn-outline-primary"))
  })
  if (editable) shiny::observeEvent(input$descartar, intentar(for (i in as.integer(strsplit(input$descartar, ",")[[1]])) descartar_noticia(con, tema(), i),
    "Noticia descartada. Puede recuperarla en «Ajustes del tema»."))
  output$tabla <- DT::renderDT({
    d <- filtradas()
    tabla_interactiva(data.frame(Fecha = substr(d$fecha, 1, 10), `Título` = vapply(seq_len(nrow(d)), function(i) as.character(enlace(d$title[i], d$url[i])), ""), Fuente = d$source,
      `Categorías` = gsub("|", ", ", d$categories, fixed = TRUE), `Relación` = ifelse(d$relevance == "directa", "Nombra el tema", "Efecto asociado"), `Palabras encontradas` = d$matched_terms,
      check.names = FALSE), fechas = "Fecha", html = "Título", ancha = "Título", filas = 25, orden = list(list(0, "desc")))
  })

  # --- Fuentes --------------------------------------------------------------------
  fuentes <- shiny::reactive({ al_dia(); fuentes_tema(con, tema()) })
  output$titulo_fuentes <- shiny::renderText({ n <- sum(fuentes()$status == "pendiente"); paste0("Fuentes", if (n > 0) paste0(" (", n, " por revisar)")) })
  output$fuentes <- shiny::renderUI({
    f <- fuentes(); p <- f[f$status == "pendiente", ]; h <- f[f$status == "habilitada", ]; x <- f[f$status == "excluida", ]
    botones <- function(d, ...) I(lapply(seq_len(nrow(d)), function(i) htmltools::div(style = "white-space:nowrap", lapply(list(...), function(b) boton("fuente_estado", paste0(d$id[i], ":", b[[2]]), b[[1]])))))
    htmltools::tagList(
      if (nrow(p) > 0) htmltools::tagList(htmltools::h3(class = "seccion", "Fuentes nuevas por revisar"),
        htmltools::p("Las encontró el buscador. Sus noticias ya se muestran, con aviso. Si excluye una, desaparecen."),
        tabla_simple(data.frame(`Fuente y última noticia` = I(lapply(seq_len(nrow(p)), function(i) htmltools::tagList(htmltools::strong(p$name[i]), htmltools::span(class = "nota", paste0(" ", p$domain[i])),
            if (!is.na(p$ejemplo[i])) htmltools::div(enlace(p$ejemplo[i], p$ejemplo_url[i]))))),
          ` ` = botones(p, list("Aceptar", "habilitada"), list("Excluir", "excluida")), check.names = FALSE))),
      htmltools::h3(class = "seccion", "Fuentes aceptadas"),
      htmltools::p(class = "nota", "Las habituales se consultan en cada búsqueda. Las adicionales solo aparecen cuando el buscador (Bing Noticias) encuentra algo suyo; para consultarlas siempre, agréguelas abajo con su RSS."),
      if (nrow(h) == 0) htmltools::p("Ninguna.") else tabla_simple(data.frame(Fuente = I(lapply(seq_len(nrow(h)), function(i) if (is.na(h$url[i])) h$name[i] else enlace(h$name[i], h$url[i]))), Tipo = oracion_tipo(h$kind), Origen = oracion_tipo(h$origin),
        Acceso = ifelse(is.na(h$method), "Buscador", MECANISMOS[h$method]), `Última consulta` = ifelse(!is.na(h$error), "No respondió", ifelse(is.na(h$items), "—", paste(h$items, "publicaciones"))),
        `Del tema` = numero(h$guardadas), ` ` = botones(h, list("Excluir", "excluida")), check.names = FALSE), numeros = "Del tema"),
      if (nrow(x) > 0) htmltools::tags$details(htmltools::tags$summary(paste0("Fuentes excluidas (", nrow(x), ")")),
        tabla_simple(data.frame(Fuente = x$name, Sitio = x$domain, ` ` = botones(x, list("Volver a aceptar", "habilitada")), check.names = FALSE))))
  })
  if (editable) shiny::observeEvent(input$fuente_estado, { v <- strsplit(input$fuente_estado, ":", fixed = TRUE)[[1]]
    intentar(estado_fuente(con, tema(), as.integer(v[1]), v[2]), if (v[2] == "excluida") "Fuente excluida." else "Fuente aceptada.") })
  if (editable) shiny::observeEvent(input$f_agregar, intentar({ agregar_fuente(con, tema(), input$f_nombre, input$f_tipo, input$f_url)
    shiny::updateTextInput(session, "f_nombre", value = ""); shiny::updateTextInput(session, "f_url", value = "") }, "Fuente agregada. Se consultará en la próxima búsqueda."))

  # --- Ajustes --------------------------------------------------------------------
  output$ajustes <- shiny::renderUI({
    t <- datos_tema(); w <- consulta(con, "SELECT kind, term FROM news_topic_terms WHERE topic_id = ? ORDER BY id", tema())
    area <- function(k, rotulo, filas) shiny::textAreaInput(ns(paste0("w_", k)), rotulo, paste(w$term[w$kind == k], collapse = "\n"), rows = filas, width = "100%")
    htmltools::tagList(
      bslib::layout_columns(col_widths = c(6, 6), shiny::selectInput(ns("a_estado"), "Seguimiento", ESTADOS_TEMA, t$status, selectize = FALSE, width = "100%"),
        shiny::selectInput(ns("a_frecuencia"), "Frecuencia", FRECUENCIAS, t$frequency, selectize = FALSE, width = "100%")),
      htmltools::p(class = "nota", paste0("La búsqueda automática se hace a las 00:00, 12:00 y 22:00 de los días que tocan según la frecuencia, con la computadora encendida y la sesión iniciada. El botón busca en cualquier momento. Se guardan noticias publicadas desde el ", fecha_pe(t$start_date), ".")),
      htmltools::h3(class = "seccion", "Palabras del tema"),
      htmltools::p(class = "nota", "Una por línea. El asterisco final admite cualquier terminación (sequia* encuentra «sequía» y «sequías»). El signo = al inicio exige mayúsculas y tildes iguales. Las tildes no importan en las demás."),
      bslib::layout_columns(col_widths = c(6, 6), area("directo", "Nombran el tema", 10), area("asociado", "Efectos asociados (solo si es en el Perú)", 10),
        area("excluir", "Frases que se ignoran", 8), area("busqueda", "Búsquedas en Bing Noticias", 8)),
      shiny::actionButton(ns("a_guardar"), "Guardar ajustes", class = "btn-primary"))
  })
  if (editable) shiny::observeEvent(input$a_guardar, intentar({
    lineas <- function(k) { x <- trimws(strsplit(input[[paste0("w_", k)]], "\n", fixed = TRUE)[[1]]); x[nzchar(x)] }
    if (length(lineas("directo")) == 0) stop("Escriba al menos una palabra o frase que nombre el tema.")
    transaccion(con, {
      DBI::dbExecute(con, "UPDATE news_topics SET status = ?, frequency = ? WHERE id = ?", params = list(input$a_estado, input$a_frecuencia, tema()))
      for (k in c("directo", "asociado", "excluir", "busqueda")) guardar_terminos(con, tema(), k, lineas(k))
    })
    reclasificar_tema(con, tema())
  }, "Ajustes guardados y noticias reclasificadas."))
  output$descartadas <- shiny::renderUI({
    al_dia(); d <- noticias_tema(con, tema(), descartadas = TRUE)
    if (nrow(d) == 0) return(NULL)
    htmltools::tags$details(htmltools::tags$summary(paste0("Noticias que usted descartó (", nrow(d), ")")),
      tabla_simple(data.frame(Fecha = fecha_pe(d$fecha), Noticia = I(lapply(seq_len(nrow(d)), function(i) enlace(d$title[i], d$url[i]))), Fuente = d$source,
        ` ` = I(lapply(d$id, function(i) boton("recuperar", i, "Recuperar"))), check.names = FALSE), fija = "Fecha"))
  })
  if (editable) shiny::observeEvent(input$recuperar, intentar(descartar_noticia(con, tema(), as.integer(input$recuperar), FALSE), "Noticia recuperada."))

  # --- Búsqueda, en segundo plano ---------------------------------------------------
  tarea <- shiny::reactiveVal(NULL); aviso <- shiny::reactiveVal(NULL)
  if (editable) shiny::observeEvent(input$buscar, {
    shiny::req(is.null(tarea())); aviso(NULL)
    tarea(lanzar_script(raiz, "run_noticias.R", as.character(tema()))); shiny::updateActionButton(session, "buscar", disabled = TRUE)
  })
  shiny::observe({
    t <- shiny::req(tarea())
    if (t$proceso$is_alive()) { shiny::invalidateLater(1500); return() }
    aviso(if (any(grepl("Ya hay una b", leer_salida(t)))) "Ya había otra búsqueda en curso. Espere a que termine."
          else if (!identical(t$proceso$get_exit_status(), 0L)) "La búsqueda no pudo completarse. Compruebe la conexión a internet; el detalle está en la carpeta logs.")
    tarea(NULL); shiny::isolate(cambios(cambios() + 1)); shiny::updateActionButton(session, "buscar", disabled = FALSE)
  })
  output$estado <- shiny::renderUI({
    if (!is.null(tarea())) return(htmltools::p(class = "nota", role = "status", "Consultando las fuentes. Tarda cerca de un minuto; puede seguir usando la pantalla."))
    u <- ultimo()
    htmltools::tagList(if (!is.null(aviso())) htmltools::p(class = "text-danger", aviso()),
      if (nrow(u) == 1) htmltools::p(class = "nota", paste0("Última búsqueda: ", hora_pe(u$finished_at), ". "),
        if (u$status == "fallido") "No se completó." else paste0("Publicaciones revisadas: ", numero(u$reviewed), ". Nuevas sobre el tema: ", numero(u$new_items), ".", if (!is.na(u$message)) paste0(" ", u$message, "."))),
      if (datos_tema()$status != "activo") htmltools::p(class = "nota", paste0("Seguimiento: ", tolower(names(ESTADOS_TEMA)[ESTADOS_TEMA == datos_tema()$status]), ".")))
  })
})