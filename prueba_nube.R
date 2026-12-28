# Prueba: ¿puede un servidor de GitHub consultar INDECI y las noticias y crear la página?
# Usa los programas reales con pocos datos y una base temporal. No publica la página ni
# modifica la base del proyecto.
# Uso:  Rscript prueba_nube.R <carpeta de los programas> <carpeta de resultados> <indeci|noticias>

args <- commandArgs(trailingOnly = TRUE)
parte <- match.arg(args[3], c("indeci", "noticias"))     # independientes: se ejecutan a la vez
programas <- normalizePath(args[1], winslash = "/")
salida <- args[2]; dir.create(salida, showWarnings = FALSE, recursive = TRUE); salida <- normalizePath(salida, winslash = "/")
for (f in setdiff(list.files(programas, pattern = "\\.R$", full.names = TRUE), file.path(programas, "prueba_nube.R"))) source(f, encoding = "UTF-8")

MAX_POR_DEPARTAMENTO <- 2
desde <- format(as.Date(substr(ahora_lima(), 1, 10)) - 3)
DEPARTAMENTOS[] <- desde                                   # solo los últimos días
raiz <- file.path(tempdir(), "prueba"); dir.create(raiz)
con <- abrir_base(file.path(raiz, "database", "prueba.sqlite"))

informe <- character(); fallos <- 0L
anotar_prueba <- function(...) { informe <<- c(informe, paste0(...)); message(paste0(...)) }
paso <- function(nombre, codigo) {
  t0 <- Sys.time()
  r <- tryCatch({ force(codigo); "correcto" }, error = function(e) paste("FALLÓ:", conditionMessage(e)))
  if (r != "correcto") fallos <<- fallos + 1L
  anotar_prueba("- **", nombre, "**: ", r, " (", round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), " s)")
}
q <- function(sql) DBI::dbGetQuery(con, sql)

anotar_prueba("## Prueba en ", R.version$platform, ", ", ahora_lima(), " (hora de Perú)")

if (parte == "indeci") {
# Cada vía de INDECI por separado: saber cuál falla importa más que saber que falla.
listas <- list()
paso("INDECI, biblioteca de archivos", for (d in names(DEPARTAMENTOS)) listas[[paste(d, "biblioteca")]] <- listar_biblioteca(d, desde))
paso("INDECI, página de emergencias", for (d in names(DEPARTAMENTOS)) listas[[paste(d, "pagina")]] <- listar_pagina(d, desde))
for (n in names(listas)) anotar_prueba("  - ", n, ": ", sum(es_reporte_emergencia(listas[[n]]$source_url)), " reportes")

pocos <- function(departamento, desde) {
  x <- do.call(rbind, unname(listas[startsWith(names(listas), departamento)]))
  if (is.null(x)) stop("Sin lista de ", departamento)
  x <- x[es_reporte_emergencia(x$source_url) & !duplicated(x$source_url), ]
  utils::head(x[order(x$reference_date, x$source_url, decreasing = TRUE), ], MAX_POR_DEPARTAMENTO)
}
paso("INDECI, descarga de PDF", { n <- recopilar_indeci(con, raiz, listar = pocos, carpeta_logs = NULL)
  if (n[["error"]] > 0 || n[["reporte"]] == 0) stop(paste(names(n), n, sep = "=", collapse = ", ")) })
paso("Extracción de cifras", { procesar_pendientes(con, raiz, carpeta_logs = NULL)
  if (q("SELECT COUNT(*) FROM document_extractions WHERE damage_status = 'error'")[[1]] > 0) stop("hay documentos sin leer") })

} else {
paso("Noticias", { preparar_noticias(con); recopilar_noticias(con, 1L) })
fuentes <- q("SELECT label, items, relevant, COALESCE(error, '') AS error FROM news_run_sources ORDER BY rowid")
anotar_prueba("  - ", sum(fuentes$error == ""), " de ", nrow(fuentes), " consultas respondieron")
utils::write.csv(fuentes, file.path(salida, "fuentes.csv"), row.names = FALSE, fileEncoding = "UTF-8")
for (i in which(fuentes$error != "")) anotar_prueba("  - Sin respuesta: ", fuentes$label[i], " (", gsub("\\s+", " ", fuentes$error[i]), ")")
for (i in which(fuentes$error == "" & fuentes$items == 0)) anotar_prueba("  - Respondió sin publicaciones: ", fuentes$label[i])

}

paso("Creación de la página", { generar_pagina(con, file.path(salida, "pagina_de_prueba.html"))
  anotar_prueba("  - ", round(file.size(file.path(salida, "pagina_de_prueba.html")) / 1024), " KB") })

if (parte == "indeci") {
# Huella de lo leído en cada PDF, para comparar cifra por cifra con la computadora del usuario.
docs <- q("SELECT d.id, d.sha256, r.report_number AS reporte, x.damage_status AS lectura FROM documents d JOIN report_versions v ON v.document_id = d.id
  JOIN indeci_reports r ON r.id = v.report_id JOIN document_extractions x ON x.document_id = d.id ORDER BY d.sha256")
huella_de <- function(tabla, campos, id) {
  x <- DBI::dbGetQuery(con, sprintf("SELECT %s FROM %s WHERE document_id = ? ORDER BY id", campos, tabla), params = list(id))
  digest::digest(enc2utf8(paste(do.call(paste, c(unname(as.list(x)), sep = "|")), collapse = "\n")), algo = "sha256", serialize = FALSE)
}
docs$cifras <- vapply(docs$id, function(i) q(paste("SELECT COUNT(*) FROM damage_records WHERE document_id =", i))[[1]], 0)
docs$huella_cifras <- vapply(docs$id, function(i) substr(huella_de("damage_records", "page, level, department, province, district, sector, indicator, raw_value, value", i), 1, 12), "")
docs$huella_acciones <- vapply(docs$id, function(i) substr(huella_de("response_actions", "page, kind, action", i), 1, 12), "")
docs$pdf <- substr(docs$sha256, 1, 12)
docs <- docs[c("pdf", "reporte", "lectura", "cifras", "huella_cifras", "huella_acciones")]
utils::write.csv(docs, file.path(salida, "documentos.csv"), row.names = FALSE)
anotar_prueba("\n| ", paste(names(docs), collapse = " | "), " |\n|", strrep("---|", ncol(docs)))
for (i in seq_len(nrow(docs))) anotar_prueba("| ", paste(unlist(docs[i, ]), collapse = " | "), " |")
}
anotar_prueba("\n**", if (fallos == 0) "Todos los pasos terminaron bien." else paste(fallos, "pasos fallaron."), "**")
writeLines(enc2utf8(informe), file.path(salida, "informe.md"), useBytes = TRUE)
DBI::dbDisconnect(con)
quit(status = if (fallos == 0) 0 else 1)
