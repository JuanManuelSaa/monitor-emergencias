# Funciones comunes a todo el proyecto: rutas, fechas, textos, registro y bloqueo.

ZONA_HORARIA <- "America/Lima"

# Carpeta raiz del proyecto. Se busca hacia arriba el archivo CLAUDE.md, de modo
# que los scripts funcionan sin importar desde donde se ejecuten.
raiz_proyecto <- function(inicio = getwd()) {
  carpeta <- normalizePath(inicio, winslash = "/")
  repeat {
    if (file.exists(file.path(carpeta, "CLAUDE.md"))) return(carpeta)
    superior <- dirname(carpeta)
    if (superior == carpeta) stop("No se encontró la carpeta del proyecto (falta CLAUDE.md).")
    carpeta <- superior
  }
}

# Fecha y hora actual de Perú como texto "AAAA-MM-DD HH:MM:SS".
ahora_lima <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = ZONA_HORARIA)

# Mayúsculas, sin tildes ni signos: sirve para COMPARAR textos, no para mostrarlos.
normalizar_texto <- function(x) {
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  x <- gsub("[^A-Z0-9]+", " ", toupper(x))
  trimws(x)
}

# Escribe un mensaje en pantalla y en el archivo de registro del día.
registrar <- function(..., nivel = "INFO", carpeta_logs = NULL) {
  linea <- sprintf("%s [%s] %s", ahora_lima(), nivel, paste0(...))
  message(linea)
  if (!is.null(carpeta_logs)) {
    dir.create(carpeta_logs, showWarnings = FALSE, recursive = TRUE)
    archivo <- file.path(carpeta_logs, paste0("indeci_", substr(ahora_lima(), 1, 10), ".log"))
    cat(enc2utf8(linea), "\n", sep = "", file = archivo, append = TRUE)
  }
  invisible(linea)
}

# Impide que dos recopilaciones se ejecuten a la vez. Devuelve TRUE si obtuvo el
# bloqueo. Un bloqueo cuyo proceso ya no existe se considera abandonado (por
# ejemplo, tras un apagón) y se reemplaza.
tomar_bloqueo <- function(ruta) {
  if (dir.create(ruta, showWarnings = FALSE)) {
    writeLines(as.character(Sys.getpid()), file.path(ruta, "pid"))
    return(TRUE)
  }
  archivo_pid <- file.path(ruta, "pid")
  pid <- if (file.exists(archivo_pid)) suppressWarnings(as.integer(readLines(archivo_pid, n = 1))) else NA
  activo <- if (length(pid) == 1 && !is.na(pid)) {
    # Windows reutiliza los números de proceso: se comprueba que sea R.
    tryCatch(grepl("^(rscript|rterm|rgui|rsession|r)(\\.exe)?$", ps::ps_name(ps::ps_handle(pid)),
                   ignore.case = TRUE), error = function(e) FALSE)
  } else {
    # Sin número de proceso: otro proceso puede estar creándolo en este instante.
    isTRUE(difftime(Sys.time(), file.mtime(ruta), units = "mins") < 5)
  }
  if (activo) return(FALSE)
  unlink(ruta, recursive = TRUE)
  tomar_bloqueo(ruta)
}

soltar_bloqueo <- function(ruta) unlink(ruta, recursive = TRUE)
