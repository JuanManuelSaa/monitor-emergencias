# Extracción de tablas con cuadrícula. Detecta las líneas dibujadas en la página
# y coloca cada palabra en su celda, incluidas las celdas combinadas.

ESCALA_IMAGEN <- 2          # píxeles por punto
LARGO_MIN_V <- 8            # líneas más cortas (en puntos) se consideran texto
LARGO_MIN_H <- 14

# Tramos continuos TRUE de al menos 'minimo' en un vector lógico.
tramos <- function(v, minimo) {
  r <- rle(v); fin <- cumsum(r$lengths); ini <- fin - r$lengths + 1
  ok <- r$values & r$lengths >= minimo
  cbind(ini = ini[ok], fin = fin[ok])
}

# Matriz lógica [x, y] con los píxeles oscuros. Los fondos de color no cuentan.
pagina_oscura <- function(pdf, pagina) {
  b <- pdftools::pdf_render_page(pdf, page = pagina, dpi = 72 * ESCALA_IMAGEN)
  n <- array(as.integer(b), dim = dim(b))
  pmax(n[1, , ], n[2, , ], n[3, , ]) < 150
}

# Conserva solo los píxeles que forman líneas largas en una dirección.
lineas <- function(oscura, vertical) {
  m <- if (vertical) oscura else t(oscura)           # cada fila = una línea candidata
  minimo <- (if (vertical) LARGO_MIN_V else LARGO_MIN_H) * ESCALA_IMAGEN
  res <- matrix(FALSE, nrow(m), ncol(m))
  for (i in which(rowSums(m) >= minimo)) {
    s <- tramos(m[i, ], minimo)
    for (k in seq_len(nrow(s))) res[i, s[k, 1]:s[k, 2]] <- TRUE
  }
  if (vertical) res else t(res)
}

# Agrupa posiciones cercanas y devuelve el centro de cada grupo.
agrupar <- function(x, distancia) {
  if (length(x) == 0) return(numeric())
  x <- sort(unique(x))
  as.numeric(tapply(x, cumsum(c(TRUE, diff(x) > distancia)), mean))
}

# Une las palabras de una celda respetando el orden de lectura.
texto_celda <- function(p) {
  if (nrow(p) == 0) return("")
  p <- p[order(p$y, p$x), ]
  renglon <- cumsum(c(TRUE, diff(p$y) > 3))
  paste(p$text[order(renglon, p$x)], collapse = " ")
}

# Devuelve las tablas de una página. Cada tabla trae 'texto' (matriz de celdas:
# una celda combinada repite su texto en todas las posiciones que ocupa), 'grupo'
# (qué posiciones son la misma celda) y los límites en puntos.
tablas_pagina <- function(pdf, pagina, palabras) {
  osc <- pagina_oscura(pdf, pagina)
  v <- lineas(osc, TRUE); h <- lineas(osc, FALSE)
  cv <- which(rowSums(v) > 0); ch <- which(colSums(h) > 0)
  if (length(cv) < 2 || length(ch) < 2) return(list())

  # Separa tablas verticalmente: franjas de la página cubiertas por líneas verticales.
  franjas <- tramos(colSums(v) > 0, LARGO_MIN_V * ESCALA_IMAGEN)
  palabras$cx <- palabras$x + palabras$width / 2
  palabras$cy <- palabras$y + palabras$height / 2
  res <- list()
  for (f in seq_len(nrow(franjas))) {
    y0 <- max(1, franjas[f, 1] - 3); y1 <- min(ncol(v), franjas[f, 2] + 3)
    xs <- agrupar(which(rowSums(v[, y0:y1, drop = FALSE]) > 0), 4)
    if (length(xs) < 3) next
    rx <- max(1, floor(xs[1])):min(nrow(h), ceiling(xs[length(xs)]))
    ys <- agrupar(which(colSums(h[rx, , drop = FALSE]) > 0), 4)
    ys <- ys[ys >= y0 & ys <= y1]
    if (length(ys) < 3) next
    nf <- length(ys) - 1; nc <- length(xs) - 1

    hay_v <- function(i, j) {       # ¿borde a la derecha de la celda [i, j]?
      a <- ceiling(ys[i]) + 2; b <- floor(ys[i + 1]) - 2; if (b <= a) { a <- round(mean(ys[i:(i + 1)])); b <- a }
      x <- max(1, round(xs[j + 1]) - 2):min(nrow(v), round(xs[j + 1]) + 2)
      mean(colSums(v[x, a:b, drop = FALSE]) > 0) > 0.6
    }
    hay_h <- function(i, j) {       # ¿borde debajo de la celda [i, j]?
      a <- ceiling(xs[j]) + 2; b <- floor(xs[j + 1]) - 2; if (b <= a) { a <- round(mean(xs[j:(j + 1)])); b <- a }
      y <- max(1, round(ys[i + 1]) - 2):min(ncol(h), round(ys[i + 1]) + 2)
      mean(rowSums(h[a:b, y, drop = FALSE]) > 0) > 0.6
    }
    g <- matrix(seq_len(nf * nc), nf, nc)
    unir <- function(a, b) if (a != b) g[g == max(a, b)] <<- min(a, b)
    for (i in seq_len(nf)) for (j in seq_len(nc)) {
      if (j < nc && !hay_v(i, j)) unir(g[i, j], g[i, j + 1])
      if (i < nf && !hay_h(i, j)) unir(g[i, j], g[i + 1, j])
    }
    x_pt <- xs / ESCALA_IMAGEN; y_pt <- ys / ESCALA_IMAGEN
    dentro <- palabras[palabras$cx > x_pt[1] & palabras$cx < x_pt[nc + 1] &
                         palabras$cy > y_pt[1] & palabras$cy < y_pt[nf + 1], ]
    texto <- matrix("", nf, nc)
    if (nrow(dentro) > 0) {
      celda <- g[cbind(findInterval(dentro$cy, y_pt, all.inside = TRUE), findInterval(dentro$cx, x_pt, all.inside = TRUE))]
      for (id in unique(celda)) texto[g == id] <- texto_celda(dentro[celda == id, ])
    }
    res[[length(res) + 1]] <- list(pagina = pagina, texto = texto, grupo = g, x = x_pt, y = y_pt)
  }
  res
}
