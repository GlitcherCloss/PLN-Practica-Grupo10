# ==============================================================================
# pruebas/pruebas_bloque1.R
# Script aislado de pruebas para construir y validar el corpus quanteda
# No toca los ficheros definitivos (usa sufijo _test en salidas y backups).
# ==============================================================================

library(quanteda)
library(stringr)

# ------------------------------------------------------------------------------
# 1. Configuracion y rutas aisladas
# ------------------------------------------------------------------------------
resolver_raiz <- function() {
  if (dir.exists("datos") && dir.exists("pruebas")) {
    return(normalizePath(".", winslash = "/", mustWork = TRUE))
  }
  if (basename(getwd()) == "pruebas" && dir.exists(file.path("..", "datos"))) {
    return(normalizePath("..", winslash = "/", mustWork = TRUE))
  }
  stop("No se encontro la raiz del proyecto con las carpetas 'datos' y 'fuentes'.")
}

raiz_proyecto <- resolver_raiz()
dir_datos <- file.path(raiz_proyecto, "datos")
dir_cache_html <- file.path(dir_datos, "articulos_html") # reutiliza cache existente
url_indice <- "https://www.conceptosjuridicos.com/codigo-civil/"

# Rutas de prueba (evita pisar los .rds finales de produccion)
forzar_reextraccion <- TRUE
reemplazar_registros_test <- TRUE

fich_indice <- file.path(dir_datos, "codigo_civil_indice.html")
fich_enlaces <- file.path(dir_datos, "codigo_civil_enlaces_test.csv")
fich_checkpoint <- file.path(dir_datos, "codigo_civil_registros_checkpoint_test.rds")
fich_registros <- file.path(dir_datos, "codigo_civil_registros_test.rds")
fich_corpus <- file.path(dir_datos, "codigo_civil_test.qcorpus.rds")

dir.create(dir_cache_html, recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------------------
# 2. Funciones auxiliares de limpieza, formato y extraccion jerarquica
# ------------------------------------------------------------------------------
decodificar_entidades <- function(x) {
  x <- gsub("&nbsp;", " ", x, fixed = TRUE)
  x <- gsub("&amp;", "&", x, fixed = TRUE)
  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  x <- gsub("&#039;", "'", x, fixed = TRUE)
  x <- gsub("&apos;", "'", x, fixed = TRUE)
  x <- gsub("&laquo;", "\u00ab", x, fixed = TRUE)
  x <- gsub("&raquo;", "\u00bb", x, fixed = TRUE)
  x <- gsub("&aacute;", "\u00e1", x, fixed = TRUE)
  x <- gsub("&eacute;", "\u00e9", x, fixed = TRUE)
  x <- gsub("&iacute;", "\u00ed", x, fixed = TRUE)
  x <- gsub("&oacute;", "\u00f3", x, fixed = TRUE)
  x <- gsub("&uacute;", "\u00fa", x, fixed = TRUE)
  x <- gsub("&ntilde;", "\u00f1", x, fixed = TRUE)
  x <- gsub("&Aacute;", "\u00c1", x, fixed = TRUE)
  x <- gsub("&Eacute;", "\u00c9", x, fixed = TRUE)
  x <- gsub("&Iacute;", "\u00cd", x, fixed = TRUE)
  x <- gsub("&Oacute;", "\u00d3", x, fixed = TRUE)
  x <- gsub("&Uacute;", "\u00da", x, fixed = TRUE)
  x <- gsub("&Ntilde;", "\u00d1", x, fixed = TRUE)
  x <- gsub("&ordf;", "\u00aa", x, fixed = TRUE)
  x <- gsub("&ordm;", "\u00ba", x, fixed = TRUE)
  x
}

limpiar_html <- function(x) {
  x <- decodificar_entidades(x)
  x <- gsub("<[^>]+>", " ", x, perl = TRUE)
  x <- gsub("\\s+", " ", x, perl = TRUE)
  trimws(x)
}

# Funcion para separar textos en lineas de 50 caracteres
partir_lineas <- function(texto, ancho = 50L) {
  texto <- gsub("\\s+", " ", trimws(texto))
  if (nchar(texto) == 0L) return("")
  lineas <- strwrap(texto, width = ancho)
  paste(lineas, collapse = "\n")
}

descargar_si_falta <- function(url, destino, pausa = 0.05) {
  if (file.exists(destino) && file.info(destino)$size > 0) {
    return(invisible(TRUE))
  }
  ok <- tryCatch({
    download.file(url, destfile = destino, quiet = TRUE, mode = "wb")
    TRUE
  }, error = function(e) FALSE)
  if (pausa > 0) Sys.sleep(pausa)
  invisible(ok)
}

extraer_nivel <- function(html, patron) {
  m <- str_match(html, regex(patron, ignore_case = TRUE))[, 2]
  if (is.na(m)) return("")
  limpiar_html(m)
}

resolver_fichero_html_articulo <- function(url_art, dir_cache) {
  slug <- sub(".*/codigo-civil-articulo-([^/]+)/?$", "\\1", url_art)
  candidatos <- c(
    file.path(dir_cache, paste0(slug, ".html")),
    file.path(dir_cache, paste0(sub("^articulo-", "", slug), ".html"))
  )
  num_art <- str_match(slug, "^([0-9]+)")[, 2]
  if (!is.na(num_art)) {
    candidatos <- c(candidatos, file.path(dir_cache, paste0(num_art, ".html")))
  }
  existentes <- candidatos[file.exists(candidatos) & file.info(candidatos)$size > 0]
  list(
    slug = slug,
    ruta = if (length(existentes) > 0L) existentes[1L] else candidatos[1L]
  )
}

extraer_texto_articulo <- function(html_raw) {
  bloque <- str_match(
    html_raw,
    regex("<article[^>]*>(.*?)</article>", dotall = TRUE, ignore_case = TRUE)
  )[, 2]
  if (is.na(bloque)) {
    bloque <- str_match(
      html_raw,
      regex("<main[^>]*>(.*?)</main>", dotall = TRUE, ignore_case = TRUE)
    )[, 2]
  }
  if (is.na(bloque)) return("")
  
  bloque <- gsub(
    "(?si)<(script|style|nav|aside|footer)[^>]*>.*?</\\1>",
    " ",
    bloque,
    perl = TRUE
  )
  
  # Cortar antes de bloques de cita, navegacion o pie de pagina conocidos
  bloque <- sub(
    "(?si)<p[^>]*class=[\"'][^\"']*(literal-cita|label|tramo-nombre|tramo-encabezado|pie-abbo)[^\"']*[\"'][^>]*>.*$",
    "",
    bloque,
    perl = TRUE
  )
  
  texto <- limpiar_html(bloque)
  texto <- sub(
    "(\u00bfBuscas abogado|Compartir|Siguiente art[\u00ed\u00ed]culo|Anterior art[\u00ed\u00ed]culo).*$",
    "",
    texto,
    perl = TRUE
  )
  partir_lineas(texto, ancho = 50L)
}

# ------------------------------------------------------------------------------
# 3. Indice y extraccion de enlaces
# ------------------------------------------------------------------------------
ok_indice <- descargar_si_falta(url_indice, fich_indice, pausa = 0)
if (!file.exists(fich_indice) || file.info(fich_indice)$size == 0) {
  stop("No se pudo obtener el HTML del indice: ", url_indice)
}
html_indice <- paste(readLines(fich_indice, encoding = "UTF-8", warn = FALSE), collapse = "\n")

matches_href <- str_match_all(
  html_indice,
  regex("href=[\"']([^\"']*codigo-civil-articulo-[^\"'#?]+)[\"']", ignore_case = TRUE)
)[[1]]

urls <- unique(matches_href[, 2])
urls <- ifelse(
  grepl("^https?://", urls),
  urls,
  paste0("https://www.conceptosjuridicos.com", ifelse(startsWith(urls, "/"), "", "/"), urls)
)

df_enlaces <- data.frame(
  orden = seq_along(urls),
  url = urls,
  stringsAsFactors = FALSE
)
write.csv(df_enlaces, fich_enlaces, row.names = FALSE, fileEncoding = "UTF-8")

# ------------------------------------------------------------------------------
# 4. Construccion o carga de registros con cache HTML
# ------------------------------------------------------------------------------
if (file.exists(fich_registros) && !forzar_reextraccion) {
  registros <- readRDS(fich_registros)
} else {
  registros <- vector("list", length(urls))
  urls_fallidas <- character(0)
  
  for (i in seq_along(urls)) {
    u <- urls[i]
    info_html <- resolver_fichero_html_articulo(u, dir_cache_html)
    slug <- info_html$slug
    fich_art <- info_html$ruta
    
    descargar_si_falta(u, fich_art, pausa = 0.05)
    
    if (file.exists(fich_art) && file.info(fich_art)$size > 0) {
      raw_html <- paste(readLines(fich_art, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    } else {
      raw_html <- ""
      urls_fallidas <- c(urls_fallidas, u)
    }
    
    num_art <- str_match(slug, "^([0-9]+)")[, 2]
    etiqueta_art <- if (!is.na(num_art)) paste("Art\u00edculo", num_art) else slug
    
    registros[[i]] <- list(
      url = u,
      slug = slug,
      Libro = "",
      Titulo = "",
      Capitulo = "",
      Seccion = "",
      Articulo = etiqueta_art,
      Contexto = "",
      doc_name = etiqueta_art,
      texto = extraer_texto_articulo(raw_html)
    )
    
    if (i %% 250L == 0L) {
      saveRDS(registros, fich_checkpoint, compress = FALSE)
    }
  }
  
  if (length(urls_fallidas) > 0L) {
    fich_fallos <- file.path(dir_datos, "codigo_civil_descargas_fallidas_test.txt")
    writeLines(urls_fallidas, fich_fallos, useBytes = TRUE)
    warning("Hubo ", length(urls_fallidas), " articulos sin descargar. Revisar: ", fich_fallos)
  }
  
  saveRDS(registros, fich_registros, compress = FALSE)
}

# ------------------------------------------------------------------------------
# 5. Re-extraccion jerarquica y de texto desde cache HTML
# ------------------------------------------------------------------------------
for (idx in seq_along(registros)) {
  url_art <- registros[[idx]]$url
  info_html <- resolver_fichero_html_articulo(url_art, dir_cache_html)
  fich_art <- info_html$ruta
  
  if (file.exists(fich_art) && file.info(fich_art)$size > 0) {
    raw_html <- paste(readLines(fich_art, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    
    if (reemplazar_registros_test || forzar_reextraccion) {
      txt_nuevo <- extraer_texto_articulo(raw_html)
      if (nzchar(txt_nuevo)) registros[[idx]]$texto <- txt_nuevo
    }
    
    libro_txt <- extraer_nivel(raw_html, "(LIBRO\\s+(?:PRIMERO|SEGUNDO|TERCERO|CUARTO|[IVXLC]+)[^<]*)")
    titulo_txt <- extraer_nivel(raw_html, "(T[\\xcdI]TULO\\s+(?:PRELIMINAR|[IVXLC0-9]+)[^<]*)")
    cap_txt <- extraer_nivel(raw_html, "(CAP[\\xcdI]TULO\\s+[IVXLC0-9]+[^<]*)")
    sec_txt <- extraer_nivel(raw_html, "(SECCI[ÓO]N\\s+[0-9]+\\.[\\xaa\\u00ba]?[^<]*)")
    
    if (nchar(libro_txt) > 0L)  registros[[idx]]$Libro <- libro_txt
    if (nchar(titulo_txt) > 0L) registros[[idx]]$Titulo <- titulo_txt
    if (nchar(cap_txt) > 0L)    registros[[idx]]$Capitulo <- cap_txt
    if (nchar(sec_txt) > 0L)    registros[[idx]]$Seccion <- sec_txt
    
    partes_ctx <- c(
      registros[[idx]]$Libro,
      registros[[idx]]$Titulo,
      registros[[idx]]$Capitulo,
      registros[[idx]]$Seccion
    )
    partes_ctx <- partes_ctx[nchar(partes_ctx) > 0L]
    registros[[idx]]$Contexto <- paste(partes_ctx, collapse = "\n")
    
    partes_doc <- c(partes_ctx, registros[[idx]]$Articulo)
    registros[[idx]]$doc_name <- paste(partes_doc, collapse = " - ")
  }
}

if (file.exists(fich_registros)) {
  fich_backup <- paste0(fich_registros, ".bak")
  ok_bak <- tryCatch(
    file.copy(fich_registros, fich_backup, overwrite = TRUE),
    error = function(e) FALSE
  )
  if (!isTRUE(ok_bak)) {
    warning("No se pudo crear la copia de seguridad en: ", fich_backup)
  }
}
saveRDS(registros, fich_registros, compress = FALSE)

# ------------------------------------------------------------------------------
# 6. Construccion y guardado del corpus quanteda de prueba
# ------------------------------------------------------------------------------
textos <- vapply(registros, function(r) r$texto, character(1))
nombres_docs <- vapply(registros, function(r) r$doc_name, character(1))
names(textos) <- make.unique(nombres_docs, sep = " #")

df_docvars <- data.frame(
  Libro = vapply(registros, function(r) r$Libro, character(1)),
  Titulo = vapply(registros, function(r) r$Titulo, character(1)),
  Capitulo = vapply(registros, function(r) r$Capitulo, character(1)),
  Seccion = vapply(registros, function(r) r$Seccion, character(1)),
  Articulo = vapply(registros, function(r) r$Articulo, character(1)),
  Contexto = vapply(registros, function(r) r$Contexto, character(1)),
  url = vapply(registros, function(r) r$url, character(1)),
  stringsAsFactors = FALSE
)

corp_cc_test <- corpus(textos, docvars = df_docvars)
saveRDS(corp_cc_test, fich_corpus, compress = FALSE)

# ------------------------------------------------------------------------------
# 7. Verificacion y auditoria rapida (articulos cortos y doc 68)
# ------------------------------------------------------------------------------
corpus_cc <- readRDS(fich_corpus)
textos_cc <- as.character(corpus_cc)
docvars_cc <- quanteda::docvars(corpus_cc)

cat("Documentos:", quanteda::ndoc(corpus_cc), "\n")
cat("Articulos con < 120 caracteres:", sum(nchar(textos_cc) < 120L), "\n")

cortos <- which(nchar(textos_cc) < 120L)
if (length(cortos) > 0L) {
  print(data.frame(
    idx = cortos,
    doc = quanteda::docnames(corpus_cc)[cortos],
    chars = nchar(textos_cc)[cortos],
    stringsAsFactors = FALSE
  ))
}

indices_prueba <- intersect(c(1L, 68L), seq_len(quanteda::ndoc(corpus_cc)))
for (idx in indices_prueba) {
  cat("\n--- Documento", idx, ":", quanteda::docnames(corpus_cc)[idx], "---\n")
  cat("Longitud (caracteres):", nchar(textos_cc[idx]), "\n")
  cat(textos_cc[idx], "\n")
}


# ------------------------------------------------------------------------------
# 8. Comprobación de artículos muy cortos (menos de 120 caracteres)
# ------------------------------------------------------------------------------

cortos <- which(nchar(textos_cc) < 120L)
orden <- cortos[order(nchar(textos_cc)[cortos])]

resumen_cortos <- data.frame(
  idx = orden,
  chars = nchar(textos_cc)[orden],
  fin = substr(gsub("\\s+", " ", textos_cc[orden]),
               pmax(1L, nchar(gsub("\\s+", " ", textos_cc[orden])) - 25L),
               nchar(gsub("\\s+", " ", textos_cc[orden]))),
  doc = docnames(corpus_cc)[orden],
  stringsAsFactors = FALSE
)
print(head(resumen_cortos, 25), row.names = FALSE)

# la mayoría son artículos derogados o suprimidos

# comprobamos que no haya articulos con finales truncados o con texto omitido por puntos suspensivos
cortos_raros <- cortos[
  nchar(textos_cc)[cortos] == 0L |
    grepl("(\\.\\.\\.|…)\\s*$", textos_cc[cortos])
]
print(docnames(corpus_cc)[cortos_raros])