library(quanteda)
library(quanteda.textstats)

ruta_corpus <- "datos/codigo_civil.qcorpus.rds"
dir_resultados <- "resultados"
dir.create(dir_resultados, showWarnings = FALSE, recursive = TRUE)

corp <- readRDS(ruta_corpus)
textos_doc <- as.character(corp)
ctx_doc <- as.character(docvars(corp, "Contexto"))

# Aplanar Contexto a una sola linea para concatenar sin romper el corpus base
ctx_linea <- gsub("\\s+", " ", trimws(gsub("[\r\n]+", " | ", ctx_doc)))
textos_ctx_doc <- paste(ctx_linea, textos_doc, sep = " - ")

construir_dfm <- function(textos, nombres) {
  corp_tmp <- corpus(textos, docnames = nombres)
  toks <- tokens(
    corp_tmp,
    remove_punct = TRUE,
    remove_numbers = TRUE,
    remove_symbols = TRUE
  )
  toks <- tokens_tolower(toks)
  toks <- tokens_remove(toks, stopwords("es"))
  dfm(toks)
}

buscar_min_distancia <- function(dfm_obj, excluir_derogados = FALSE, textos_ref = NULL) {
  idx_keep <- seq_len(ndoc(dfm_obj))
  if (excluir_derogados && !is.null(textos_ref)) {
    es_baja <- grepl("^\\s*\\((Derogado|Suprimido)\\)\\s*$", textos_ref, ignore.case = TRUE)
    idx_keep <- which(!es_baja)
    dfm_obj <- dfm_obj[idx_keep, ]
  }
  
  # Matriz euclidea sobre proporciones/TF-IDF o frecuencias normalizadas
  mat <- as.matrix(dfm_weight(dfm_obj, scheme = "prop"))
  d_mat <- dist(mat, method = "euclidean")
  m <- as.matrix(d_mat)
  diag(m) <- Inf
  
  pos <- which(m == min(m), arr.ind = TRUE)[1, ]
  i <- pos[1]
  j <- pos[2]
  
  list(
    hc = hclust(d_mat, method = "ward.D2"),
    doc_a = rownames(m)[i],
    doc_b = rownames(m)[j],
    distancia = m[i, j],
    n_docs = nrow(m)
  )
}

nombres_doc <- docnames(corp)

# 1) Solo documentos
dfm_doc <- construir_dfm(textos_doc, nombres_doc)
res_doc <- buscar_min_distancia(dfm_doc, excluir_derogados = FALSE)
res_doc_sin_der <- buscar_min_distancia(dfm_doc, excluir_derogados = TRUE, textos_ref = textos_doc)

# 2) Contexto + documento concatenado
dfm_ctx <- construir_dfm(textos_ctx_doc, nombres_doc)
res_ctx <- buscar_min_distancia(dfm_ctx, excluir_derogados = FALSE)
res_ctx_sin_der <- buscar_min_distancia(dfm_ctx, excluir_derogados = TRUE, textos_ref = textos_doc)

# Guardar dendrogramas
png(file.path(dir_resultados, "dendrograma_solo_documentos.png"), width = 1600, height = 900, res = 150)
plot(res_doc$hc, labels = FALSE, main = "Dendrograma Codigo Civil (solo documentos)", xlab = "", sub = "")
dev.off()

png(file.path(dir_resultados, "dendrograma_contexto_documento.png"), width = 1600, height = 900, res = 150)
plot(res_ctx$hc, labels = FALSE, main = "Dendrograma Codigo Civil (contexto + documento)", xlab = "", sub = "")
dev.off()

# Imprimir resumen para la memoria
cat("Solo documentos (todos, n =", res_doc$n_docs, "):", res_doc$doc_a, "||", res_doc$doc_b, "dist =", res_doc$distancia, "\n")
cat("Solo documentos (sin derogados/suprimidos, n =", res_doc_sin_der$n_docs, "):", res_doc_sin_der$doc_a, "||", res_doc_sin_der$doc_b, "dist =", res_doc_sin_der$distancia, "\n")
cat("Contexto + documento (todos, n =", res_ctx$n_docs, "):", res_ctx$doc_a, "||", res_ctx$doc_b, "dist =", res_ctx$distancia, "\n")
cat("Contexto + documento (sin derogados/suprimidos, n =", res_ctx_sin_der$n_docs, "):", res_ctx_sin_der$doc_a, "||", res_ctx_sin_der$doc_b, "dist =", res_ctx_sin_der$distancia, "\n")

saveRDS(
  list(
    solo_documentos = res_doc,
    solo_documentos_sin_derogados = res_doc_sin_der,
    contexto_documento = res_ctx,
    contexto_documento_sin_derogados = res_ctx_sin_der
  ),
  file = file.path(dir_resultados, "resumen_dendrogramas.rds")
)

# Visualizamos ahora los dendrogramas excluyendo los articulos derogados y suprimidos

png(
  file.path(dir_resultados, "dendrograma_solo_documentos_sin_derogados.png"),
  width = 1600,
  height = 900,
  res = 150
)
plot(
  res_doc_sin_der$hc,
  labels = FALSE,
  main = "Dendrograma Codigo Civil (solo documentos, sin derogados/suprimidos)",
  xlab = "",
  sub = ""
)
dev.off()

png(
  file.path(dir_resultados, "dendrograma_contexto_documento_sin_derogados.png"),
  width = 1600,
  height = 900,
  res = 150
)
plot(
  res_ctx_sin_der$hc,
  labels = FALSE,
  main = "Dendrograma Codigo Civil (contexto + documento, sin derogados/suprimidos)",
  xlab = "",
  sub = ""
)
dev.off()
