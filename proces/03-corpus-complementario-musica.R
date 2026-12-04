
# ---- PASO 0 · Paquetes -------------------------------------------------
library(datamedios)
library(dplyr)
library(purrr)
library(stringr)
library(quanteda)
library(quanteda.textstats)

# ---- PASO 1 · Descargar corpus desde términos musicales (2022-2025) ----
terminos_musica <- c(
  "música urbana", "narcocultura", "trap", "drill", "dembow",
  "Marcianeke", "Pailita", "Young Cister", "Pablo Chill-E", "Jordan 23"
)

descargar_musica <- function(termino) {
  message("Descargando noticias musicales para: ", termino)
  df <- extraer_noticias_fecha(
    search_query = termino,
    fecha_inicio = "2022-01-01",
    fecha_fin    = "2025-12-31",
    fuentes      = "todas"
  )
  if (nrow(df) > 0) df$termino_busqueda <- termino
  return(df)
}

corpus_mus_bruto <- map_dfr(terminos_musica, descargar_musica)

# Depurar duplicados por URL y aplicar mismos criterios editoriales del Script 01
noticias_mus <- corpus_mus_bruto %>%
  distinct(url, .keep_all = TRUE) %>%
  filter(!is.na(contenido), nchar(trimws(contenido)) > 0) %>%
  mutate(
    doc_id         = paste0("mus_", row_number()),
    texto_completo = paste(titulo, contenido, sep = ". "),
    anio           = as.integer(str_extract(fecha, "\\d{4}")),
    medio          = as.character(medio)
  ) %>%
  filter(
    anio >= 2022 & anio <= 2025,
    medio %in% c("bbcl", "emol", "mediosregionales")
  )

# Misma limpieza web (incluyendo eliminación de bloques "Lee también...")
limpiar_web <- function(x) {
  x <- gsub("<[^>]+>", " ", x)
  x <- gsub("&#8220;|&#8221;|&quot;|&nbsp;|&#160;|&[a-zA-Z0-9#]+;", " ", x)
  x <- gsub("https?://\\S+|www\\.\\S+", " ", x)
  x <- gsub("Lee también\\.{3}.*?\\d{4}\\s*\\|\\s*\\d{2}:\\d{2}", " ", x, perl = TRUE)
  x <- gsub("\\{[A-Z]+", " ", x, perl = TRUE)
  x <- gsub("\\s+", " ", x)
  trimws(x)
}
noticias_mus$texto_completo <- limpiar_web(noticias_mus$texto_completo)

# Guardar respaldo congelado en carpeta privada (ignorada por Git)
dir.create("privado", showWarnings = FALSE)
saveRDS(noticias_mus, "privado/corpus_musica_2022_2025.rds")


# ---- PASO 2 · Medir qué porcentaje de la cobertura musical se enmarca como delito ----
corp_mus <- corpus(noticias_mus, docid_field = "doc_id", text_field = "texto_completo")
corp_mus <- corpus_subset(corp_mus, ntoken(corp_mus) >= 30)

toks_mus <- tokens(corp_mus, remove_punct = TRUE, remove_numbers = TRUE, remove_symbols = TRUE) |>
  tokens_tolower() |>
  tokens_remove(c(stopwords("es"), "lee", "también", "además", "tras", "según", "foto", "agencia"))

dtm_mus <- dfm(toks_mus)

# Diccionario de encuadre delictual / violencia armada (coherente con el estudio principal)
dic_delito <- dictionary(list(
  encuadre_delictual = c(
    "balacera*", "encerrona*", "robo*", "asalto*", "arma*", "disparo*",
    "homicidio*", "asesinato*", "detenido*", "detención", "imputado*",
    "formalizado*", "delincuen*", "narcotráfico", "narco*", "banda*"
  )
))

menciones_delito <- as.numeric(dfm_lookup(dtm_mus, dic_delito))
enmarca_delito   <- ifelse(menciones_delito > 0, "Con_Encuadre_Delictual", "Sin_Encuadre_Delictual")

# 1. Proporción total e intervalo de confianza al 95 %
cat("Total noticias sobre música urbana:", ndoc(dtm_mus), "\n")
table(enmarca_delito)
round(prop.table(table(enmarca_delito)) * 100, 2)
binom.test(sum(menciones_delito > 0), ndoc(dtm_mus))

# 2. Desagregación por medio y año
medio_mus <- factor(docvars(dtm_mus, "medio"), levels = c("bbcl", "emol", "mediosregionales"))
anio_mus  <- docvars(dtm_mus, "anio")

round(prop.table(table(medio_mus, enmarca_delito), 1) * 100, 2)
round(prop.table(table(anio_mus, enmarca_delito), 1) * 100, 2)

# 3. Palabras distintivas (Keyness) de las notas musicales criminalizadas vs. culturales
key_delito_mus <- textstat_keyness(dfm_group(dtm_mus, groups = enmarca_delito),
                                   target = "Con_Encuadre_Delictual")
head(key_delito_mus, 20)

# Exportar tablas agregadas públicas a output/
dir.create("output", showWarnings = FALSE)
write.csv(as.data.frame.matrix(round(prop.table(table(medio_mus, enmarca_delito), 1) * 100, 2)),
          "output/comp_musica_delito_por_medio.csv", row.names = TRUE, fileEncoding = "UTF-8")
write.csv(head(key_delito_mus, 25),
          "output/comp_musica_keyness_delito.csv", row.names = FALSE, fileEncoding = "UTF-8")

