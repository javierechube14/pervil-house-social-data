# ==============================================================================
# 01_carga_limpieza_auditoria.R
# Carga, limpieza segura de fechas/métricas y auditoría inicial (PervilHouse)
# ==============================================================================

library(tidyverse)
library(lubridate)

# 1. Rutas de entrada
ruta_posts <- "data/processed/instagram_posts.csv"
ruta_comms <- "data/processed/instagram_comments_coded.csv"

# 2. Lectura como texto primero para evitar errores de parseo o fechas
posts_raw <- read_csv(
  ruta_posts,
  col_types = cols(.default = col_character()),
  show_col_types = FALSE
)

comms_raw <- read_csv(
  ruta_comms,
  col_types = cols(.default = col_character()),
  show_col_types = FALSE
)

# 3. Función auxiliar para limpiar valores numéricos y NA textuales
limpiar_num <- function(x) {
  x_clean <- str_trim(x)
  x_clean[x_clean %in% c("", "NA", "na", "NULL", "null")] <- NA_character_
  as.numeric(x_clean)
}

# 4. Limpieza de tipos y comillas iniciales en fechas
posts <- posts_raw %>%
  mutate(
    post_id = str_trim(post_id),
    publication_date = ymd(str_remove(str_trim(publication_date), "^'")),
    data_collection_date = ymd(str_remove(str_trim(data_collection_date), "^'")),
    format = str_trim(format),
    activity_code = str_trim(activity_code),
    content_theme = str_trim(content_theme),
    video_duration_seconds = limpiar_num(video_duration_seconds),
    views = limpiar_num(views),
    likes = limpiar_num(likes),
    comments_count = as.integer(limpiar_num(comments_count)),
    shares = limpiar_num(shares),
    saves = limpiar_num(saves),
    cta_present = as.integer(limpiar_num(cta_present)),
    practical_info = as.integer(limpiar_num(practical_info)),
    metrics_source = str_trim(metrics_source)
  )

comms <- comms_raw %>%
  mutate(
    comment_id = str_trim(comment_id),
    post_id = str_trim(post_id),
    comment_type = str_trim(comment_type),
    sentiment = str_trim(sentiment),
    intent_signal = str_trim(intent_signal),
    theme = str_trim(theme),
    conversion_signal = as.integer(limpiar_num(conversion_signal)),
    coded_text = str_squish(coded_text),
    coding_confidence = as.integer(limpiar_num(coding_confidence))
  )

# 5. Controles automáticos de integridad
stopifnot(!anyDuplicated(posts$post_id))
stopifnot(!anyDuplicated(comms$comment_id))
stopifnot(all(comms$post_id %in% posts$post_id))
stopifnot(!anyNA(posts$publication_date))
stopifnot(!anyNA(posts$data_collection_date))
stopifnot(all(na.omit(posts$cta_present) %in% c(0, 1)))
stopifnot(all(na.omit(posts$practical_info) %in% c(0, 1)))
stopifnot(all(na.omit(comms$coding_confidence) %in% 1:3))

# 6. Variables derivadas (antigüedad de publicación y conteo de codificados)
conteo_comms <- comms %>%
  filter(!is.na(post_id)) %>%
  count(post_id, name = "coded_comments_n")

mapa_comms <- setNames(as.integer(conteo_comms$coded_comments_n), conteo_comms$post_id)

posts <- posts %>%
  mutate(
    days_since_publication = as.integer(data_collection_date - publication_date),
    coded_comments_n = unname(mapa_comms[post_id]),
    coded_comments_n = if_else(is.na(coded_comments_n), 0L, as.integer(coded_comments_n))
  )

# Comprobar que ninguna publicación tiene fecha de recogida anterior a su publicación
stopifnot(all(posts$days_since_publication >= 0))
# 7. Resumen rápido de verificación en consola
cat("--- AUDITORÍA FINAL COMPLETADA ---\n")
cat("Total posts:", nrow(posts), "| Rango:", as.character(min(posts$publication_date)),
    "a", as.character(max(posts$publication_date)), "\n")
cat("Total comentarios codificados:", nrow(comms), "\n")
cat("Antigüedad posts (días): min =", min(posts$days_since_publication),
    "| mediana =", median(posts$days_since_publication),
    "| max =", max(posts$days_since_publication), "\n")

# 8. Guardar objetos limpios en RDS para el análisis
dir.create("data/clean", showWarnings = FALSE, recursive = TRUE)
saveRDS(posts, "data/clean/posts_clean.rds")
saveRDS(comms, "data/clean/comms_clean.rds")