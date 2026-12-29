# ==============================================================================
# 03_analisis_comentarios.R
# Análisis descriptivo y temático de comentarios codificados (PervilHouse)
# Bloque 1: Estructura y distribuciones marginales (n = 448)
# ==============================================================================

library(tidyverse)

# 1. Cargar base limpia de comentarios
comms <- readRDS("data/clean/comms_clean.rds")

# 2. Dimensiones y cobertura de publicaciones
cat("--- DIMENSIONES DE COMENTARIOS ---\n")
cat("Total comentarios codificados:", nrow(comms), "\n")
cat("Publicaciones con comentarios:", n_distinct(comms$post_id), "\n\n")

# 3. Estructura de variables
cat("--- ESTRUCTURA DE COMMS ---\n")
glimpse(comms)

# 4. Función auxiliar para tablas de frecuencia con conteo y porcentaje
tabla_frec <- function(df, var) {
  df %>%
    count({{ var }}, sort = TRUE) %>%
    mutate(pct = round(100 * n / sum(n), 1))
}

cat("\n--- 1. COMPOSICIÓN DE LA PARTICIPACIÓN (comment_type) ---\n")
print(tabla_frec(comms, comment_type), n = Inf)

cat("\n--- 2. ORIENTACIÓN EMOCIONAL (sentiment) ---\n")
print(tabla_frec(comms, sentiment), n = Inf)

cat("\n--- 3. SEÑALES DE INTERÉS Y CONTINUIDAD (intent_signal) ---\n")
print(tabla_frec(comms, intent_signal), n = Inf)

cat("\n--- 4. CONTENIDO TEMÁTICO (theme) ---\n")
print(tabla_frec(comms, theme), n = Inf)

cat("\n--- 5. CONFIANZA DE CODIFICACIÓN (coding_confidence) ---\n")
print(tabla_frec(comms, coding_confidence), n = Inf)

cat("\n--- 6. SEÑALES DE CONVERSIÓN (conversion_signal) ---\n")
print(tabla_frec(comms, conversion_signal), n = Inf)
# ==============================================================================
# Bloque 2: Conversión, categorías 'other', confianza y casos específicos
# ==============================================================================

cat("\n--- 1. RELACIÓN ENTRE conversion_signal E intent_signal ---\n")
comms %>%
  count(conversion_signal, intent_signal, sort = TRUE) %>%
  mutate(pct_total = round(100 * n / sum(n), 1)) %>%
  print(n = Inf)

cat("\n--- 2. PESO DE 'other' EN theme SEGÚN comment_type Y coding_confidence ---\n")
comms %>%
  filter(theme == "other") %>%
  count(comment_type, coding_confidence, sort = TRUE) %>%
  mutate(pct_dentro_other = round(100 * n / sum(n), 1)) %>%
  print(n = Inf)

cat("\n--- 3. SENSIBILIDAD DE theme: TODOS (n = 448) VS CONFIANZA ALTA (coding_confidence == 3) ---\n")
theme_todos <- comms %>%
  count(theme, name = "n_todos") %>%
  mutate(pct_todos = round(100 * n_todos / sum(n_todos), 1))

theme_alta_conf <- comms %>%
  filter(coding_confidence == 3) %>%
  count(theme, name = "n_conf3") %>%
  mutate(pct_conf3 = round(100 * n_conf3 / sum(n_conf3), 1))

full_join(theme_todos, theme_alta_conf, by = "theme") %>%
  arrange(desc(n_todos)) %>%
  print(n = Inf)

cat("\n--- 4. SENSIBILIDAD DE sentiment: TODOS (n = 448) VS CONFIANZA ALTA (coding_confidence == 3) ---\n")
sent_todos <- comms %>%
  count(sentiment, name = "n_todos") %>%
  mutate(pct_todos = round(100 * n_todos / sum(n_todos), 1))

sent_alta_conf <- comms %>%
  filter(coding_confidence == 3) %>%
  count(sentiment, name = "n_conf3") %>%
  mutate(pct_conf3 = round(100 * n_conf3 / sum(n_conf3), 1))

full_join(sent_todos, sent_alta_conf, by = "sentiment") %>%
  arrange(desc(n_todos)) %>%
  print(n = Inf)

cat("\n--- 5. CASOS CON sentiment == 'negative' (n = 7) ---\n")
comms %>%
  filter(sentiment == "negative") %>%
  select(comment_id, post_id, comment_type, intent_signal, theme, coding_confidence, coded_text) %>%
  print(width = Inf)

cat("\n--- 6. CASOS CON intent_signal == 'continuity_intent' (n = 12) ---\n")
comms %>%
  filter(intent_signal == "continuity_intent") %>%
  select(comment_id, post_id, comment_type, sentiment, theme, coding_confidence, coded_text) %>%
  print(width = Inf)
# ==============================================================================
# Bloque 3: Cruces de participación y concentración por publicación
# ==============================================================================

# Cargar posts_analysis para cruzar comentarios con características del post
posts_analysis <- readRDS("data/clean/posts_analysis.rds")

cat("\n--- 1. CRUCE comment_type x intent_signal ---\n")
comms %>%
  count(comment_type, intent_signal) %>%
  group_by(comment_type) %>%
  mutate(
    total_tipo = sum(n),
    pct_en_tipo = round(100 * n / total_tipo, 1)
  ) %>%
  ungroup() %>%
  arrange(desc(total_tipo), desc(n)) %>%
  print(n = Inf)

cat("\n--- 2. CRUCE comment_type x theme ---\n")
comms %>%
  count(comment_type, theme) %>%
  group_by(comment_type) %>%
  mutate(
    total_tipo = sum(n),
    pct_en_tipo = round(100 * n / total_tipo, 1)
  ) %>%
  ungroup() %>%
  arrange(desc(total_tipo), desc(n)) %>%
  print(n = Inf)

cat("\n--- 3. CONCENTRACIÓN DE COMENTARIOS Y SEÑALES DE INTENCIÓN POR POST (TOP 10) ---\n")
comms_por_post <- comms %>%
  group_by(post_id) %>%
  summarise(
    n_comms = n(),
    n_info_req = sum(intent_signal == "info_request"),
    n_continuity = sum(intent_signal == "continuity_intent"),
    n_conversion = sum(conversion_signal == 1),
    pct_conversion = round(100 * n_conversion / n_comms, 1),
    .groups = "drop"
  ) %>%
  left_join(
    posts_analysis %>% select(post_id, publication_date, format, content_theme, cta_present, practical_info),
    by = "post_id"
  ) %>%
  arrange(desc(n_comms))

print(head(comms_por_post, 10), width = Inf)

cat("\n--- 4. RESUMEN DE SEÑALES DE CONVERSIÓN SEGÚN CTA EN EL POST ---\n")
comms %>%
  left_join(posts_analysis %>% select(post_id, cta_present, content_theme), by = "post_id") %>%
  group_by(cta_present) %>%
  summarise(
    n_posts = n_distinct(post_id),
    n_comms = n(),
    n_info_req = sum(intent_signal == "info_request"),
    n_continuity = sum(intent_signal == "continuity_intent"),
    pct_conversion_comms = round(100 * sum(conversion_signal == 1) / n(), 1),
    .groups = "drop"
  ) %>%
  print(width = Inf)
# Guardar resumen de comentarios por publicación para visualización
saveRDS(comms_por_post, "data/clean/comms_por_post.rds")
cat("\nResumen por publicación guardado en: data/clean/comms_por_post.rds\n")