# ==============================================================================
# 02_analisis_instagram.R
# Análisis descriptivo y exploratorio de Instagram (PervilHouse)
# Bloque 1: Carga, dimensiones, estructura y valores ausentes
# ==============================================================================

library(tidyverse)
library(lubridate)

# 1. Cargar bases de datos limpias
posts <- readRDS("data/clean/posts_clean.rds")
comms <- readRDS("data/clean/comms_clean.rds")

# 2. Dimensiones de las tablas
cat("--- DIMENSIONES ---\n")
cat("Publicaciones (posts):", nrow(posts), "filas x", ncol(posts), "columnas\n")
cat("Comentarios (comms):  ", nrow(comms), "filas x", ncol(comms), "columnas\n\n")

# 3. Estructura de variables
cat("--- ESTRUCTURA DE POSTS ---\n")
glimpse(posts)

cat("\n--- ESTRUCTURA DE COMENTARIOS ---\n")
glimpse(comms)

# 4. Valores ausentes (NA) por variable
cat("\n--- VALORES AUSENTES: POSTS ---\n")
na_posts <- posts %>%
  summarise(across(everything(), ~ sum(is.na(.x)))) %>%
  pivot_longer(cols = everything(), names_to = "variable", values_to = "na_n") %>%
  mutate(na_pct = round(100 * na_n / nrow(posts), 1)) %>%
  arrange(desc(na_n))

print(na_posts, n = Inf)

cat("\n--- VALORES AUSENTES: COMENTARIOS ---\n")
na_comms <- comms %>%
  summarise(across(everything(), ~ sum(is.na(.x)))) %>%
  pivot_longer(cols = everything(), names_to = "variable", values_to = "na_n") %>%
  mutate(na_pct = round(100 * na_n / nrow(comms), 1)) %>%
  arrange(desc(na_n))

print(na_comms, n = Inf)
# ==============================================================================
# Bloque 2: Construcción de indicadores y descriptivos por formato
# ==============================================================================

# 1. Verificar coherencia entre comments_count y coded_comments_n
cat("\n--- COHERENCIA CONTADOR DE COMENTARIOS ---\n")
diff_comms <- posts %>%
  filter(comments_count != coded_comments_n)

cat("Posts donde comments_count != coded_comments_n:", nrow(diff_comms), "\n")

# 2. Construir indicadores sobre casos válidos sin alterar 'posts'
posts_analysis <- posts %>%
  mutate(
    interaction_observable = if_else(
      !is.na(views) & !is.na(likes) & !is.na(comments_count) & views > 0,
      (likes + comments_count) / views * 100,
      NA_real_
    ),
    likes_per_view = if_else(
      !is.na(views) & !is.na(likes) & views > 0,
      likes / views * 100,
      NA_real_
    ),
    comments_per_view = if_else(
      !is.na(views) & !is.na(comments_count) & views > 0,
      comments_count / views * 100,
      NA_real_
    ),
    shares_per_view = if_else(
      !is.na(views) & !is.na(shares) & views > 0,
      shares / views * 100,
      NA_real_
    )
  )

# Funciones auxiliares seguras para evitar NaN cuando n_valid == 0
mediana_segura <- function(x) {
  if (sum(!is.na(x)) == 0) NA_real_ else round(median(x, na.rm = TRUE), 2)
}

media_segura <- function(x) {
  if (sum(!is.na(x)) == 0) NA_real_ else round(mean(x, na.rm = TRUE), 2)
}

# 3. Resumen descriptivo por formato (con n válido, medianas, medias y antigüedad)
cat("\n--- RESUMEN POR FORMATO (CONTANDO N VÁLIDO Y ANTIGÜEDAD) ---\n")
resumen_formato <- posts_analysis %>%
  group_by(format) %>%
  summarise(
    n_posts = n(),
    mediana_dias = mediana_segura(days_since_publication),
    
    n_views = sum(!is.na(views)),
    mediana_views = mediana_segura(views),
    media_views = media_segura(views),
    
    n_likes = sum(!is.na(likes)),
    mediana_likes = mediana_segura(likes),
    media_likes = media_segura(likes),
    
    n_comments = sum(!is.na(comments_count)),
    mediana_comments = mediana_segura(comments_count),
    media_comments = media_segura(comments_count),
    
    n_shares = sum(!is.na(shares)),
    mediana_shares = mediana_segura(shares),
    media_shares = media_segura(shares),
    
    n_interaction = sum(!is.na(interaction_observable)),
    mediana_interaction = mediana_segura(interaction_observable),
    media_interaction = media_segura(interaction_observable),
    
    .groups = "drop"
  )

print(resumen_formato, width = Inf)

# 4. Distribución de publicaciones por actividad y temática
cat("\n--- DISTRIBUCIÓN POR ACTIVIDAD ---\n")
posts_analysis %>%
  count(activity_code, sort = TRUE) %>%
  mutate(pct = round(100 * n / sum(n), 1)) %>%
  print(n = Inf)

cat("\n--- DISTRIBUCIÓN POR TEMÁTICA ---\n")
posts_analysis %>%
  count(content_theme, sort = TRUE) %>%
  mutate(pct = round(100 * n / sum(n), 1)) %>%
  print(n = Inf)
# ==============================================================================
# Bloque 3: Extremos, sensibilidad y antigüedad en publicaciones
# ==============================================================================

reels_views <- posts_analysis %>%
  filter(format == "reel", !is.na(views))

cat("\n--- 1. DISTRIBUCIÓN DE VIEWS EN REELS (N VÁLIDO) ---\n")
reels_views %>%
  summarise(
    n = n(),
    media = round(mean(views), 1),
    mediana = round(median(views), 1),
    sd = round(sd(views), 1),
    min = min(views),
    q1 = quantile(views, 0.25),
    q3 = quantile(views, 0.75),
    max = max(views),
    iqr = IQR(views)
  ) %>%
  print(width = Inf)

cat("\n--- 2. POSIBLES EXTREMOS EN VIEWS DE REELS (Q3 + 1.5*IQR) ---\n")
reels_views %>%
  mutate(
    q3 = quantile(views, 0.75),
    iqr = IQR(views),
    limite_sup = q3 + 1.5 * iqr
  ) %>%
  filter(views > limite_sup) %>%
  select(
    post_id, publication_date, content_theme, activity_code,
    views, likes, comments_count, shares, days_since_publication, limite_sup
  ) %>%
  arrange(desc(views)) %>%
  print(width = Inf)

cat("\n--- 3. ANTIGÜEDAD GENERAL Y POR TEMÁTICA ---\n")
posts_analysis %>%
  summarise(
    n = n(),
    min_dias = min(days_since_publication),
    q1_dias = quantile(days_since_publication, 0.25),
    mediana_dias = median(days_since_publication),
    q3_dias = quantile(days_since_publication, 0.75),
    max_dias = max(days_since_publication)
  ) %>%
  print(width = Inf)

posts_analysis %>%
  group_by(content_theme) %>%
  summarise(
    n = n(),
    min_dias = min(days_since_publication),
    mediana_dias = median(days_since_publication),
    max_dias = max(days_since_publication),
    mediana_likes = mediana_segura(likes),
    .groups = "drop"
  ) %>%
  arrange(desc(n)) %>%
  print(width = Inf)

cat("\n--- 4. SENSIBILIDAD ANTE EL MÁXIMO DE VIEWS EN REELS ---\n")
reels_views %>%
  summarise(
    n_total = n(),
    media_orig = round(mean(views), 1),
    mediana_orig = round(median(views), 1),
    media_sin_max = round(mean(views[views < max(views)]), 1),
    mediana_sin_max = round(median(views[views < max(views)]), 1)
  ) %>%
  print(width = Inf)
# ==============================================================================
# Bloque 4: Cierre de publicaciones (tasas en extremos y guardado de posts_analysis)
# ==============================================================================

cat("\n--- 1. INTENSIDAD DE INTERACCIÓN EN LOS 3 POSTS EXTREMOS VS MEDIANA REELS ---\n")
posts_analysis %>%
  filter(post_id %in% c("POST028", "POST011", "POST010")) %>%
  select(
    post_id, content_theme, days_since_publication,
    views, likes, comments_count, shares,
    likes_per_view, comments_per_view, shares_per_view, interaction_observable
  ) %>%
  arrange(desc(views)) %>%
  print(width = Inf)

cat("\n--- REFERENCIA: MEDIANA DE TASAS EN EL CONJUNTO DE REELS (N = 27) ---\n")
posts_analysis %>%
  filter(format == "reel", !is.na(views)) %>%
  summarise(
    mediana_likes_view = mediana_segura(likes_per_view),
    mediana_comments_view = mediana_segura(comments_per_view),
    mediana_shares_view = mediana_segura(shares_per_view),
    mediana_interaccion = mediana_segura(interaction_observable)
  ) %>%
  print(width = Inf)

# 2. Guardar base de análisis enriquecida
saveRDS(posts_analysis, "data/clean/posts_analysis.rds")
cat("\nBase enriquecida guardada en: data/clean/posts_analysis.rds\n")