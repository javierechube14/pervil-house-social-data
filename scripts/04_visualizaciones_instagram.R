# ==============================================================================
# 04_visualizaciones_instagram.R
# Visualizaciones clave de publicaciones y comentarios para PervilHouse
# ==============================================================================

library(tidyverse)
library(scales)

# 1. Cargar bases limpias y enriquecidas
posts <- readRDS("data/clean/posts_analysis.rds")
comms <- readRDS("data/clean/comms_clean.rds")

dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)

# 2. Tabla agregada por publicación con comentarios codificados (n = 33)
meses_es <- c("ene", "feb", "mar", "abr", "may", "jun", "jul", "ago", "sep", "oct", "nov", "dic")

resumen_posts_comentarios <- comms %>%
  group_by(post_id) %>%
  summarise(
    n_comentarios = n(),
    n_info = sum(intent_signal == "info_request"),
    n_continuity = sum(intent_signal == "continuity_intent"),
    n_intencion = sum(intent_signal != "none"),
    pct_info = n_info / n_comentarios * 100,
    pct_intencion = n_intencion / n_comentarios * 100,
    .groups = "drop"
  ) %>%
  left_join(
    posts %>% select(post_id, publication_date, format, content_theme, cta_present, practical_info),
    by = "post_id"
  ) %>%
  mutate(
    fecha_corta = paste0(day(publication_date), " ", meses_es[month(publication_date)]),
    etiqueta_empresa = paste0(fecha_corta, " (", str_to_title(content_theme), ")"),
    cta = factor(cta_present, levels = c(0, 1), labels = c("Sin CTA (n = 8)", "Con CTA (n = 25)")),
    info_practica = factor(practical_info, levels = c(0, 1), labels = c("Sin info práctica", "Con info práctica"))
  )

cat("Publicaciones con comentarios incorporadas:", nrow(resumen_posts_comentarios), "\n")
print(summary(resumen_posts_comentarios$pct_intencion))

# Tema base limpio y sin recortes
tema_informe <- theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10, color = "#4A5568"),
    plot.title.position = "plot",
    legend.position = "top",
    legend.box = "horizontal",
    plot.margin = margin(10, 18, 10, 10)
  )

# ==============================================================================
# GRÁFICO 1: ¿Qué función cumplen los comentarios? (Unidad: comentario, n = 448)
# ==============================================================================
etiquetas_tipo <- c(
  "praise" = "Elogio",
  "reaction" = "Reacción / emoji",
  "keyword_cta" = "Respuesta a CTA",
  "other" = "Otros comentarios",
  "question" = "Pregunta directa",
  "tag_friend" = "Etiqueta a amigo"
)

datos_g1 <- comms %>%
  count(comment_type, intent_signal) %>%
  group_by(comment_type) %>%
  mutate(
    total_tipo = sum(n),
    porcentaje = n / total_tipo * 100
  ) %>%
  ungroup() %>%
  mutate(
    tipo_label = paste0(etiquetas_tipo[comment_type], " (n=", total_tipo, ")"),
    intent_label = factor(
      intent_signal,
      levels = c("info_request", "continuity_intent", "none"),
      labels = c("Solicitud de info", "Continuidad", "Sin señal operativa")
    )
  )

g1 <- ggplot(datos_g1, aes(x = porcentaje, y = fct_reorder(tipo_label, total_tipo), fill = intent_label)) +
  geom_col(width = 0.68) +
  scale_x_continuous(labels = function(x) paste0(round(x), "%"), expand = expansion(mult = c(0, 0.02))) +
  scale_fill_manual(values = c(
    "Solicitud de info" = "#1B4965",
    "Continuidad" = "#5FA8D3",
    "Sin señal operativa" = "#D9E2EC"
  )) +
  labs(
    title = "Función de los comentarios según su tipo",
    subtitle = "Señales de intención dentro de cada categoría (n = 448 comentarios)",
    x = "Porcentaje dentro de cada tipo",
    y = NULL,
    fill = NULL
  ) +
  tema_informe

print(g1)
ggsave("outputs/figures/g1_funcion_comentarios.png", g1, width = 9, height = 5, dpi = 300, bg = "white")

# ==============================================================================
# GRÁFICO 2: ¿Las publicaciones con CTA concentran más intención? (n = 33 posts)
# ==============================================================================
set.seed(123)
g2 <- ggplot(resumen_posts_comentarios, aes(x = cta, y = pct_intencion)) +
  geom_boxplot(width = 0.4, fill = "#CAE9FF", color = "#1B4965", alpha = 0.45, outlier.shape = NA) +
  geom_jitter(width = 0.09, height = 0, size = 2.6, alpha = 0.8, color = "#1B4965") +
  scale_y_continuous(labels = function(x) paste0(round(x), "%"), limits = c(0, 106)) +
  labs(
    title = "Mayor proporción de intención en posts con CTA",
    subtitle = "Cada punto es una publicación con comentarios (n = 33); línea = mediana",
    x = NULL,
    y = "Comentarios con señal de intención (%)"
  ) +
  tema_informe +
  theme(legend.position = "none")

print(g2)
ggsave("outputs/figures/g2_cta_intencion_posts.png", g2, width = 8, height = 5, dpi = 300, bg = "white")

# ==============================================================================
# GRÁFICO 3: Top 5 publicaciones que concentran consultas informativas
# ==============================================================================
total_info <- sum(comms$intent_signal == "info_request")

top_info_posts <- resumen_posts_comentarios %>%
  arrange(desc(n_info)) %>%
  slice_head(n = 5) %>%
  mutate(
    pct_sobre_total_info = n_info / total_info * 100,
    etiqueta_barra = paste0(n_info, " (", round(pct_sobre_total_info, 1), "%)"),
    etiqueta_eje = paste0(fecha_corta, " · ", str_to_title(format))
  )

g3 <- ggplot(top_info_posts, aes(x = n_info, y = fct_reorder(etiqueta_eje, n_info))) +
  geom_col(width = 0.58, fill = "#1B4965") +
  geom_text(aes(label = etiqueta_barra), hjust = -0.12, size = 3.6, fontface = "bold", color = "#1B4965") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.36))) +
  labs(
    title = "5 publicaciones concentran el 73,9 % de consultas",
    subtitle = "Solicitudes de información por publicación y peso sobre n = 138",
    x = "Número de solicitudes de información",
    y = "Fecha y formato"
  ) +
  tema_informe +
  theme(legend.position = "none")

print(g3)
ggsave("outputs/figures/g3_top5_consultas.png", g3, width = 8.5, height = 4.8, dpi = 300, bg = "white")

cat("\n--- TABLA DE APOYO GRÁFICO 3 (TOP 5 CONSULTAS) ---\n")
top_info_posts %>%
  select(post_id, publication_date, format, content_theme, cta_present, practical_info, n_comentarios, n_info, pct_sobre_total_info) %>%
  print(width = Inf)

# ==============================================================================
# GRÁFICO 4: Volumen de comentarios frente a solicitudes informativas (n = 33)
# ==============================================================================
etiquetas_g4 <- resumen_posts_comentarios %>%
  filter(post_id %in% c("POST028", "POST024", "POST010", "POST011", "POST031", "POST017", "POST020")) %>%
  mutate(
    dx = case_when(
      post_id == "POST017" ~ 0,
      post_id == "POST010" ~ 4.0,
      post_id == "POST020" ~ -5.5,
      post_id == "POST011" ~ 6.5,
      post_id == "POST031" ~ 6.5,
      post_id == "POST024" ~ 0,
      post_id == "POST028" ~ 0,
      TRUE ~ 0
    ),
    dy = case_when(
      post_id == "POST017" ~ 5.0,
      post_id == "POST010" ~ 5.5,
      post_id == "POST020" ~ 4.5,
      post_id == "POST011" ~ 1.5,
      post_id == "POST031" ~ -6.5,
      post_id == "POST024" ~ 8.5,
      post_id == "POST028" ~ 4.5,
      TRUE ~ 4.0
    )
  )

g4 <- ggplot(
  resumen_posts_comentarios,
  aes(x = n_comentarios, y = pct_info, shape = cta, color = info_practica)
) +
  geom_point(size = 3.2, alpha = 0.85) +
  geom_segment(
    data = etiquetas_g4 %>% filter(post_id %in% c("POST010", "POST011", "POST031", "POST020", "POST024")),
    aes(x = n_comentarios, y = pct_info, xend = n_comentarios + dx, yend = pct_info + dy),
    inherit.aes = FALSE,
    color = "#94A3B8",
    linewidth = 0.4
  ) +
  geom_text(
    data = etiquetas_g4,
    aes(x = n_comentarios + dx, y = pct_info + dy, label = etiqueta_empresa),
    size = 2.85,
    fontface = "bold",
    color = "#1E293B",
    show.legend = FALSE
  ) +
  scale_y_continuous(labels = function(x) paste0(round(x), "%"), limits = c(-4, 108)) +
  scale_x_continuous(expand = expansion(mult = c(0.05, 0.18))) +
  scale_color_manual(values = c("Sin info práctica" = "#D97706", "Con info práctica" = "#1B4965")) +
  labs(
    title = "Más comentarios no implican siempre más consultas",
    subtitle = "Volumen de comentarios frente a % de solicitudes de información (n = 33 posts)",
    x = "Número de comentarios codificados",
    y = "Comentarios con solicitud de información (%)",
    shape = "CTA",
    color = "Info práctica"
  ) +
  tema_informe

print(g4)
ggsave("outputs/figures/g4_comentarios_vs_consultas.png", g4, width = 9.5, height = 5.8, dpi = 300, bg = "white")
# ==============================================================================
# GRÁFICO 0: Distribución de visualizaciones en reels (n = 27) y picos destacados
# ==============================================================================
reels_plot <- posts %>%
  filter(format == "reel", !is.na(views)) %>%
  mutate(
    fecha_corta = paste0(day(publication_date), " ", meses_es[month(publication_date)]),
    destacado = if_else(post_id %in% c("POST028", "POST011", "POST010"), "Pico destacado", "Resto de reels"),
    etiqueta_pico = if_else(
      post_id %in% c("POST028", "POST011", "POST010"),
      paste0(fecha_corta, " (", str_to_title(content_theme), "): ", format(views, big.mark = "."), " views"),
      NA_character_
    )
  )

mediana_v <- median(reels_plot$views)
media_v <- mean(reels_plot$views)

set.seed(42)
g0 <- ggplot(reels_plot, aes(x = views, y = 0)) +
  geom_boxplot(width = 0.28, fill = "#CAE9FF", color = "#1B4965", alpha = 0.45, outlier.shape = NA) +
  geom_jitter(aes(color = destacado), width = 0, height = 0.08, size = 3, alpha = 0.9) +
  geom_vline(xintercept = media_v, linetype = "dashed", color = "#D97706", linewidth = 0.8) +
  annotate(
    "text", x = media_v + 6000, y = 0.23,
    label = paste0("Media: ", format(round(media_v), big.mark = "."), "\n(condicionada por picos)"),
    hjust = 0, size = 3.1, color = "#B45309", fontface = "bold"
  ) +
  annotate(
    "text", x = mediana_v, y = -0.22,
    label = paste0("Mediana: ", format(round(mediana_v), big.mark = ".")),
    hjust = 0.5, size = 3.1, color = "#1B4965", fontface = "bold"
  ) +
  geom_text(
    data = reels_plot %>% filter(!is.na(etiqueta_pico)),
    aes(label = etiqueta_pico, y = c(0.13, -0.14, 0.14)),
    hjust = -0.05, size = 2.9, fontface = "bold", color = "#1E293B"
  ) +
  scale_x_continuous(
    labels = function(x) format(x, big.mark = "."),
    limits = c(0, 345000),
    breaks = seq(0, 300000, by = 50000)
  ) +
  scale_y_continuous(limits = c(-0.32, 0.32)) +
  scale_color_manual(values = c("Pico destacado" = "#D97706", "Resto de reels" = "#1B4965")) +
  labs(
    title = "Alcance muy desigual en reels: tres picos elevan el promedio",
    subtitle = "Visualizaciones acumuladas en reels con dato disponible (n = 27); cada punto = 1 reel",
    x = "Visualizaciones acumuladas",
    y = NULL,
    color = NULL
  ) +
  tema_informe +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank()
  )

print(g0)
ggsave("outputs/figures/g0_distribucion_reels.png", g0, width = 9.5, height = 4.6, dpi = 300, bg = "white")
# ==============================================================================
# GRÁFICO 0: Distribución de visualizaciones en reels (n = 27) y picos destacados
# ==============================================================================
library(tidyverse)

if (!exists("posts")) {
  posts <- readRDS("data/clean/posts_analysis.rds")
}

if (!exists("meses_es")) {
  meses_es <- c("ene", "feb", "mar", "abr", "may", "jun", "jul", "ago", "sep", "oct", "nov", "dic")
}

if (!exists("tema_informe")) {
  tema_informe <- theme_minimal(base_size = 11) +
    theme(
      plot.title = element_text(face = "bold", size = 13),
      plot.subtitle = element_text(size = 10, color = "#4A5568"),
      plot.title.position = "plot",
      legend.position = "top",
      legend.box = "horizontal",
      plot.margin = margin(10, 18, 10, 10)
    )
}

reels_plot <- posts %>%
  filter(format == "reel", !is.na(views)) %>%
  mutate(
    fecha_corta = paste0(day(publication_date), " ", meses_es[month(publication_date)]),
    destacado = if_else(post_id %in% c("POST028", "POST011", "POST010"), "Pico destacado", "Resto de reels"),
    etiqueta_pico = if_else(
      post_id %in% c("POST028", "POST011", "POST010"),
      paste0(fecha_corta, " (", str_to_title(content_theme), "): ", format(views, big.mark = "."), " views"),
      NA_character_
    )
  )

mediana_v <- median(reels_plot$views)
media_v <- mean(reels_plot$views)

set.seed(42)
g0 <- ggplot(reels_plot, aes(x = views, y = 0)) +
  geom_boxplot(width = 0.28, fill = "#CAE9FF", color = "#1B4965", alpha = 0.45, outlier.shape = NA) +
  geom_jitter(aes(color = destacado), width = 0, height = 0.08, size = 3, alpha = 0.9) +
  geom_vline(xintercept = media_v, linetype = "dashed", color = "#D97706", linewidth = 0.8) +
  annotate(
    "text", x = media_v + 6000, y = 0.23,
    label = paste0("Media: ", format(round(media_v), big.mark = "."), "\n(condicionada por picos)"),
    hjust = 0, size = 3.1, color = "#B45309", fontface = "bold"
  ) +
  annotate(
    "text", x = mediana_v, y = -0.22,
    label = paste0("Mediana: ", format(round(mediana_v), big.mark = ".")),
    hjust = 0.5, size = 3.1, color = "#1B4965", fontface = "bold"
  ) +
  geom_text(
    data = reels_plot %>% filter(!is.na(etiqueta_pico)),
    aes(label = etiqueta_pico, y = c(0.13, -0.14, 0.14)),
    hjust = -0.05, size = 2.9, fontface = "bold", color = "#1E293B"
  ) +
  scale_x_continuous(
    labels = function(x) format(x, big.mark = "."),
    limits = c(0, 345000),
    breaks = seq(0, 300000, by = 50000)
  ) +
  scale_y_continuous(limits = c(-0.32, 0.32)) +
  scale_color_manual(values = c("Pico destacado" = "#D97706", "Resto de reels" = "#1B4965")) +
  labs(
    title = "Alcance muy desigual en reels: tres picos elevan el promedio",
    subtitle = "Visualizaciones acumuladas en reels con dato disponible (n = 27); cada punto = 1 reel",
    x = "Visualizaciones acumuladas",
    y = NULL,
    color = NULL
  ) +
  tema_informe +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank()
  )

print(g0)
ggsave("outputs/figures/g0_distribucion_reels.png", g0, width = 9.5, height = 4.6, dpi = 300, bg = "white")