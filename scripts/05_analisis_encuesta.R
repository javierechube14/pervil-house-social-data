# ==============================================================================
# 05_analisis_encuesta.R
# Auditoria y analisis exploratorio de la encuesta a familias (PervilHouse)
# Muestra: n = 22, 33 columnas de Google Forms leidas como caracter.
# Restricciones: no borrar filas automaticamente; no usar lenguaje causal;
# no publicar celdas con n < 5 ni cruces finos con municipio; respuestas
# abiertas y auditorias con filas concretas solo en outputs/private_review/.
# ==============================================================================

library(tidyverse)

# ==============================================================================
# 1. Cargar exportacion de Google Forms desde data/raw/
# ==============================================================================
ruta_encuesta <- file.path(
  "data/raw",
  "Encuesta sobre consumo digital y participación deportiva - PERVIL HOUSE (respuestas) - Respuestas de formulario 1.csv"
)
stopifnot(file.exists(ruta_encuesta))

encuesta_raw <- read_csv(
  ruta_encuesta,
  locale = locale(encoding = "UTF-8"),
  col_types = cols(.default = col_character()),
  show_col_types = FALSE
)

stopifnot(ncol(encuesta_raw) == 33)

dir.create("outputs/tables", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/private_review", showWarnings = FALSE, recursive = TRUE)

cols_enc <- names(encuesta_raw)

# ==============================================================================
# 2. Huella de encabezados clave y codebook con alias + tipo
# ==============================================================================
normalizar_enc <- function(x) {
  x |>
    str_trim() |>
    str_to_lower() |>
    iconv(from = "UTF-8", to = "ASCII//TRANSLIT")
}

enc <- normalizar_enc(cols_enc)

stopifnot(
  str_detect(enc[2], "relacion"),
  str_detect(enc[8], "conociste"),
  str_detect(enc[27], "valoracion"),
  str_detect(enc[28], "probabilidad"),
  str_detect(enc[30], "dejado de asistir|motivo")
)

factores_esperados <- c(
  "cercania", "precio", "horarios", "recomendacion", "monitores",
  "seguridad", "variedad", "instalaciones", "ambiente social",
  "contenido en redes"
)
stopifnot(all(str_detect(enc[14:23], factores_esperados)))

codebook_encuesta <- tibble(
  idx = seq_along(cols_enc),
  columna_original = cols_enc,
  alias = c(
    "marca_temporal", "relacion", "edad_franja", "municipio", "actividad",
    "antiguedad", "frecuencia_asistencia", "como_conocio", "instagram_previo",
    "sigue_ig", "frecuencia_ig", "contenido_rec", "influencia_ig",
    "fact_cercania", "fact_precio", "fact_horarios", "fact_recomendacion",
    "fact_monitores", "fact_seguridad", "fact_variedad", "fact_instalaciones",
    "fact_ambiente", "fact_redes", "motivos_inscripcion", "expectativas",
    "aspectos_valorados", "satisfaccion_0_10", "continuidad_0_10",
    "barreras_continuidad", "motivo_abandono", "abierta_valora",
    "abierta_contenido", "abierta_mejoras"
  ),
  tipo = c(
    "fecha_hora", "categorica", "ordinal", "categorica_sensible",
    "multiseleccion", "ordinal", "ordinal", "categorica", "categorica",
    "categorica", "ordinal", "multiseleccion", "ordinal",
    rep("likert_1_5", 10),
    "multiseleccion", "ordinal", "multiseleccion", "escala_0_10",
    "escala_0_10", "multiseleccion", "categorica_condicional",
    "abierta", "abierta", "abierta"
  )
)
stopifnot(nrow(codebook_encuesta) == 33L, !anyDuplicated(codebook_encuesta$alias))
write_csv(codebook_encuesta, "outputs/tables/05_codebook_columnas.csv")

# ==============================================================================
# 3. Auditoria de NA por pregunta con denominador valido
# ==============================================================================
auditoria_na <- tibble(
  idx = seq_along(encuesta_raw),
  columna = cols_enc,
  n_total = nrow(encuesta_raw),
  n_na = map_int(encuesta_raw, ~ sum(is.na(.x) | str_trim(.x) == "")),
  n_validos = n_total - n_na,
  pct_validos = round(100 * n_validos / n_total, 1)
)
write_csv(auditoria_na, "outputs/tables/05_auditoria_na.csv")
print(auditoria_na, n = Inf)

# ==============================================================================
# 4. Revision de separadores en multiseleccion (inspeccion, no division)
# ==============================================================================
cols_multi_idx <- c(5, 12, 24, 26, 29)
cat("\n--- INSPECCION DE SEPARADORES (MULTISELECCION) ---\n")
for (i in cols_multi_idx) {
  vals <- encuesta_raw[[i]]
  vals <- vals[!is.na(vals) & str_trim(vals) != ""]
  has_comma <- any(str_detect(vals, ","))
  has_semi  <- any(str_detect(vals, ";"))
  has_nl    <- any(str_detect(vals, "\n"))
  cat(sprintf("Col %02d: coma=%s | punto_y_coma=%s | salto_linea=%s\n",
              i, has_comma, has_semi, has_nl))
}

# ==============================================================================
# 5. Posibles duplicados (revision manual, sin borrado automatico)
#    Firma orientativa y coincidencia exacta sin marca temporal.
# ==============================================================================
cols_dup_idx <- c(2L, 3L, 4L, 5L)

dups_potenciales <- encuesta_raw |>
  mutate(
    fila_export = row_number() + 1L,
    across(all_of(cols_dup_idx), ~ replace_na(str_trim(.x), ""))
  ) |>
  unite("firma_clave", all_of(cols_dup_idx), sep = " | ", remove = FALSE) |>
  add_count(firma_clave, name = "n_misma_firma") |>
  mutate(
    firma_exacta = encuesta_raw |>
      select(-1L) |>
      mutate(across(everything(), ~ replace_na(.x, "\u0001NA\u0001"))) |>
      unite("firma", everything(), sep = "\u001f") |>
      pull(firma)
  ) |>
  add_count(firma_exacta, name = "n_exacto") |>
  mutate(dup_exacto = n_exacto > 1L) |>
  filter(n_misma_firma > 1L | dup_exacto) |>
  select(fila_export, all_of(cols_dup_idx), n_misma_firma, dup_exacto, n_exacto)

write_csv(dups_potenciales, "outputs/private_review/05_duplicados_revisar.csv")
cat("\nFilas con firma coincidente:",
    nrow(dups_potenciales),
    "| Duplicados exactos:", sum(dups_potenciales$dup_exacto), "\n")

# ==============================================================================
# 6. Parseo numerico con rango y auditoria; matriz y linea recta
# ==============================================================================
parse_num_rango <- function(x, min_val, max_val, variable) {
  x_trim <- str_trim(x)
  no_vacio <- !is.na(x_trim) & x_trim != ""
  extraido <- str_extract(x_trim, "-?[0-9]+([.,][0-9]+)?")
  valor <- suppressWarnings(as.numeric(str_replace(extraido, ",", ".")))
  fuera_rango <- no_vacio & !is.na(valor) & (valor < min_val | valor > max_val)
  no_parseado <- no_vacio & is.na(valor)
  valor[fuera_rango] <- NA_real_
  list(
    valor = valor,
    auditoria = tibble(
      variable = variable,
      n_total = length(x),
      n_no_vacios = sum(no_vacio),
      n_validos = sum(!is.na(valor)),
      n_no_parseados = sum(no_parseado),
      n_fuera_rango = sum(fuera_rango)
    )
  )
}

matriz_parse <- map2(
  encuesta_raw[, 14:23],
  paste0("fact_", sprintf("%02d", 1:10)),
  ~ parse_num_rango(.x, 1, 5, .y)
)
matriz_num <- as_tibble(map(matriz_parse, "valor"))
names(matriz_num) <- paste0("fact_", sprintf("%02d", 1:10))

write_csv(
  bind_rows(map(matriz_parse, "auditoria")),
  "outputs/tables/05_auditoria_parseo_matriz.csv"
)

linea_recta <- apply(matriz_num, 1, function(fila) {
  v <- fila[!is.na(fila)]
  length(v) >= 8L && length(unique(v)) == 1L
})

cat("\n--- MATRIZ 10 FACTORES (COLS 14:23) ---\n")
cat("Filas en linea recta (>= 8/10 validos iguales):", sum(linea_recta), "\n")
if (any(linea_recta)) {
  print(tibble(fila_export = which(linea_recta) + 1L))
}

# ==============================================================================
# 7. Exportar preguntas abiertas (31:33) a carpeta privada
# ==============================================================================
abiertas_priv <- encuesta_raw |>
  mutate(id_respuesta = row_number()) |>
  select(id_respuesta, 31:33)
write_csv(abiertas_priv, "outputs/private_review/05_abiertas_sin_anonimizar.csv")
cat("\nAbiertas exportadas a outputs/private_review/05_abiertas_sin_anonimizar.csv\n")

# ==============================================================================
# 8. Estandarizacion de variables clave (sin eliminar registros)
# ==============================================================================
filas_dup_calc <- if (nrow(dups_potenciales) > 0) {
  dups_potenciales$fila_export
} else {
  integer(0)
}

sat <- parse_num_rango(encuesta_raw[[27]], 0, 10, "satisfaccion_0_10")
cont <- parse_num_rango(encuesta_raw[[28]], 0, 10, "continuidad_0_10")
write_csv(
  bind_rows(sat$auditoria, cont$auditoria),
  "outputs/tables/05_auditoria_parseo_escalas.csv"
)

encuesta_work <- encuesta_raw |>
  mutate(
    resp_id = row_number(),
    fila_export = row_number() + 1L,
    flag_firma_dup = fila_export %in% filas_dup_calc,
    flag_linea_recta = linea_recta,
    relacion = str_squish(.data[[cols_enc[2]]]),
    edad_franja = str_squish(.data[[cols_enc[3]]]),
    municipio = str_squish(.data[[cols_enc[4]]]),
    actividad_raw = .data[[cols_enc[5]]],
    como_conocio = str_squish(.data[[cols_enc[8]]]),
    sigue_ig = str_squish(.data[[cols_enc[10]]]),
    frec_ig = str_squish(.data[[cols_enc[11]]]),
    contenido_rec_raw = .data[[cols_enc[12]]],
    influencia_ig = str_squish(.data[[cols_enc[13]]]),
    expectativas = str_squish(.data[[cols_enc[25]]]),
    satisfaccion_0_10 = sat$valor,
    continuidad_0_10 = cont$valor,
    motivo_abandono = str_squish(.data[[cols_enc[30]]])
  )

encuesta_clean <- encuesta_work

# ==============================================================================
# 9. Matriz de 10 factores (cols 14:23) y sensibilidad
# ==============================================================================
nombres_factores <- paste0("fact_", sprintf("%02d", 1:10))

matriz_factores <- matriz_num |>
  mutate(resp_id = row_number(), flag_linea_recta = linea_recta)

matriz_resumen <- matriz_factores |>
  pivot_longer(
    cols = all_of(nombres_factores),
    names_to = "factor_id",
    values_to = "valor"
  ) |>
  group_by(factor_id) |>
  summarise(
    n_validos = sum(!is.na(valor)),
    mediana = median(valor, na.rm = TRUE),
    iqr = IQR(valor, na.rm = TRUE),
    media = round(mean(valor, na.rm = TRUE), 2),
    pct_4_5 = round(100 * mean(valor >= 4, na.rm = TRUE), 1),
    .groups = "drop"
  ) |>
  left_join(
    tibble(factor_id = nombres_factores, pregunta_original = cols_enc[14:23]),
    by = "factor_id"
  ) |>
  arrange(desc(mediana), desc(pct_4_5))

write_csv(matriz_resumen, "outputs/tables/05_matriz_factores_resumen.csv")

matriz_sens_sin_recta <- matriz_factores |>
  filter(!flag_linea_recta) |>
  pivot_longer(
    cols = all_of(nombres_factores),
    names_to = "factor_id",
    values_to = "valor"
  ) |>
  group_by(factor_id) |>
  summarise(
    n_validos_sens = sum(!is.na(valor)),
    mediana_sens = median(valor, na.rm = TRUE),
    media_sens = round(mean(valor, na.rm = TRUE), 2),
    pct_4_5_sens = round(100 * mean(valor >= 4, na.rm = TRUE), 1),
    .groups = "drop"
  )

write_csv(
  left_join(matriz_resumen, matriz_sens_sin_recta, by = "factor_id"),
  "outputs/tables/05_matriz_factores_sensibilidad.csv"
)

# ==============================================================================
# 10. Escalas 0-10 (satisfaccion y continuidad)
# ==============================================================================
escalas_global <- tibble(
  variable = c("satisfaccion_0_10", "continuidad_0_10"),
  n_validos = c(
    sum(!is.na(encuesta_work$satisfaccion_0_10)),
    sum(!is.na(encuesta_work$continuidad_0_10))
  ),
  mediana = c(
    median(encuesta_work$satisfaccion_0_10, na.rm = TRUE),
    median(encuesta_work$continuidad_0_10, na.rm = TRUE)
  ),
  iqr = c(
    IQR(encuesta_work$satisfaccion_0_10, na.rm = TRUE),
    IQR(encuesta_work$continuidad_0_10, na.rm = TRUE)
  ),
  min = c(
    min(encuesta_work$satisfaccion_0_10, na.rm = TRUE),
    min(encuesta_work$continuidad_0_10, na.rm = TRUE)
  ),
  max = c(
    max(encuesta_work$satisfaccion_0_10, na.rm = TRUE),
    max(encuesta_work$continuidad_0_10, na.rm = TRUE)
  )
)
write_csv(escalas_global, "outputs/tables/05_escalas_0_10_global.csv")

escalas_por_relacion_completa <- encuesta_work |>
  group_by(relacion) |>
  summarise(
    n = n(),
    mediana_satisfaccion = median(satisfaccion_0_10, na.rm = TRUE),
    iqr_satisfaccion = IQR(satisfaccion_0_10, na.rm = TRUE),
    mediana_continuidad = median(continuidad_0_10, na.rm = TRUE),
    iqr_continuidad = IQR(continuidad_0_10, na.rm = TRUE),
    .groups = "drop"
  )
write_csv(
  escalas_por_relacion_completa,
  "outputs/private_review/05_escalas_0_10_por_relacion_completa.csv"
)

escalas_por_relacion <- escalas_por_relacion_completa |>
  mutate(
    publicable = n >= 5L,
    n = if_else(publicable, n, NA_integer_),
    across(
      c(
        mediana_satisfaccion, iqr_satisfaccion,
        mediana_continuidad, iqr_continuidad
      ),
      ~ if_else(publicable, .x, NA_real_)
    ),
    nota = if_else(publicable, "", "suprimido: n < 5")
  ) |>
  select(-publicable)
write_csv(escalas_por_relacion, "outputs/tables/05_escalas_0_10_por_relacion.csv")

dist_sat <- encuesta_work |>
  filter(!is.na(satisfaccion_0_10)) |>
  count(satisfaccion_0_10, name = "n") |>
  mutate(denom = sum(n), pct = round(100 * n / denom, 1))
write_csv(dist_sat, "outputs/tables/05_dist_satisfaccion_0_10.csv")

dist_cont <- encuesta_work |>
  filter(!is.na(continuidad_0_10)) |>
  count(continuidad_0_10, name = "n") |>
  mutate(denom = sum(n), pct = round(100 * n / denom, 1))
write_csv(dist_cont, "outputs/tables/05_dist_continuidad_0_10.csv")

# ==============================================================================
# 11. Motivo de abandono (solo ex participantes)
# ==============================================================================
categorias_ex_exactas <- character(0)
if (length(categorias_ex_exactas) == 0L) {
  warning(
    "categorias_ex_exactas vacio: completar con etiqueta literal ",
    "si existen ex participantes en futuras recogidas."
  )
}

es_ex_participante <- str_squish(encuesta_work$relacion) %in%
  str_squish(categorias_ex_exactas)
n_ex <- sum(es_ex_participante)
motivo_no_vacio <- !is.na(encuesta_work$motivo_abandono) &
  str_trim(encuesta_work$motivo_abandono) != ""

auditoria_abandono <- tibble(
  n_total = nrow(encuesta_work),
  n_ex_participantes = n_ex,
  n_respuestas_col30_familias_actuales = sum(motivo_no_vacio & !es_ex_participante),
  nota = if_else(
    n_ex == 0L,
    "motivo de abandono no estimable: sin ex participantes en la muestra",
    "motivo calculado solo sobre ex participantes con respuesta valida"
  )
)
write_csv(auditoria_abandono, "outputs/tables/05_auditoria_abandono.csv")

if (n_ex == 0L) {
  abandono_subset <- tibble(
    motivo_abandono = "motivo de abandono no estimable",
    n = 0L,
    denom_ex_participantes = 0L,
    pct_sobre_ex = NA_real_
  )
} else {
  abandono_subset <- encuesta_work |>
    filter(es_ex_participante, motivo_no_vacio) |>
    count(motivo_abandono, sort = TRUE, name = "n") |>
    mutate(
      denom_ex_participantes = sum(n),
      pct_sobre_ex = round(100 * n / denom_ex_participantes, 1)
    )
}
write_csv(abandono_subset, "outputs/tables/05_motivo_abandono_subset.csv")

# ==============================================================================
# 12. Frecuencias clave con IC de Wilson (95 %)
# ==============================================================================
ic_wilson <- function(k, n, z = 1.959964) {
  p <- if_else(n > 0, k / n, NA_real_)
  den <- 1 + z^2 / n
  centro <- (p + z^2 / (2 * n)) / den
  margen <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / den
  tibble(
    ic95_inf = round(100 * pmax(0, centro - margen), 1),
    ic95_sup = round(100 * pmin(1, centro + margen), 1)
  )
}

guardar_freq <- function(df, col_sym, archivo) {
  valores <- df |> pull({{ col_sym }})
  n_total <- length(valores)
  n_na <- sum(is.na(valores) | str_trim(valores) == "")
  denom_validos <- n_total - n_na
  
  out <- df |>
    filter(!is.na({{ col_sym }}), str_trim({{ col_sym }}) != "") |>
    count({{ col_sym }}, sort = TRUE, name = "n") |>
    mutate(
      n_total = n_total,
      n_na = n_na,
      denom_validos = denom_validos,
      pct = round(100 * n / denom_validos, 1),
      publicable_ge_5 = n >= 5L
    )
  out <- bind_cols(out, ic_wilson(out$n, out$denom_validos))
  
  write_csv(out, file.path("outputs/tables", archivo))
  invisible(out)
}

guardar_freq(encuesta_work, relacion, "05_freq_relacion.csv")
guardar_freq(encuesta_work, como_conocio, "05_freq_como_conocio.csv")
guardar_freq(encuesta_work, sigue_ig, "05_freq_sigue_ig.csv")
guardar_freq(encuesta_work, influencia_ig, "05_freq_influencia_ig.csv")
guardar_freq(encuesta_work, expectativas, "05_freq_expectativas.csv")

# ==============================================================================
# 13. Triangulacion descriptiva con Instagram (ejes predefinidos)
# ==============================================================================
ruta_posts_ig <- "data/clean/posts_analysis.rds"
ruta_comms_ig <- "data/clean/comms_clean.rds"
faltan_ig <- c(ruta_posts_ig, ruta_comms_ig)[
  !file.exists(c(ruta_posts_ig, ruta_comms_ig))
]

if (length(faltan_ig) > 0L) {
  warning(
    "Triangulacion no ejecutada; faltan: ",
    paste(faltan_ig, collapse = ", ")
  )
} else {
  posts_ig <- readRDS(ruta_posts_ig)
  comms_ig <- readRDS(ruta_comms_ig)
  
  stopifnot("content_theme" %in% names(posts_ig), "intent_signal" %in% names(comms_ig))
  
  triang_temas <- tibble(
    fuente = c("instagram_posts", "instagram_comments"),
    n_unidades = c(nrow(posts_ig), nrow(comms_ig))
  )
  write_csv(triang_temas, "outputs/tables/05_triang_unidades_ig.csv")
  
  ig_themes <- posts_ig |>
    count(content_theme, sort = TRUE, name = "n_posts") |>
    mutate(pct_posts = round(100 * n_posts / sum(n_posts), 1))
  write_csv(ig_themes, "outputs/tables/05_triang_ig_themes.csv")
  
  ig_intents <- comms_ig |>
    count(intent_signal, sort = TRUE, name = "n_comms") |>
    mutate(pct_comms = round(100 * n_comms / sum(n_comms), 1))
  write_csv(ig_intents, "outputs/tables/05_triang_ig_intents.csv")
}

# ==============================================================================
# 14. Valores unicos literales de multiseleccion (auditoria previa)
# ==============================================================================
cols_multi_map <- tibble(
  idx = c(5L, 12L, 24L, 26L, 29L),
  alias = c(
    "actividad", "contenido_rec", "motivos_inscripcion",
    "aspectos_valorados", "barreras_continuidad"
  )
)

valores_unicos_multi <- map_dfr(seq_len(nrow(cols_multi_map)), function(k) {
  i <- cols_multi_map$idx[k]
  valores <- encuesta_raw[[i]]
  validos <- !is.na(valores) & str_trim(valores) != ""
  
  tibble(valor_literal = str_trim(valores[validos])) |>
    count(valor_literal, sort = TRUE, name = "n_respuestas") |>
    mutate(
      idx = i,
      alias = cols_multi_map$alias[k],
      pregunta_original = cols_enc[i],
      denom_validos = sum(validos),
      n_na = sum(!validos),
      pct_combinacion = round(100 * n_respuestas / denom_validos, 1),
      .before = valor_literal
    )
})

write_csv(
  valores_unicos_multi,
  "outputs/private_review/05_multi_valores_unicos_revisar.csv"
)
cat("\nValores unicos de multiseleccion exportados:",
    nrow(valores_unicos_multi), "filas\n")

sessionInfo()
