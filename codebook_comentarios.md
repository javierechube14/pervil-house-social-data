# Codebook de comentarios de Instagram — PervilHouse

Corpus: 448 comentarios codificados de 33 publicaciones con comentarios
(de 35 analizadas). Unidad de análisis: comentario observado, no usuario
único. Fichero de trabajo: `data/processed/instagram_comments_coded.csv`
(no se publica el texto literal de los comentarios).

> Definiciones reconstruidas el 29 de diciembre de 2026 a partir de las
> categorías del fichero codificado y validadas ese día por la persona que
> codificó, al no existir un codebook previo.

## Variables

| Variable | Descripción |
|---|---|
| `comment_id` | Identificador del comentario en el corpus. |
| `post_id` | Identificador de la publicación a la que pertenece. |
| `comment_type` | Función principal del comentario. |
| `sentiment` | Tono general del comentario. |
| `intent_signal` | Señal operativa de intención. |
| `theme` | Tema al que remite el comentario. |
| `conversion_signal` | 1 si hay señal de intención; 0 en caso contrario. No mide inscripciones. |
| `coded_text` | Texto del comentario tal como se codificó. No publicable. |
| `coding_confidence` | Confianza autoevaluada de la codificación, de 1 (baja) a 3 (máxima). |

## comment_type

| Valor | n | Definición |
|---|---:|---|
| `praise` | 129 | Elogio o valoración positiva explícita de la actividad, el equipo o la experiencia. |
| `reaction` | 113 | Reacción breve o emoji sin contenido proposicional claro. |
| `keyword_cta` | 100 | Respuesta con la palabra clave solicitada en la publicación. |
| `other` | 63 | No encaja en las categorías anteriores. |
| `question` | 41 | Pregunta directa dirigida a la cuenta. |
| `tag_friend` | 2 | Etiqueta a otra persona sin otro contenido relevante. |

## intent_signal

| Valor | n | Definición |
|---|---:|---|
| `none` | 298 | Sin señal de intención operativa. |
| `info_request` | 138 | Solicita información práctica o responde a la palabra clave para recibirla. |
| `continuity_intent` | 12 | Expresa intención de continuar, repetir o incorporarse. |

`conversion_signal = 1` equivale a `intent_signal` en
{`info_request`, `continuity_intent`} (150 casos). Es una señal declarada
en comentarios, no una inscripción confirmada.

## sentiment

| Valor | n |
|---|---:|
| `positive` | 294 |
| `neutral` | 147 |
| `negative` | 7 |

## theme

| Valor | n | Definición |
|---|---:|---|
| `fun_atmosphere` | 211 | Ambiente lúdico, humor o buen rollo de la actividad. |
| `other` | 161 | Sin tema identificable o petición puntual sin tema propio. |
| `community` | 70 | Comunidad, grupo o pertenencia. |
| `summer_campus` | 6 | Campus de verano. |

## coding_confidence

| Valor | n |
|---|---:|
| 3 (máxima) | 295 |
| 2 (media) | 58 |
| 1 (baja) | 95 |

Es confianza autoevaluada, no fiabilidad entre codificadores. El informe
incluye sensibilidad restringiendo el corpus a confianza máxima (n = 295).

## Reglas de codificación

- Si un comentario encaja en dos tipos, se asigna el que mejor encaja
  (categoría dominante); cada comentario recibe un solo `comment_type`.
- Todo `keyword_cta` se codifica como `info_request`: en los vídeos se
  pedía comentar una palabra clave a cambio de recibir más información,
  así que la respuesta expresa esa solicitud (100/100 en el corpus).
- Codificación realizada por una sola persona, sin revisión por una
  segunda; por eso `coding_confidence` es autoevaluada y no hay medida de
  fiabilidad entre codificadores.
