# 04_build_pdf.R ----------------------------------------------------------
# Genera el PDF de entrega (5 páginas A4) con EDA, descripción de los
# modelos, tabla de resultados y análisis. Cada página se compone con
# `arrangeGrob` y los altos se especifican en líneas/cm para evitar que
# el texto se solape con las figuras.

.find_setup <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  m <- grep("^--file=", args)
  here <- if (length(m)) dirname(normalizePath(sub("^--file=", "", args[m]))) else getwd()
  file.path(here, "00_setup.R")
}
source(.find_setup())

suppressPackageStartupMessages({
  library(png)
  library(grid)
  library(gridExtra)
})

OUT_PDF <- file.path(ROOT, "informe_glass.pdf")
PAGE_W <- 8.27
PAGE_H <- 11.69
MARGIN <- 0.6  # pulgadas

# ---- Helpers ------------------------------------------------------------

# Lee un PNG y devuelve un rasterGrob fijado a un ancho dado en cm,
# manteniendo el aspect ratio original. También devuelve el alto resultante
# (en cm) para que la página pueda dimensionar la celda correctamente.
img_block <- function(path, width_cm = 17) {
  img <- readPNG(path)
  ar <- ncol(img) / nrow(img)
  height_cm <- width_cm / ar
  grob <- rasterGrob(img, interpolate = TRUE,
                     width = unit(width_cm, "cm"),
                     height = unit(height_cm, "cm"))
  list(grob = grob, height_cm = height_cm)
}

# Compatibilidad con código anterior.
read_png_grob <- function(path, width_cm = 17) img_block(path, width_cm)$grob

paragraph_grob <- function(text, width = 95, fontsize = 9.5, lineheight = 1.2,
                           fontface = "plain", col = "black") {
  wrapped <- paste(strwrap(text, width = width), collapse = "\n")
  textGrob(wrapped, x = 0, y = 1, just = c("left", "top"),
           gp = gpar(fontsize = fontsize, fontface = fontface,
                     lineheight = lineheight, col = col))
}

heading_grob <- function(text, fontsize = 12) {
  textGrob(text, x = 0, y = 1, just = c("left", "top"),
           gp = gpar(fontsize = fontsize, fontface = "bold"))
}

caption_grob <- function(text, width = 110) {
  paragraph_grob(text, width = width, fontsize = 8.5,
                 fontface = "italic", col = "grey25")
}

# Estima el alto en cm de un texto justificado a un ancho dado.
# Añadimos un margen de seguridad para que la primera línea, anclada
# en el baseline, no rebose hacia arriba ni el bloque colisione con
# el siguiente cuando la celda termina justo en su última línea.
text_height_cm <- function(text, width = 95, fontsize = 9.5, lineheight = 1.2) {
  n_lines <- length(strwrap(text, width = width))
  n_lines * fontsize * lineheight * 0.0353 + 0.45
}

# ---- Datos --------------------------------------------------------------

summary_wide <- read.csv(file.path(RES_DIR, "summary.csv"), check.names = FALSE)
summary_wide <- summary_wide[, c("model", "Accuracy", "Kappa",
                                 "Mean_Balanced_Accuracy", "Mean_F1")]
names(summary_wide) <- c("Modelo", "Accuracy", "Kappa",
                         "Balanced acc.", "F1 macro")

# ---- Estilo de la tabla -------------------------------------------------

results_theme <- ttheme_minimal(
  base_size = 9,
  core = list(fg_params = list(hjust = 0.5, x = 0.5),
              bg_params = list(fill = c("grey97", "white"))),
  colhead = list(fg_params = list(fontface = "bold", col = "white"),
                 bg_params = list(fill = "#3a3a3a", col = NA),
                 padding = unit(c(4, 4), "mm")))

results_table <- tableGrob(summary_wide, rows = NULL, theme = results_theme)

# ---- Apertura del dispositivo PDF --------------------------------------

cairo_pdf(OUT_PDF, width = PAGE_W, height = PAGE_H, onefile = TRUE)

# ---- Función para dibujar una página con bloques apilados --------------
# blocks: lista de grobs. heights: vector de alturas en cm; usar NA para
# dar espacio elástico que se reparte entre los bloques marcados.
draw_page <- function(blocks, heights) {
  grid.newpage()
  pushViewport(viewport(x = MARGIN, y = MARGIN,
                        width = PAGE_W - 2 * MARGIN,
                        height = PAGE_H - 2 * MARGIN,
                        just = c("left", "bottom"),
                        default.units = "inches"))
  # Añadimos un bloque elástico al final para empujar el contenido hacia
  # arriba y que el espacio sobrante quede abajo.
  blocks <- c(blocks, list(nullGrob()))
  heights <- c(heights, NA)
  unit_h <- do.call(unit.c, lapply(seq_along(heights), function(i) {
    if (is.na(heights[i])) unit(1, "null") else unit(heights[i], "cm")
  }))
  pushViewport(viewport(layout = grid.layout(length(blocks), 1, heights = unit_h)))
  for (i in seq_along(blocks)) {
    pushViewport(viewport(layout.pos.row = i, layout.pos.col = 1, clip = "off"))
    grid.draw(blocks[[i]])
    popViewport()
  }
  popViewport(2)
}

# Espacio en blanco vertical
spacer <- function() nullGrob()

# ============ Página 1: portada + intro + EDA texto + figura =============

title <- textGrob(
  "Comparación de modelos de aprendizaje sobre Glass Identification",
  x = 0, y = 1, just = c("left", "top"),
  gp = gpar(fontsize = 16, fontface = "bold"))

subtitle <- textGrob(
  "Trabajo de Ciencia de Datos · MUIIA · UIMP · Daniel Martín Pérez",
  x = 0, y = 1, just = c("left", "top"),
  gp = gpar(fontsize = 10.5, col = "grey30"))

intro_text <- paste(
  "El objetivo es comparar siete configuraciones de tres familias de modelos sobre el dataset",
  "Glass Identification de UCI: OneR, kNN con tres variantes (k=1, k=3 con voto uniforme y",
  "k=3 con voto ponderado por la inversa de la distancia) y un perceptrón multicapa de una",
  "capa oculta con 3, 5 y 7 neuronas. Toda la experimentación se realiza con el paquete caret",
  "de R, usando 10-fold cross-validation repetida tres veces (30 estimaciones por modelo) con",
  "los mismos folds para todos, lo que permite una comparación pareada honesta.")

eda_text1 <- paste(
  "El dataset contiene 214 muestras y nueve atributos numéricos: el índice de refracción (RI)",
  "y el porcentaje en peso de los óxidos de Na, Mg, Al, Si, K, Ca, Ba y Fe. La etiqueta toma",
  "seis valores (1, 2, 3, 5, 6, 7) que corresponden a tipos de cristal y no presenta valores",
  "ausentes. La variable objetivo está fuertemente desequilibrada: las dos clases mayoritarias",
  "(1 y 2) concentran 146 de las 214 muestras (68 %), mientras que la clase 6 sólo tiene 9.",
  "Este desequilibrio condiciona la elección de métricas: la accuracy global por sí sola es",
  "engañosa y se complementa con kappa de Cohen, balanced accuracy macro y F1 macro, que",
  "penalizan los modelos que ignoran las clases minoritarias.")

intro_grob <- paragraph_grob(intro_text, width = 95)
eda_h_grob <- heading_grob("1. Análisis exploratorio")
eda_text1_grob <- paragraph_grob(eda_text1, width = 95)

class_blk <- img_block(file.path(FIG_DIR, "class_distribution.png"), width_cm = 15)

draw_page(
  list(title, subtitle, spacer(), intro_grob, spacer(),
       eda_h_grob, eda_text1_grob, spacer(), class_blk$grob,
       caption_grob("Figura 1. Distribución de la variable objetivo en el dataset Glass.")),
  heights = c(
    1.0,
    0.7,
    0.3,
    text_height_cm(intro_text) + 0.2,
    0.3,
    0.7,
    text_height_cm(eda_text1) + 0.2,
    0.4,
    class_blk$height_cm,
    1.0
  )
)

# ============ Página 2: EDA boxplots + correlación =======================

eda_text2 <- paste(
  "Los boxplots por tipo (Figura 2) muestran que ningún atributo separa por sí solo todas las",
  "clases, pero varios son claramente discriminantes: el Mg es alto en ventanas y nulo en",
  "envases y faros; el Ba sólo aparece en faros; K y Fe están concentrados en cero salvo en",
  "algunos tipos. Esto anticipa que OneR podrá distinguir las clases mayoritarias pero",
  "ignorará las minoritarias.")

eda_text3 <- paste(
  "La matriz de correlación (Figura 3) muestra dependencias importantes: RI con Ca (r ≈ 0,81)",
  "y RI con Si (–0,54), coherentes con la química del vidrio. Como kNN se ve afectado por la",
  "escala, todos los modelos sensibles incluyen centrado y escalado dentro del Pipeline de",
  "caret, asegurando que la normalización se ajusta sólo al fold de entrenamiento.")

box_blk <- img_block(file.path(FIG_DIR, "boxplots.png"), width_cm = 13)
cor_blk <- img_block(file.path(FIG_DIR, "correlation.png"), width_cm = 9.5)

draw_page(
  list(
    heading_grob("1.1 Distribución condicionada por clase"),
    paragraph_grob(eda_text2, width = 95),
    box_blk$grob,
    caption_grob("Figura 2. Distribución de cada variable por tipo de cristal."),
    spacer(),
    heading_grob("1.2 Estructura de correlaciones y escala"),
    paragraph_grob(eda_text3, width = 95),
    cor_blk$grob,
    caption_grob("Figura 3. Matriz de correlación de las variables predictoras.")
  ),
  heights = c(
    0.7,
    text_height_cm(eda_text2) + 0.2,
    box_blk$height_cm,
    0.6,
    0.3,
    0.7,
    text_height_cm(eda_text3) + 0.2,
    cor_blk$height_cm,
    0.6
  )
)

# ============ Página 3: descripción modelos + tabla resultados ===========

models_text <- paste(
  "OneR (Holte, 1993) construye una regla a partir de un único atributo: lo discretiza en",
  "buckets supervisados y asigna a cada bucket la clase mayoritaria; se incluye como línea base",
  "interpretable. Las tres configuraciones de kNN comparten el preprocesamiento de centrado y",
  "escalado y se diferencian en el número de vecinos y la forma de combinarlos: k=1 (decisión",
  "por el vecino más próximo), k=3 con voto uniforme y k=3 con voto ponderado por la inversa",
  "de la distancia (kernel 'inv' del paquete kknn). Las tres redes neuronales son perceptrones",
  "de una capa oculta entrenados con nnet, con 3, 5 y 7 neuronas, decay=0 y máximo 500",
  "iteraciones. La validación se hace con trainControl(method='repeatedcv', number=10,",
  "repeats=3) y los mismos índices (createMultiFolds) para los siete modelos, lo que garantiza",
  "una comparación pareada.")

metrics_text <- paste(
  "Se reportan cuatro métricas agregadas sobre las 30 estimaciones, en formato media ± sd:",
  "Accuracy global, Kappa de Cohen, Balanced Accuracy macro y F1 macro. Las dos últimas se",
  "calculan a mano fold a fold a partir de la matriz de confusión, sustituyendo por 0 los",
  "F1/Bacc no definidos (clases sin predicciones), siguiendo la convención zero_division=0.")

draw_page(
  list(
    heading_grob("2. Modelos y diseño experimental"),
    paragraph_grob(models_text, width = 95),
    spacer(),
    heading_grob("2.1 Métricas"),
    paragraph_grob(metrics_text, width = 95),
    spacer(),
    heading_grob("3. Resultados"),
    spacer(),
    results_table,
    caption_grob("Tabla 1. Rendimiento de los siete modelos (media ± sd sobre 30 estimaciones de 10-fold CV repetida).")
  ),
  heights = c(
    0.7,
    text_height_cm(models_text) + 0.3,
    0.3,
    0.7,
    text_height_cm(metrics_text) + 0.2,
    0.5,
    0.7,
    0.3,
    6.5,
    1.0
  )
)

# ============ Página 4: gráficos comparativos ============================

bars_blk <- img_block(file.path(FIG_DIR, "metrics_bars.png"), width_cm = 17)
box_blk2 <- img_block(file.path(FIG_DIR, "metrics_boxplots.png"), width_cm = 17)

cap1 <- paste(
  "Figura 4. Media de cada métrica con barras de ±1 sd. kNN domina en accuracy y kappa;",
  "la balanced accuracy iguala las tres variantes de kNN con la MLP de 7 neuronas.")
cap2 <- paste(
  "Figura 5. Distribución por fold. La varianza es alta en todos los modelos por el tamaño",
  "reducido del dataset y la presencia de clases con muy pocas muestras. OneR, además de ser",
  "el peor en media, es el de menor dispersión, signo de que está saturado.")

draw_page(
  list(
    heading_grob("3.1 Comparativa visual"),
    bars_blk$grob,
    caption_grob(cap1),
    spacer(),
    box_blk2$grob,
    caption_grob(cap2)
  ),
  heights = c(
    0.7,
    bars_blk$height_cm,
    0.9,
    0.4,
    box_blk2$height_cm,
    1.0
  )
)

# ============ Página 5: análisis y conclusiones ==========================

an_text1 <- paste(
  "OneR es claramente el peor de los siete modelos. Con accuracy 0,43 y kappa 0,18 se queda muy",
  "cerca de un clasificador trivial: como sólo usa una variable, la regla óptima sobre Glass",
  "acaba siendo del estilo 'si Mg > umbral entonces clase 2, si no clase 1', lo que sirve para",
  "discriminar a grandes rasgos los dos tipos mayoritarios pero ignora por completo las clases",
  "pequeñas. Su balanced accuracy (0,56) está bastante por encima de la accuracy porque la",
  "métrica macro premia incluso aciertos parciales, pero el F1 macro (0,22) deja claro que las",
  "clases minoritarias quedan sistemáticamente sin predecir.")

an_text2 <- paste(
  "Las tres variantes de kNN son las grandes ganadoras y están extraordinariamente cerca entre",
  "sí: 0,693, 0,690 y 0,695 de accuracy para k=1, k=3 uniforme y k=3 ponderado, respectivamente.",
  "El voto ponderado por la inversa de la distancia mejora levemente al k=3 uniforme y supera",
  "marginalmente al k=1, recuperando lo mejor de cada uno: la sensibilidad al vecino más cercano",
  "y la robustez al ruido del promedio sobre tres vecinos. La balanced accuracy favorece al k=1",
  "(0,78), lo cual es coherente: el k=1 etiqueta las clases minoritarias siempre que aparece un",
  "ejemplo cercano, mientras que k=3 puede 'ahogarlas' bajo el voto de los vecinos mayoritarios.")

an_text3 <- paste(
  "Los perceptrones multicapa siguen una tendencia monótona con el número de neuronas: 3 → 0,610,",
  "5 → 0,617 y 7 → 0,647 de accuracy. La capa con 7 neuronas se acerca a kNN en balanced accuracy",
  "(0,76), pero todavía a unos cinco puntos del mejor kNN en accuracy global. La causa es",
  "principalmente la cantidad de datos: 214 muestras y nueve atributos son pocos para que el MLP",
  "encuentre fronteras más expresivas que la búsqueda local de vecinos.")

concl_text <- paste(
  "Para Glass, el orden es claro: kNN ≳ MLP > OneR. Entre las tres variantes de kNN, el voto",
  "ponderado por 1/d es la opción más sólida en términos absolutos, aunque la diferencia con k=1",
  "está dentro del ruido. Si el objetivo es maximizar el rendimiento en clases minoritarias, kNN",
  "k=1 es preferible por su mejor balanced accuracy. OneR sólo es útil como referencia",
  "interpretable: confirma que basta una variable para distinguir entre los dos tipos de cristal",
  "mayoritarios, pero exige modelos más expresivos para el resto. Como trabajo futuro sería",
  "interesante incorporar técnicas de balanceo (SMOTE) y explorar redes con regularización",
  "(decay > 0) para ver si el MLP puede cerrar la distancia con kNN.")

draw_page(
  list(
    heading_grob("4. Análisis"),
    paragraph_grob(an_text1, width = 95),
    spacer(),
    paragraph_grob(an_text2, width = 95),
    spacer(),
    paragraph_grob(an_text3, width = 95),
    spacer(),
    heading_grob("5. Conclusiones"),
    paragraph_grob(concl_text, width = 95)
  ),
  heights = c(
    0.7,
    text_height_cm(an_text1) + 0.2,
    0.3,
    text_height_cm(an_text2) + 0.2,
    0.3,
    text_height_cm(an_text3) + 0.2,
    0.4,
    0.7,
    text_height_cm(concl_text) + 0.2
  )
)

dev.off()
cat("PDF generado:", OUT_PDF, "\n")
