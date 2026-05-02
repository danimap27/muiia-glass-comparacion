# 01_eda.R ----------------------------------------------------------------
# Análisis exploratorio del dataset Glass Identification.
# Genera las figuras y tablas que después se incrustarán en el informe PDF.

.find_setup <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  m <- grep("^--file=", args)
  here <- if (length(m)) dirname(normalizePath(sub("^--file=", "", args[m]))) else getwd()
  file.path(here, "00_setup.R")
}
source(.find_setup())

df <- load_glass()

cat("Dimensiones:", paste(dim(df), collapse = " x "), "\n")
cat("Clases observadas:", paste(levels(df$Type), collapse = ", "), "\n\n")
cat("Resumen estadístico:\n")
print(summary(df))

# Resumen numérico extendido (con desviación típica y asimetría)
sd_skew <- function(x) c(sd = sd(x), skew = mean((x - mean(x))^3) / sd(x)^3)
num_cols <- setdiff(names(df), "Type")
extra <- t(sapply(df[num_cols], sd_skew))
extra <- round(as.data.frame(extra), 3)
extra$mean <- round(sapply(df[num_cols], mean), 3)
extra$min  <- round(sapply(df[num_cols], min), 3)
extra$max  <- round(sapply(df[num_cols], max), 3)
extra <- extra[, c("mean", "sd", "min", "max", "skew")]
write.csv(extra, file.path(RES_DIR, "summary_stats.csv"))
cat("\nResumen extendido (escrito en results/summary_stats.csv):\n")
print(extra)

# 1) Distribución de clases
class_counts <- as.data.frame(table(df$Type))
names(class_counts) <- c("Type", "n")
class_counts$Label <- GLASS_TYPES[as.character(class_counts$Type)]
class_counts$Label <- factor(class_counts$Label, levels = class_counts$Label)

p_class <- ggplot(class_counts, aes(x = Label, y = n, fill = Label)) +
  geom_col(alpha = 0.9, show.legend = FALSE) +
  geom_text(aes(label = n), vjust = -0.4, size = 3.5) +
  scale_fill_brewer(palette = "Set2") +
  labs(x = NULL, y = "Nº muestras",
       title = "Distribución de la variable objetivo (Type)") +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 25, hjust = 1))

ggsave(file.path(FIG_DIR, "class_distribution.png"), p_class,
       width = 7.5, height = 3.5, dpi = 150)

# 2) Boxplots por clase para cada feature
df_long <- pivot_longer(df, cols = all_of(num_cols),
                        names_to = "Variable", values_to = "Valor")

p_box <- ggplot(df_long, aes(x = Type, y = Valor, fill = Type)) +
  geom_boxplot(outlier.size = 0.6, alpha = 0.85) +
  facet_wrap(~ Variable, scales = "free_y", ncol = 3) +
  scale_fill_brewer(palette = "Set2") +
  labs(x = "Tipo de cristal", y = NULL,
       title = "Distribución de cada variable por tipo de cristal") +
  theme_minimal(base_size = 10) +
  theme(legend.position = "none",
        strip.text = element_text(face = "bold"))

ggsave(file.path(FIG_DIR, "boxplots.png"), p_box,
       width = 9, height = 6.5, dpi = 150)

# 3) Matriz de correlación
cor_mat <- cor(df[num_cols])
cor_df <- melt(cor_mat)
p_cor <- ggplot(cor_df, aes(Var1, Var2, fill = value)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.2f", value)), size = 3) +
  scale_fill_gradient2(low = "#3a6ea5", mid = "white", high = "#8b1e3f",
                       midpoint = 0, limits = c(-1, 1), name = "r") +
  labs(x = NULL, y = NULL, title = "Matriz de correlación (predictoras)") +
  theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank(),
        axis.text.x = element_text(angle = 0))

ggsave(file.path(FIG_DIR, "correlation.png"), p_cor,
       width = 6.5, height = 5.5, dpi = 150)

cat("\nFiguras guardadas en", FIG_DIR, "\n")
