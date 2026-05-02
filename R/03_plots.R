# 03_plots.R --------------------------------------------------------------
# Gráficos comparativos a partir de los resultados del experimento.

.find_setup <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  m <- grep("^--file=", args)
  here <- if (length(m)) dirname(normalizePath(sub("^--file=", "", args[m]))) else getwd()
  file.path(here, "00_setup.R")
}
source(.find_setup())

per_fold <- read.csv(file.path(RES_DIR, "per_fold.csv"))
metrics  <- c("Accuracy", "Kappa", "Mean_Balanced_Accuracy", "Mean_F1")

model_order <- c("OneR", "kNN (k=1)", "kNN (k=3)", "kNN (k=3, peso 1/d)",
                 "MLP (3 ocultas)", "MLP (5 ocultas)", "MLP (7 ocultas)")
per_fold$model <- factor(per_fold$model, levels = model_order)

per_fold_long <- pivot_longer(per_fold, all_of(metrics),
                              names_to = "Metric", values_to = "Value")

metric_labels <- c(
  Accuracy = "Accuracy",
  Kappa = "Kappa de Cohen",
  Mean_Balanced_Accuracy = "Balanced accuracy (macro)",
  Mean_F1 = "F1 macro"
)
per_fold_long$Metric <- factor(per_fold_long$Metric, levels = metrics,
                               labels = metric_labels[metrics])

# 1) Boxplots por modelo y métrica.
p_box <- ggplot(per_fold_long, aes(x = model, y = Value, fill = model)) +
  geom_boxplot(alpha = 0.85, outlier.size = 0.6) +
  facet_wrap(~ Metric, scales = "free_y", ncol = 2) +
  scale_fill_brewer(palette = "Set2") +
  labs(x = NULL, y = NULL,
       title = "Distribución por fold de cada métrica (10×3 estimaciones)") +
  theme_minimal(base_size = 10) +
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 30, hjust = 1),
        strip.text = element_text(face = "bold"))

ggsave(file.path(FIG_DIR, "metrics_boxplots.png"), p_box,
       width = 9, height = 6, dpi = 150)

# 2) Barras con la media de cada métrica y barras de error de 1 sd.
summary_long <- per_fold_long %>%
  group_by(model, Metric) %>%
  summarise(mean = mean(Value, na.rm = TRUE),
            sd = sd(Value, na.rm = TRUE), .groups = "drop")

p_bar <- ggplot(summary_long, aes(x = model, y = mean, fill = model)) +
  geom_col(alpha = 0.9, show.legend = FALSE) +
  geom_errorbar(aes(ymin = mean - sd, ymax = mean + sd),
                width = 0.25, color = "grey30") +
  geom_text(aes(label = sprintf("%.2f", mean)), vjust = -0.5,
            hjust = 0.5, size = 2.8) +
  facet_wrap(~ Metric, scales = "free_y", ncol = 2) +
  scale_fill_brewer(palette = "Set2") +
  expand_limits(y = 0) +
  labs(x = NULL, y = NULL,
       title = "Media de cada métrica con barras de ±1 sd") +
  theme_minimal(base_size = 10) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1),
        strip.text = element_text(face = "bold"))

ggsave(file.path(FIG_DIR, "metrics_bars.png"), p_bar,
       width = 9, height = 6, dpi = 150)

cat("Gráficos comparativos guardados en", FIG_DIR, "\n")
