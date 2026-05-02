# 02_experiments.R --------------------------------------------------------
# Comparación de modelos sobre Glass mediante validación cruzada con caret.
#
# Modelos:
#   - OneR (paquete OneR, equivalente al algoritmo de Holte / Weka).
#   - kNN con k=1 (caret method="knn").
#   - kNN con k=3 voto uniforme (caret method="knn").
#   - kNN con k=3 ponderado por la inversa de la distancia
#     (caret method="kknn", kernel="inv").
#   - MLP de una capa oculta con 3, 5 y 7 neuronas (caret method="nnet").
#
# Validación: 10-fold CV repetida 3 veces, estratificada por clase
# (createMultiFolds garantiza la estratificación). Se reutilizan los
# mismos folds para todos los modelos, lo que permite una comparación
# pareada con el mecanismo `resamples()` de caret.

.find_setup <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  m <- grep("^--file=", args)
  here <- if (length(m)) dirname(normalizePath(sub("^--file=", "", args[m]))) else getwd()
  file.path(here, "00_setup.R")
}
source(.find_setup())

df <- load_glass()
# caret necesita nombres de clase válidos para R; añadimos prefijo "T".
levels(df$Type) <- paste0("T", levels(df$Type))

X <- df[, setdiff(names(df), "Type")]
y <- df$Type

# Indices de folds compartidos para todos los modelos.
folds <- createMultiFolds(y, k = CV_FOLDS, times = CV_REPEATS)

ctrl <- trainControl(
  method = "repeatedcv",
  number = CV_FOLDS,
  repeats = CV_REPEATS,
  index = folds,
  savePredictions = "final",
  classProbs = FALSE,
  summaryFunction = multiClassSummary,
  verboseIter = FALSE,
  allowParallel = FALSE
)

# Métricas que vamos a recoger fold a fold.
METRICS <- c("Accuracy", "Kappa", "Mean_Balanced_Accuracy", "Mean_F1")

# Cálculo manual de métricas a partir de las predicciones de cada fold.
# Tratamos F1=0 cuando precisión y recall son 0 (clase no predicha en el
# fold), siguiendo la convención más habitual.
metrics_from_predictions <- function(pred, ref) {
  pred <- factor(as.character(pred), levels = levels(df$Type))
  ref  <- factor(as.character(ref),  levels = levels(df$Type))
  cm <- confusionMatrix(pred, ref)
  by_class <- cm$byClass
  f1   <- by_class[, "F1"]
  bacc <- by_class[, "Balanced Accuracy"]
  f1[!is.finite(f1)]     <- 0
  bacc[!is.finite(bacc)] <- 0
  data.frame(
    Accuracy = unname(cm$overall["Accuracy"]),
    Kappa    = unname(cm$overall["Kappa"]),
    Mean_Balanced_Accuracy = mean(bacc),
    Mean_F1  = mean(f1)
  )
}

# --- 1) OneR (cv manual con los mismos folds que caret) ------------------
oner_per_fold <- function() {
  res <- data.frame()
  for (fname in names(folds)) {
    train_idx <- folds[[fname]]
    test_idx <- setdiff(seq_len(nrow(df)), train_idx)
    train <- df[train_idx, ]
    test  <- df[test_idx, ]

    fit <- OneR(Type ~ ., data = train, verbose = FALSE)
    pred <- predict(fit, test)
    pred <- factor(as.character(pred), levels = levels(df$Type))
    if (any(is.na(pred))) {
      maj <- names(sort(table(train$Type), decreasing = TRUE))[1]
      pred[is.na(pred)] <- maj
    }
    res <- rbind(res, data.frame(
      Resample = fname,
      metrics_from_predictions(pred, test$Type)
    ))
  }
  res
}

cat("Entrenando OneR...\n")
oner_res <- oner_per_fold()

# --- 2) kNN con caret -----------------------------------------------------
cat("Entrenando kNN k=1...\n")
fit_knn1 <- train(x = X, y = y, method = "knn",
                  preProcess = c("center", "scale"),
                  trControl = ctrl,
                  tuneGrid = data.frame(k = 1))

cat("Entrenando kNN k=3...\n")
fit_knn3 <- train(x = X, y = y, method = "knn",
                  preProcess = c("center", "scale"),
                  trControl = ctrl,
                  tuneGrid = data.frame(k = 3))

cat("Entrenando kNN k=3 ponderado por 1/d...\n")
fit_kknn <- train(x = X, y = y, method = "kknn",
                  preProcess = c("center", "scale"),
                  trControl = ctrl,
                  tuneGrid = data.frame(kmax = 3, distance = 2, kernel = "inv"))

# --- 3) MLP con tres tamaños distintos ------------------------------------
mlp_train <- function(size) {
  cat(sprintf("Entrenando MLP (size=%d)...\n", size))
  train(x = X, y = y, method = "nnet",
        preProcess = c("center", "scale"),
        trControl = ctrl,
        tuneGrid = data.frame(size = size, decay = 0),
        trace = FALSE, maxit = 500, MaxNWts = 5000)
}
fit_mlp3 <- mlp_train(3)
fit_mlp5 <- mlp_train(5)
fit_mlp7 <- mlp_train(7)

# --- 4) Recolección de resultados por fold -------------------------------
extract_caret <- function(fit, label) {
  preds <- fit$pred
  res <- do.call(rbind, lapply(split(preds, preds$Resample), function(g) {
    cbind(Resample = g$Resample[1], metrics_from_predictions(g$pred, g$obs))
  }))
  rownames(res) <- NULL
  data.frame(model = label, res)
}

per_fold <- rbind(
  cbind(model = "OneR", oner_res),
  extract_caret(fit_knn1, "kNN (k=1)"),
  extract_caret(fit_knn3, "kNN (k=3)"),
  extract_caret(fit_kknn, "kNN (k=3, peso 1/d)"),
  extract_caret(fit_mlp3, "MLP (3 ocultas)"),
  extract_caret(fit_mlp5, "MLP (5 ocultas)"),
  extract_caret(fit_mlp7, "MLP (7 ocultas)")
)

write.csv(per_fold, file.path(RES_DIR, "per_fold.csv"), row.names = FALSE)

# Resumen media ± sd por modelo y métrica.
summary_long <- per_fold %>%
  pivot_longer(all_of(METRICS), names_to = "Metric", values_to = "Value") %>%
  group_by(model, Metric) %>%
  summarise(mean = mean(Value, na.rm = TRUE),
            sd = sd(Value, na.rm = TRUE),
            n_valid = sum(!is.na(Value)),
            .groups = "drop")
# Sustituir NaN por NA explícitos para legibilidad.
summary_long$mean[is.nan(summary_long$mean)] <- NA

summary_wide <- summary_long %>%
  mutate(text = ifelse(is.na(mean),
                       sprintf("— (%d/%d folds NA)", CV_FOLDS * CV_REPEATS - n_valid, CV_FOLDS * CV_REPEATS),
                       sprintf("%.3f ± %.3f", mean, sd))) %>%
  select(model, Metric, text) %>%
  pivot_wider(names_from = Metric, values_from = text)

# Reordenar modelos en el orden lógico.
model_order <- c("OneR", "kNN (k=1)", "kNN (k=3)", "kNN (k=3, peso 1/d)",
                 "MLP (3 ocultas)", "MLP (5 ocultas)", "MLP (7 ocultas)")
summary_wide <- summary_wide[match(model_order, summary_wide$model), ]
write.csv(summary_wide, file.path(RES_DIR, "summary.csv"), row.names = FALSE)

cat("\nResumen final:\n")
print(summary_wide)

# Guardar también las medias en formato numérico para los gráficos.
summary_num <- summary_long %>%
  pivot_wider(names_from = Metric, values_from = mean, id_cols = model)
write.csv(summary_num, file.path(RES_DIR, "summary_numeric.csv"), row.names = FALSE)

cat("\nResultados guardados en", RES_DIR, "\n")
