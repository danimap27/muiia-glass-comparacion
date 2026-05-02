# 00_setup.R --------------------------------------------------------------
# Configuración común para los scripts del proyecto.
# Se asegura de que las librerías instaladas en el directorio del usuario
# (~/R/library) sean visibles, fija la semilla y registra constantes
# globales como el número de folds y de repeticiones de la CV.

.libPaths(c("~/R/library", .libPaths()))

suppressPackageStartupMessages({
  library(caret)
  library(kknn)
  library(OneR)
  library(nnet)
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(reshape2)
  library(gridExtra)
  library(grid)
})

set.seed(42)

.script_path <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  m <- grep("^--file=", args)
  if (length(m)) return(sub("^--file=", "", args[m]))
  if (sys.nframe() >= 1) {
    o <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
    if (!is.null(o)) return(o)
  }
  getwd()
}
.this_dir <- function() {
  p <- .script_path()
  if (file.info(p)$isdir %in% TRUE) p else dirname(normalizePath(p))
}
ROOT     <- normalizePath(file.path(.this_dir(), ".."))
DATA_DIR <- file.path(ROOT, "data")
FIG_DIR  <- file.path(ROOT, "figures")
RES_DIR  <- file.path(ROOT, "results")

dir.create(FIG_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(RES_DIR, showWarnings = FALSE, recursive = TRUE)

CV_FOLDS   <- 10
CV_REPEATS <- 3

# Nombres legibles para los seis tipos de cristal presentes en el dataset
# (el tipo 4 no aparece nunca en los datos).
GLASS_TYPES <- c(
  "1" = "Building float",
  "2" = "Building non-float",
  "3" = "Vehicle float",
  "5" = "Containers",
  "6" = "Tableware",
  "7" = "Headlamps"
)

GLASS_COLS <- c("Id", "RI", "Na", "Mg", "Al", "Si", "K", "Ca", "Ba", "Fe", "Type")

load_glass <- function() {
  path <- file.path(DATA_DIR, "glass.data")
  df <- read.csv(path, header = FALSE, col.names = GLASS_COLS)
  df$Id <- NULL
  df$Type <- factor(df$Type)
  df
}
