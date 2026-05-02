# Práctica de comparación de modelos · Glass Identification

Trabajo de Ciencia de Datos del MUIIA (UIMP). Comparación de OneR, kNN
(k=1, k=3 uniforme y k=3 ponderado por la inversa de la distancia) y un
perceptrón multicapa de una capa oculta con 3, 5 y 7 neuronas, evaluados
con 10-fold CV repetida 3 veces sobre el dataset Glass Identification de
UCI.

Toda la experimentación está hecha en R con el paquete **caret** y, para
OneR, el paquete **OneR**. El PDF de entrega se genera con el dispositivo
`cairo_pdf` (sin LaTeX) usando `grid` y `gridExtra`.

## Estructura

```
practica-glass/
├── data/                 # glass.data (UCI)
├── figures/              # PNGs generados desde R
├── results/              # per_fold.csv, summary.csv, summary_stats.csv
├── R/
│   ├── 00_setup.R        # libs, semilla, constantes
│   ├── 01_eda.R          # análisis exploratorio
│   ├── 02_experiments.R  # 10-fold CV repetida con caret
│   ├── 03_plots.R        # gráficas comparativas
│   └── 04_build_pdf.R    # informe PDF (5 páginas A4)
└── informe_glass.pdf
```

## Reproducir

Requisitos del sistema:

```bash
sudo apt-get install -y r-base-core r-cran-caret r-cran-nnet \
    r-cran-ggplot2 r-cran-dplyr r-cran-gridextra r-cran-tidyr \
    r-cran-reshape2 r-cran-class r-cran-igraph gfortran
```

Paquetes adicionales en R (instalados en `~/R/library`):

```r
.libPaths(c("~/R/library", .libPaths()))
install.packages(c("kknn", "OneR"), lib = "~/R/library")
```

Ejecutar:

```bash
Rscript R/01_eda.R
Rscript R/02_experiments.R
Rscript R/03_plots.R
Rscript R/04_build_pdf.R
```

El PDF queda como `informe_glass.pdf` en la raíz.

## Notas

- Semilla fijada a 42 para reproducibilidad.
- Validación: `createMultiFolds` con 10 folds × 3 repeticiones; los mismos
  índices se reutilizan para los siete modelos, lo que permite comparación
  pareada.
- Métricas: Accuracy, Kappa, Balanced Accuracy macro, F1 macro. Las dos
  últimas se calculan a mano por fold con la convención `zero_division=0`.
- OneR no está expuesto como `method` de caret, por lo que se entrena
  manualmente con `OneR::OneR()` reutilizando los mismos folds que caret
  pasa a los demás modelos.
