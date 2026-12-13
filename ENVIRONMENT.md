# Software and versions

Local figure verification was performed with R 4.5.0 on macOS arm64. The original manuscript reports R 4.3.0 and Joinpoint 4.3.1. The following are the package versions inspected in the local verification environment.

| Purpose | Packages |
| --- | --- |
| Import and visualisation | tidyverse 2.0.0, dplyr 1.2.0, readr 2.1.5, tidyr 1.3.2, ggplot2 4.0.3, patchwork 1.3.2, scales 1.4.0 |
| Maps | sf 1.0.21, spdep 1.4.2, ggspatial 1.1.10, classInt 0.4.11. sf linked to GEOS 3.13.0, GDAL 3.8.5 and PROJ 9.5.1. |
| Rankings and trends | ggbump 0.1.0, ggtext 0.1.2, RColorBrewer 1.1.3, circlize 0.4.16, ComplexHeatmap 2.25.2, ggalluvial 0.12.5 |
| GBD | data.table 1.18.2.1, R.utils 2.13.0, cowplot 1.2.0 |
| Forecast refit | forecast 8.24.0, bsts 0.9.11, keras3 1.4.0, reticulate 1.45.0, zoo 1.9.1, lubridate 1.9.5 |
| Python environment for refit | Python 3.9.6, TensorFlow 2.19.1, Keras 3.10.0, NumPy 2.0.2 |

`install_dependencies.R` installs available packages for your R version. It is not an R lockfile. Compiling `sf` on Linux may require system development libraries for GDAL, GEOS, PROJ and UDUNITS2. Prefer a UTF-8 locale. The figure scripts retain the original analytical logic and generated geometries. Some map scale, circular-label positioning and ggplot compatibility messages are expected with the tested versions.
