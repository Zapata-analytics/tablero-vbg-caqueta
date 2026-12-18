# Publicar el tablero con Shinylive en GitHub Pages
# Ejecutar desde RStudio con el proyecto tablero_vbg_shiny.Rproj abierto.

# 1. Paquetes (solo la primera vez)
paquetes <- c("shiny", "bslib", "plotly", "DT", "shinylive")
faltan <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltan)) install.packages(faltan)

# 2. Probar la app en local
shiny::runApp("app")

# 3. Exportar como sitio estático en la carpeta docs/
#    (GitHub Pages publica esa carpeta)
shinylive::export(appdir = "app", destdir = "docs")

# 4. Revisar el sitio exportado antes de subirlo
httpuv::runStaticServer("docs")
