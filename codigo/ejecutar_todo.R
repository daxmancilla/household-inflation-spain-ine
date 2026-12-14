# =============================================================================
# ejecutar_todo.R: ejecuta el estudio completo, desde los datos del INE hasta las tablas
# Ejecutar desde la carpeta codigo/. Los microdatos de la EPF, la tabla de correspondencias
# y las series del IPC se descargan del INE si no están en datos_originales/
# =============================================================================

scripts <- c("00_descargar_datos.R", "01_preparar_ipc.R", "02_correspondencia.R", "03_preparar_epf.R", "04_inflacion_hogares.R",
             "05_descriptivos.R", "06_modelos.R", "07_robustez.R", "08_tablas_latex.R")
rscript <- file.path(R.home("bin"), "Rscript")
for (s in scripts) {
  cat("\n==========", s, "==========\n")
  st <- system2(rscript, s)
  if (st != 0) stop("Falló ", s)
}
cat("\nListo. Compilar informe/informe_inflacion_hogares.tex con pdflatex dos veces.\n")
