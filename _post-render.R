# Se ejecuta después de cada render (project: post-render en _quarto.yml).
# El render vacía docs/; aquí se reponen los archivos que GitHub Pages necesita.

dir_salida <- Sys.getenv("QUARTO_PROJECT_OUTPUT_DIR", "docs")

# Evita que GitHub Pages procese el sitio con Jekyll
file.create(file.path(dir_salida, ".nojekyll"))

# Presentación de la defensa (enlazada desde el README)
pres <- file.path("presentacion", "presentacion.html")
if (file.exists(pres)) file.copy(pres, dir_salida, overwrite = TRUE)
