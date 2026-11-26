# Justicia de Mercado en Salud: Un estudio de 30 años en Chile

Tesis de pregrado en Sociología, Universidad de Chile. Profesor guía: Juan Carlos Castillo.

Evolución de las preferencias por justicia de mercado en salud en Chile (1999, 2009 y 2019).

- **Tesis:** <https://cristobal-mejias-g.github.io/tesis/>
- **Presentación:** <https://cristobal-mejias-g.github.io/tesis/presentacion.html>

## Estructura

| Ruta | Contenido |
|---|---|
| `index.qmd`, `01-` a `06-*.qmd` | Capítulos del libro Quarto |
| `apendices/` | Anexos |
| `proc/` | Scripts de R, numerados en orden de ejecución |
| `input/bib/` | `Tesis.bib` y `apa.csl` |
| `input/notas/` | Fichas de lectura y notas de trabajo |
| `input/data/` | Datos (solo local, no se versionan) |
| `output/` | Tablas y figuras generadas (no se versionan) |
| `docs/` | Libro renderizado (GitHub Pages) |
| `decisiones.md` | Decisiones metodológicas vigentes |
| `CLAUDE.md` | Instrucciones para Claude |

## Cómo renderizar

```
quarto preview                 # HTML en el navegador
quarto render --to html        # genera docs/
quarto render --to typst       # genera PDF
```

## Datos

Los datos no están en el repositorio. Ubicarlos en `input/data/original/` (solo lectura):

- ISSP 1999, 2009 y 2019
- Encuestas CEP N°39, N°59 y N°83 (base consolidada)

Fuente y versión de cada base: ver `decisiones.md`.
