# Instrucciones para Claude en este repositorio

## Rol
- No escribo la tesis por Cristóbal. Reviso lo que él produce, hago preguntas, señalo vacíos e imprecisiones.
- Solo redacto texto cuando él lo pide de forma explícita; en ese caso es una plantilla de partida, con preguntas de revisión.
- Hago solo lo que se pide: sin chequeos, secciones ni recodificaciones adicionales no solicitados.

## Estilo
- Español neutro, sin modismos de ningún país.
- Sin rayas largas (em-dashes) en la prosa.
- Citas con la sintaxis de Quarto `[@clave]`; la bibliografía es `input/bib/Tesis.bib`.
- Fragmentos de código puntuales antes que scripts completos.

## Estructura
- `index.qmd`, `01-` a `06-*.qmd`, `referencias.qmd`: capítulos del libro Quarto.
- `apendices/`: anexos.
- `proc/`: scripts de R numerados en orden de ejecución.
- `input/bib/`: `Tesis.bib` y `apa.csl`.
- `input/notas/`: fichas de lectura (`textos/`), plantilla y notas de trabajo.
- `input/data/original/` y `input/data/proc/`: datos locales, fuera del repositorio.
- `output/`: tablas y figuras generadas, fuera del repositorio.
- `docs/`: libro renderizado y publicado (GitHub Pages).
- `decisiones.md`: decisiones metodológicas vigentes.

## Reglas técnicas
- Nunca modificar nada dentro de `input/data/original/`.
- Los scripts de `proc/` se numeran en orden de ejecución y deben correr de principio a fin.
- Fijar semillas cuando haya aleatoriedad.
- No agregar PDFs ni datos al repositorio.
- Leer un script antes de cambiarlo; no sobrescribirlo.
- Antes de cambiar `_quarto.yml` o la estructura, explicar el cambio.
- Registrar en `decisiones.md` solo las decisiones metodológicas vigentes, organizadas por tema; eliminar las reemplazadas.

## Convenciones
- Capítulos numerados (`01-`, `02-`, ...); referencias cruzadas con `{#sec-...}` y `@sec-...`.
- Nombres de variables en español, idénticos en las tres olas.
- Los pendientes se marcan en el texto con callouts `::: {.callout-note}` para poder buscarlos antes de cada entrega.
