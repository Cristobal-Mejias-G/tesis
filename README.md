# Justicia de Mercado en Salud: Un estudio de 20 años en Chile

Tesis de pregrado en Sociología, Universidad de Chile. Profesor guía: Juan Carlos Castillo.

Evolución de las preferencias por justicia de mercado en salud en Chile (1999, 2009 y 2019).

- **Tesis:** <https://cristobal-mejias-g.github.io/tesis/>
- **Presentación:** <https://cristobal-mejias-g.github.io/tesis/presentacion.html>


## Datos

El repositorio incluye las bases procesadas (`input/data/proc/`), con las que corren `procesamiento/01_preparacion.R` a `03_anexos.R`. Los datos originales no se incluyen; para reproducir desde `00_bases.R`, descargarlos y ubicarlos en `input/data/original/`:

- **Encuesta CEP, base consolidada** (Centro de Estudios Públicos): [cepchile.cl/opinion-publica/encuesta-cep/encuestas](https://www.cepchile.cl/opinion-publica/encuesta-cep/encuestas/). Se usan las encuestas N°39 (1999), N°59 (2009) y N°83 (2019), filtradas y guardadas como `cep_filtrada_39_59_83.rds` (código en `00_bases.R`, sección 2).
- **ISSP Social Inequality** (GESIS), solo Chile:
  - 1999, ZA3430: <https://doi.org/10.4232/1.3430>, guardada como `ISSP_1999.sav`
  - 2009, ZA5400: <https://doi.org/10.4232/1.12777>, guardada como `ISSP_2009.sav`
  - 2019, ZA7600: <https://doi.org/10.4232/1.14009>, guardada como `ISSP_2019.sav`

## Reproducción

Ejecutar en orden los scripts de `procesamiento/` (`01_preparacion.R` a `03_anexos.R`; `00_bases.R` solo con los datos originales) y luego `quarto render`.

