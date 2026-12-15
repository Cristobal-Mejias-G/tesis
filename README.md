# Justicia de Mercado en Salud: Un estudio de 20 años en Chile

Tesis de pregrado en Sociología · Universidad de Chile · Seminario de Título II
**Autor:** Cristóbal Mejías González · **Profesor guía:** Juan Carlos Castillo

Evolución de las preferencias por justicia de mercado en salud en Chile (1999, 2009 y 2019).

| | |
|:--|:--|
| **Tesis en línea** | <https://cristobal-mejias-g.github.io/tesis/> |
| **Tesis en PDF** | [`_pdf/_salida/Mejias_Justicia-de-mercado-en-salud.pdf`](_pdf/_salida/Mejias_Justicia-de-mercado-en-salud.pdf) |
| **Presentación** | <https://cristobal-mejias-g.github.io/tesis/presentacion.html> |

---

## Estructura del repositorio

```
tesis/
├── index.qmd                     Portada del libro
├── 01-introduccion.qmd           Capítulos del libro (Quarto)
├── 02-antecedentes.qmd
├── 03-metodologia.qmd
├── 04-resultados.qmd
├── 05-discusion.qmd
├── 06-conclusiones.qmd
├── referencias.qmd
├── apendices/
│   └── a-materiales.qmd          Anexo: materiales complementarios y pruebas del modelo
├── _quarto.yml                   Configuración del libro (HTML y PDF)
├── _post-render.R                Después de cada render: agrega .nojekyll y copia la presentación a docs/
├── assets/
│   └── justificado.css           Estilo del libro en HTML
│
├── procesamiento/                Scripts de R, en orden de ejecución
│   ├── 00_bases.R                Une la CEP consolidada con la ISSP → cep_completa.rds
│   ├── 01_preparacion.R          Selección y recodificación de variables, diseño muestral → cep_proc.rds, svy_cep.rds
│   ├── 02_analisis.R             Tablas, correlaciones, modelos ordinales y figuras → 02_tablas.rds
│   └── 03_anexos.R               Descriptivos por ola y pruebas del modelo → 03_anexos.rds
│
├── input/
│   ├── bib/
│   │   ├── Tesis.bib             Bibliografía
│   │   └── apa.csl               Estilo de citas APA
│   └── data/
│       ├── original/             Datos originales (no incluidos; ver "Datos")
│       └── proc/                 Bases procesadas (incluidas)
│           ├── cep_completa.rds  CEP 39, 59 y 83 unida con variables de la ISSP
│           ├── cep_proc.rds      Variables recodificadas
│           └── svy_cep.rds       Diseño muestral (srvyr)
│
├── output/
│   ├── figuras/                  Figuras del libro (.png) y modelo de hipótesis (.svg)
│   ├── tablas/
│   │   ├── 02_tablas.rds         Tablas y modelos que leen los capítulos
│   │   └── 03_anexos.rds         Tablas que lee el anexo
│   └── resultados.md             Resultados de los modelos en texto plano
│
├── presentacion/                 Presentación (Quarto + Reveal.js)
│   ├── presentacion.qmd
│   ├── presentacion.html
│   ├── estilos.css
│   └── _quarto.yml
│
├── _pdf/_salida/                 Versión final de la tesis en PDF
└── docs/                         Libro renderizado, publicado con GitHub Pages
```

---

## Datos

### Incluidos

Las bases procesadas de `input/data/proc/`. Con ellas se ejecutan los scripts `01_preparacion.R` a `03_anexos.R` sin descargar nada.

### No incluidos

Los datos originales no se redistribuyen. Para reproducir desde `00_bases.R`, se descargan de sus fuentes y se guardan en `input/data/original/` con estos nombres:

| Fuente | Encuestas | Archivo |
|:--|:--|:--|
| [Encuesta CEP, base consolidada](https://www.cepchile.cl/opinion-publica/encuesta-cep/encuestas/) (Centro de Estudios Públicos) | N°39 (1999), N°59 (2009) y N°83 (2019) | `cep_filtrada_39_59_83.rds` (filtro en `00_bases.R`, sección 2) |
| ISSP Social Inequality III (GESIS, ZA3430) | 1999 | `ISSP_1999.sav` · <https://doi.org/10.4232/1.3430> |
| ISSP Social Inequality IV (GESIS, ZA5400) | 2009 | `ISSP_2009.sav` · <https://doi.org/10.4232/1.12777> |
| ISSP Social Inequality V (GESIS, ZA7600) | 2019 | `ISSP_2019.sav` · <https://doi.org/10.4232/1.14009> |

De la ISSP se usan solo los casos de Chile.

---

## Reproducción

**Requisitos:** [R](https://www.r-project.org/) (desarrollado con R 4.6.0) y [Quarto](https://quarto.org/) (1.9). Los paquetes se instalan solos con `pacman`: `tidyverse`, `haven`, `here`, `sjmisc`, `sjlabelled`, `srvyr`, `survey`, `polycor`, `texreg`, `gt`, `scales`, `summarytools`, `MASS` y `brant`.

1. *(Opcional, requiere los datos originales)* Ejecutar `procesamiento/00_bases.R`.
2. Ejecutar `procesamiento/03_anexos.R`. Este script llama a `02_analisis.R`, que a su vez llama a `01_preparacion.R`, así que corre todo el análisis y regenera `output/`.
3. Renderizar el libro desde la raíz del proyecto:

   ```bash
   quarto render
   ```

   El resultado queda en `docs/`.

Las simulaciones usan semillas fijas, así que las figuras y las tablas se reproducen igual en cada ejecución.
