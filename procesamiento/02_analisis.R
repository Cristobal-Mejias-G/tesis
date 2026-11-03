# ARCHIVO: 02_analisis.R ======================

# El siguiente script aborda:
# 0. Configuración, medidas de ingreso y brecha, y muestras analíticas
# 1. Tablas (casos perdidos, dfSummary y descriptivos ponderados)
# 2. Cruces bivariados (matriz de correlaciones)
# 3. Modelos (regresión logística ordinal con diseño muestral complejo, svyolr)
# 4. Gráficos
# 5. Guardado de tablas
#
# Cada objeto (tabla, tipo de modelo o gráfico) tiene su propio subtítulo. Las figuras se guardan
# en cada subtítulo de la sección 4. Las tablas se guardan todas en la sección 5: en HTML en
# output/tablas/ y en un solo archivo 02_tablas.rds, que leen los capítulos.


# 0. Librerías y configuraciones ======================

if(!require('pacman')) install.packages('pacman')

pacman::p_load(
  tidyverse,
  here,
  sjmisc,
  sjlabelled,
  srvyr,
  survey,
  polycor,
  texreg,
  gt,
  psych,
  ggrepel,
  scales,
  ggeffects,
  summarytools
)

options(scipen = 999)

# Se ejecuta la preparación: deja en memoria cep_proc y svy_cep.
# Requiere input/data/proc/cep_completa.rds (ejecutar antes 00_bases.R).
source(here("procesamiento", "01_preparacion.R"), encoding = "UTF-8")
# o bien se carga el archivo:
# cep_proc <- readRDS("input/data/proc/cep_proc.rds")
# svy_cep <- readRDS("input/data/proc/svy_cep.rds")

options(survey.lonely.psu = "certainty")

dir_tablas <- here("output", "tablas")
dir.create(dir_tablas, showWarnings = FALSE, recursive = TRUE)

dir_figuras <- here("output", "figuras")
dir.create(dir_figuras, showWarnings = FALSE, recursive = TRUE)

# Formato de números en las tablas: coma decimal y punto de miles (f2(1234.5) = "1.234,50")
num <- function(x, d) formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ",")
f0 <- function(x) num(x, 0)
f1 <- function(x) num(x, 1)
f2 <- function(x) num(x, 2)
f3 <- function(x) num(x, 3)

# Semilla (DV%in%c("A"))
set.seed(555)


## 0.1 Variables del modelo ======================
# Ingreso: decil_cat (deciles 1 a 9 / decil 10 / no reporta; ref. deciles 1 a 9). Equivale a
# entrar las dummies decil_10 y no_reporta: mismos coeficientes, con otro nombre.
# Brecha: brecha_salarial, continua (log de la razón).
# En los modelos, meritocracia y brecha entran centradas (_c, ver 01_preparacion.R, 2.11).

vars_control <- c("sexo_f", "edad", "edad2", "educacion", "estatus_subjetivo", "posicion_politica_f")

vars_comunes <- c("justicia_f", "decil_cat", "percepcion_meritocracia", "brecha_salarial",
                  "ola_cat", vars_control)


## 0.2 Muestra analítica ======================
# La variable dependiente entra con sus cinco categorías (modelo ordinal).
# Meritocracia: percepcion_meritocracia, continua (1 a 5).
# cep_modelo y svy_modelo: casos completos en todas las variables de vars_comunes, así todos
# los modelos principales usan los mismos casos. decil_cat no resta casos (no reporta es
# una categoría).

# Se filtra sobre el diseño (no sobre la base) para no alterar la estimación de varianza.
casos_completos <- function(d) {
  d |> filter(if_all(all_of(vars_comunes), ~ !is.na(.x)))
}

cep_modelo <- casos_completos(cep_proc)
svy_modelo <- casos_completos(svy_cep)

# Comprobación: las variables centradas (_c) tienen media ponderada 0 en esta muestra.
# Si falla, vars_comunes no coincide con vars_muestra de 01_preparacion.R (2.11).
stopifnot(abs(coef(svymean(~ percepcion_meritocracia_c + brecha_salarial_c, svy_modelo))) < 1e-8)

# Comprobación: casos por encuesta
count(cep_modelo, ola_cat)


# 1. Tablas ======================

## 1.1 Casos perdidos por variable ======================
# Base completa (4.388 casos), sin ponderar, y casos completos de cada muestra analítica.
# a-materiales.qmd lee el elemento "metodologia" de 02_tablas.rds.

# Ingreso: se muestran por separado la no respuesta del ingreso personal, la del ingreso
# per cápita del hogar y la de ambas (no_reporta). Esta última no resta casos a la muestra,
# porque queda como categoría del ingreso.

olas <- c("1999", "2009", "2019")

perdidos <- tribble(
  ~Variable,                                         ~var,
  "Justicia de mercado en salud",                    "justicia_mercado_salud",
  "Ingreso personal",                                "ingreso_personal",
  "Ingreso per cápita del hogar",                    "ingreso_percapita",
  "Ingreso: no reporta en ambas (categoría)",        "ingreso_no_reporta",
  "Percepción de meritocracia (H2)",                 "percepcion_meritocracia",
  "Ingreso percibido del presidente de empresa",     "ingreso_gerente",
  "Ingreso percibido del obrero",                    "ingreso_obrero",
  "Brecha salarial percibida (H3)",                  "brecha_salarial",
  "Posición política",                               "posicion_politica_f",
  "Estatus social subjetivo",                        "estatus_subjetivo",
  "Sexo",                                            "sexo_f",
  "Edad",                                            "edad",
  "Educación",                                       "educacion"
)

datos_na <- cep_proc |>
  mutate(ingreso_no_reporta = if_else(no_reporta == 1, NA_real_, 1))

pct_fmt <- function(n, total) paste0(f0(n), " (", f1(100 * n / total), "%)")

conteo_na <- function(d) {
  map_dfr(set_names(perdidos$var), ~ tibble(n_na = sum(is.na(d[[.x]])), total = nrow(d)),
          .id = "var")
}

tabla_na <- bind_rows(
  map_dfr(set_names(olas), ~ conteo_na(filter(datos_na, ola_cat == .x)), .id = "ola"),
  conteo_na(datos_na) |> mutate(ola = "Total")
) |>
  mutate(valor = pct_fmt(n_na, total)) |>
  select(var, ola, valor) |>
  pivot_wider(names_from = ola, values_from = valor) |>
  right_join(perdidos, by = "var") |>
  select(Variable, all_of(olas), Total)

# Última fila: casos completos de la muestra analítica
completos_por_ola <- function() {
  d <- cep_proc |> mutate(completo = if_all(all_of(vars_comunes), ~ !is.na(.x)))
  bind_rows(
    d |> group_by(Ola = as.character(ola_cat)) |> summarise(total = n(), completos = sum(completo)),
    d |> summarise(Ola = "Total", total = n(), completos = sum(completo))
  )
}

muestra_n <- completos_por_ola()

filas_muestra <- "Casos completos (muestra analítica)"

tabla_na <- tabla_na |>
  add_row(Variable = filas_muestra,
          !!!set_names(as.list(pct_fmt(muestra_n$completos, muestra_n$total)), muestra_n$Ola))

gt_met_na <- tabla_na |>
  gt() |>
  cols_label(Variable = "") |>
  tab_spanner(label = "Casos perdidos (% de la ola)", columns = -Variable) |>
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_body(rows = Variable %in% filas_muestra)) |>
  tab_header(title = "Casos perdidos por variable y año de la encuesta") |>
  tab_source_note(paste0(
    "Base completa sin ponderar (n = ", f0(nrow(cep_proc)), "). Se cuenta como perdido el no sabe, ",
    "el no contesta y los montos depurados. El ingreso personal de 1999 incluye a quienes declaran ",
    "no tener ingresos (código 15). Los casos sin ingreso en ambas preguntas quedan en la categoría ",
    "no reporta y no salen de la muestra analítica. La última fila muestra los casos ",
    "completos (no perdidos) en todas las variables del modelo."))

gt_met_na


## 1.2 dfSummary ======================
# Tabla principal de las variables del modelo, en la muestra analítica, sin ponderar.
# 03-metodologia.qmd lee el elemento "metodologia" de 02_tablas.rds.

datos_dfs <- cep_modelo |>
  transmute(
    `Justicia de mercado en salud`        = justicia_f,
    `Ingreso (H1)`                        = decil_cat,
    `Percepción de meritocracia (H2)`     = as.numeric(percepcion_meritocracia),
    `Brecha salarial percibida, log (H3)` = as.numeric(brecha_salarial),
    `Año de la encuesta (H4)`             = ola_cat,
    `Posición política`                   = posicion_politica_f,
    `Estatus social subjetivo`            = as.numeric(estatus_subjetivo),
    `Sexo`                                = sexo_f,
    `Edad`                                = as.numeric(edad),
    `Educación superior completa`         = factor(educacion, levels = 0:1, labels = c("No", "Sí"))
  ) |>
  as.data.frame()

st_options(lang = "es")

dfs <- dfSummary(datos_dfs, varnumbers = FALSE, labels.col = FALSE, valid.col = FALSE, na.col = FALSE,
                 graph.magnif = 0.8, round.digits = 2, max.distinct.values = 10)

dfs




# 2. Cruces bivariados ======================

## 2.1 Matriz de correlaciones ======================
# Muestra analítica, sin ponderar. hetcor elige el coeficiente según el tipo
# de cada par de variables:
#   numérica - numérica: Pearson
#   numérica - ordinal:  polyserial (biserial si la ordinal es binaria)
#   ordinal  - ordinal:  policórica (tetracórica si ambas son binarias)
# Las ordinales deben ser factores ordenados. La meritocracia, la brecha, la edad y el estatus
# se tratan como numéricos, igual que en los modelos. La posición política (nominal) y el año
# no entran. Del ingreso entra solo el decil 10 (binaria): no reporta es excluyente con él y la
# tetracórica entre ambas sería -1 por construcción.

datos_cor <- cep_modelo|>
  transmute(
    `Justicia de mercado en salud` = justicia_f,
    `Ingreso: decil 10`            = factor(decil_10, ordered = TRUE),
    `Percepción de meritocracia`   = as.numeric(percepcion_meritocracia),
    `Brecha salarial (log)`        = as.numeric(brecha_salarial),
    `Mujer`                        = factor(sexo_f == "Mujer", ordered = TRUE),
    `Edad`                         = as.numeric(edad),
    `Educación superior`           = factor(educacion, ordered = TRUE),
    `Estatus subjetivo`            = as.numeric(estatus_subjetivo)
  ) |>
  as.data.frame()

matriz_cor <- hetcor(datos_cor, std.err = TRUE, use = "complete.obs")

matriz_cor             # coeficientes y tipo de correlación de cada par
round(matriz_cor$correlations, 2)

# Tabla: triángulo inferior con el coeficiente, asteriscos (z = r / EE) y el tipo de correlación
abrev_tipo <- c(Pearson = "P", Polyserial = "PS", Polychoric = "PC")

z_cor  <- matriz_cor$correlations / matriz_cor$std.errors
p_cor  <- 2 * pnorm(-abs(z_cor))
estrellas <- ifelse(p_cor < 0.001, "***", ifelse(p_cor < 0.01, "**", ifelse(p_cor < 0.05, "*", "")))

celdas <- matrix(
  paste0(f2(matriz_cor$correlations), estrellas,
         "<br><small>", abrev_tipo[matriz_cor$type], "</small>"),
  nrow = nrow(matriz_cor$correlations), dimnames = dimnames(matriz_cor$correlations)
)
celdas[upper.tri(celdas, diag = TRUE)] <- ""
diag(celdas) <- "1"

gt_cor <- as_tibble(celdas, rownames = "Variable") |>
  gt() |>
  fmt_passthrough(columns = everything(), escape = FALSE) |>
  cols_align(align = "center", columns = -Variable) |>
  tab_header(title = "Matriz de correlaciones",
             subtitle = paste0("Muestra analítica, sin ponderar (n = ", f0(nrow(cep_modelo)), ")")) |>
  tab_source_note("P = Pearson; PS = polyserial (biserial con variable binaria); PC = policórica (tetracórica con dos variables binarias).") |>
  tab_source_note("* p < 0,05; ** p < 0,01; *** p < 0,001 (prueba z con el error estándar de hetcor).")

gt_cor


# 3. Modelos ======================
# Regresión logística ordinal con diseño muestral complejo (svyolr).
# Coeficientes en log-odds; un coeficiente positivo indica respuestas más cercanas a "muy justo".

## 3.1 Funciones ======================
# estimar: estima un modelo. Argumentos:
#   predictores:     vector con las variables del modelo (ver ejemplo en 3.2)
#   controles:       TRUE agrega las variables de control
#   x_meritocracia:  TRUE agrega ingreso x meritocracia (H5)
#   x_anio:          TRUE agrega cada predictor (salvo el año) x año
#   anio_continuo:   con x_anio, TRUE interactúa con ola_decada (décadas desde 1999) en vez de
#                    ola_cat. El efecto principal del año sigue siendo ola_cat.
#                    ola_decada entra también como efecto principal, solo para que las
#                    interacciones con factores usen la categoría de referencia (sin él, R
#                    codifica todas las categorías y el modelo queda con una columna
#                    redundante). Como ola_decada es combinación lineal de ola_cat y va después,
#                    svyolr la descarta: no aparece entre los coeficientes (se comprueba).
#   wald:            pruebas de Wald; cada una sale al pie de la tabla. Lista con nombre: el
#                    nombre es la etiqueta de la fila y el contenido, un término del modelo
#                    (todos sus coeficientes) o nombres de coeficientes (solo esos)
#   diseno:          muestra; por defecto, la principal (svy_modelo)
#   ingreso:         variable de ingreso que usa x_meritocracia
#
# Ingreso: el modelo incluye decil_cat completo (decil 10 y no reporta), pero por las hipótesis
# las pruebas del ingreso usan solo los coeficientes del decil 10. No reporta está para no perder
# casos y no tiene hipótesis propia. wald_decil10() arma esas pruebas.
#
# Ejemplo:
#   m <- estimar(c("decil_cat", "percepcion_meritocracia_c"), controles = TRUE,
#                wald = list("Decil 10" = wald_decil10()))
#   screenreg(extraer_olr(m), digits = 3)

# Coeficientes del decil 10: el efecto principal (sufijo = "") o sus interacciones, por ejemplo
# wald_decil10(":percepcion_meritocracia_c") o wald_decil10(c(":ola_cat2009", ":ola_cat2019"))
wald_decil10 <- function(sufijo = "") paste0("decil_catDecil 10", sufijo)

estimar <- function(predictores, controles = FALSE, x_meritocracia = FALSE, x_anio = FALSE,
                    anio_continuo = FALSE, wald = NULL, diseno = svy_modelo, ingreso = "decil_cat") {
  terminos <- predictores
  var_anio <- if (anio_continuo) "ola_decada" else "ola_cat"
  if (controles)      terminos <- c(terminos, vars_control)
  if (x_anio && anio_continuo) terminos <- c(terminos, "ola_decada")   # último efecto principal
  if (x_meritocracia) terminos <- c(terminos, paste0(ingreso, ":percepcion_meritocracia_c"))
  if (x_anio)         terminos <- c(terminos, paste0(setdiff(predictores, "ola_cat"), ":", var_anio))

  m <- withCallingHandlers(
    svyolr(reformulate(terminos, response = "justicia_f"), design = diseno),
    warning = \(w) if (anio_continuo && grepl("rank-deficient", conditionMessage(w)))
      invokeRestart("muffleWarning")
  )
  if (anio_continuo) stopifnot(!"ola_decada" %in% names(coef(m)))

  # Coeficientes de cada término, por nombre (para prueba_wald)
  X      <- model.matrix(reformulate(terminos), diseno$variables)
  asigna <- attr(X, "assign")
  m$columnas  <- split(colnames(X)[asigna > 0],
                       attr(terms(reformulate(terminos)), "term.labels")[asigna[asigna > 0]])
  m$gl_diseno <- degf(diseno)
  m$n_casos   <- nrow(diseno$variables)
  m$wald      <- wald
  m
}

# prueba_wald: Wald conjunta de un término (todos sus coeficientes) o de coeficientes elegidos
# por nombre, con la varianza del diseño (F con los grados de libertad del diseño, como
# regTermTest). Busca los coeficientes por nombre: regTermTest los busca por posición y falla
# cuando svyolr descarta una columna (m8). Con un coeficiente equivale a su prueba z.
prueba_wald <- function(m, termino) {
  cols <- if (all(termino %in% names(coef(m)))) termino else
    intersect(m$columnas[[termino]], names(coef(m)))
  stopifnot(length(cols) > 0)
  b    <- coef(m)[cols]
  chi  <- drop(b %*% solve(vcov(m)[cols, cols, drop = FALSE], b))
  pf(chi / length(cols), length(cols), m$gl_diseno, lower.tail = FALSE)
}

# extraer_olr: prepara un modelo para screenreg/htmlreg (texreg no trae método para svyolr).
# Prueba z con la varianza del diseño. Al pie: N y el valor p de cada Wald pedida en estimar.
extraer_olr <- function(m) {
  b   <- coef(m)
  se  <- sqrt(diag(vcov(m)))[names(b)]
  gof <- c("N" = m$n_casos)
  for (i in seq_along(m$wald)) {
    gof[paste0("Wald ", names(m$wald)[i], " (p)")] <- prueba_wald(m, m$wald[[i]])
  }
  texreg::createTexreg(coef.names = names(b), coef = b, se = se,
                       pvalues = 2 * pnorm(-abs(b / se)),
                       gof.names = names(gof), gof = unname(gof),
                       gof.decimal = names(gof) != "N")
}

# Etiquetas de los coeficientes. Ojo: screenreg y htmlreg con custom.coef.map omiten los
# coeficientes que no estén aquí (ver la comprobación al final de 3.2).
nombres_coef <- list(
  "decil_catDecil 10"                                  = "Ingreso: decil 10 (H1; ref. deciles 1 a 9)",
  "decil_catNo reporta"                                = "Ingreso: no reporta (H1; ref. deciles 1 a 9)",
  "percepcion_meritocracia_c"                            = "Percepción de meritocracia (H2)",
  "brecha_salarial_c"                                    = "Brecha salarial, log (H4)",
  "ola_cat2009"                                     = "2009 (H5; ref. 1999)",
  "ola_cat2019"                                     = "2019 (H5; ref. 1999)",
  "sexo_fMujer"                                        = "Mujer (ref. hombre)",
  "edad"                                               = "Edad",
  "edad2"                                              = "Edad al cuadrado / 100",
  "educacion"                                          = "Educación superior completa",
  "estatus_subjetivo"                                  = "Estatus subjetivo",
  "posicion_politica_fCentro"                          = "Centro (ref. izquierda)",
  "posicion_politica_fDerecha"                         = "Derecha (ref. izquierda)",
  "posicion_politica_fSin posición"                    = "Sin posición (ref. izquierda)",
  "decil_catDecil 10:percepcion_meritocracia_c"          = "Decil 10 x meritocracia (H3)",
  "decil_catNo reporta:percepcion_meritocracia_c"        = "No reporta x meritocracia (H3)",
  "decil_catDecil 10:ola_cat2009"                   = "Decil 10 x 2009",
  "decil_catNo reporta:ola_cat2009"                 = "No reporta x 2009",
  "decil_catDecil 10:ola_cat2019"                   = "Decil 10 x 2019",
  "decil_catNo reporta:ola_cat2019"                 = "No reporta x 2019",
  "percepcion_meritocracia_c:ola_cat2009"             = "Meritocracia x 2009",
  "percepcion_meritocracia_c:ola_cat2019"             = "Meritocracia x 2019",
  "brecha_salarial_c:ola_cat2009"                     = "Brecha salarial x 2009",
  "brecha_salarial_c:ola_cat2019"                     = "Brecha salarial x 2019",
  "decil_catDecil 10:ola_decada"                       = "Decil 10 x transcurso del tiempo",
  "decil_catNo reporta:ola_decada"                     = "No reporta x transcurso del tiempo",
  "percepcion_meritocracia_c:ola_decada"               = "Meritocracia x transcurso del tiempo",
  "brecha_salarial_c:ola_decada"                       = "Brecha salarial x transcurso del tiempo",
  "Muy injusto|Algo injusto"                           = "Umbral 1|2",
  "Algo injusto|Ni justo ni injusto"                   = "Umbral 2|3",
  "Ni justo ni injusto|Algo justo"                     = "Umbral 3|4",
  "Algo justo|Muy justo"                               = "Umbral 4|5"
)


## 3.2 Lista de modelos ======================
# Todos los modelos en una sola lista, dividida en grupos. Todos usan la muestra principal
# (mismos casos). Referencias: deciles 1 a 9, hombre, izquierda y 1999.
#   principales_control:     m1 a m6, con controles
#   principales_sin_control: m1_b a m5_b, sin controles
#   ola_decadas:             m8, interacciones con el año continuo (ola_decada, cambio lineal):
#                            el efecto principal es el de 1999 y cada interacción, el cambio
#                            por década
#   ola_categorica:          m7, interacciones con el año como factor (ola_cat): el efecto
#                            principal es el de 1999 y cada interacción, la diferencia en 2009 o
#                            2019 respecto de 1999. Va en tabla aparte o anexo
#   por_ola:                 m6 sin el año ni la interacción, estimado por separado en cada ola
#                            (se filtra el diseño, no la base)
# Uso: mods$principales_control$m6. Los nombres de los modelos no se repiten entre grupos
# (04-resultados.qmd los busca por nombre). Para agregar un modelo basta con ponerlo en su grupo.

principales <- c("decil_cat", "percepcion_meritocracia_c", "brecha_salarial_c", "ola_cat")

mods <- list(
  principales_control = list(
    m1 = estimar("decil_cat", controles = TRUE, wald = list("Decil 10" = wald_decil10())),
    m2 = estimar("percepcion_meritocracia_c", controles = TRUE),
    m3 = estimar(c("decil_cat", "percepcion_meritocracia_c"), controles = TRUE, x_meritocracia = TRUE,
                 wald = list("Decil 10 x meritocracia" = wald_decil10(":percepcion_meritocracia_c"))),
    m4 = estimar("brecha_salarial_c", controles = TRUE),
    m5 = estimar("ola_cat", controles = TRUE),
    m6 = estimar(principales, controles = TRUE, x_meritocracia = TRUE,
                 wald = list("Decil 10 x meritocracia" = wald_decil10(":percepcion_meritocracia_c")))
  ),
  principales_sin_control = list(
    m1_b = estimar("decil_cat", controles = FALSE, wald = list("Decil 10" = wald_decil10())),
    m2_b = estimar("percepcion_meritocracia_c", controles = FALSE),
    m3_b = estimar(c("decil_cat", "percepcion_meritocracia_c"), controles = FALSE, x_meritocracia = TRUE,
                   wald = list("Decil 10 x meritocracia" = wald_decil10(":percepcion_meritocracia_c"))),
    m4_b = estimar("brecha_salarial_c", controles = FALSE),
    m5_b = estimar("ola_cat", controles = FALSE)
  ),
  ola_decadas = list(
    m8 = estimar(principales, controles = TRUE, x_anio = TRUE, anio_continuo = TRUE,
                 wald = list("Decil 10 x transcurso del tiempo"     = wald_decil10(":ola_decada"),
                             "Meritocracia x transcurso del tiempo"    = "percepcion_meritocracia_c:ola_decada",
                             "Brecha salarial x transcurso del tiempo" = "brecha_salarial_c:ola_decada"))
  ),
  ola_categorica = list(
    m7 = estimar(principales, controles = TRUE, x_anio = TRUE,
                 wald = list("Decil 10 x año"        = wald_decil10(c(":ola_cat2009", ":ola_cat2019")),
                             "Meritocracia x año"    = "percepcion_meritocracia_c:ola_cat",
                             "Brecha salarial x año" = "brecha_salarial_c:ola_cat"))
  ),
  por_ola = map(set_names(olas), \(o) {
    estimar(c("decil_cat", "percepcion_meritocracia_c", "brecha_salarial_c"), controles = TRUE,
            wald = list("Decil 10" = wald_decil10()), diseno = filter(svy_modelo, ola_cat == o))
  })
)

ext_mods <- map(mods, \(grupo) map(grupo, extraer_olr))

# Lista plana de todos los modelos salvo por_ola (para la tabla general, el RDS y las comprobaciones)
aplanar  <- \(l) list_flatten(l[names(l) != "por_ola"], name_spec = "{inner}")
mods_tab <- aplanar(mods)
ext_tab  <- aplanar(ext_mods)

# Tablas sin las variables de control: se ocultan quitándolas de las etiquetas, y al pie va una
# fila "Controles" (Sí/No). nombres_coef queda completo para la comprobación de abajo.
es_control          <- grepl(paste0("^(", paste(vars_control, collapse = "|"), ")"), names(nombres_coef))
nombres_sin_control <- nombres_coef[!es_control]

fila_controles <- function(modelos) {
  list("Controles" = unname(ifelse(map_lgl(modelos, \(m) "edad" %in% names(coef(m))), "Sí", "No")))
}

# Una tabla por grupo
iwalk(ext_mods, \(ext, grupo) {
  cat("\n#####", grupo, "\n")
  print(screenreg(ext, custom.coef.map = nombres_sin_control,
                  custom.gof.rows = fila_controles(mods[[grupo]]), digits = 3))
})

# Comprobación: todos los coeficientes tienen etiqueta (si falla, agregarlos a nombres_coef)
sin_etiqueta <- setdiff(unlist(map(list_flatten(mods), \(m) names(coef(m)))), names(nombres_coef))
stopifnot(length(sin_etiqueta) == 0)


## 3.3 Prueba de linealidad del cambio entre olas ======================
# m8 supone que cada efecto cambia de forma lineal entre olas. En m7, con olas cada 10 años,
# el cambio es lineal si la diferencia de 2019 es el doble de la de 2009:
#   H0: b(X x 2019) - 2 * b(X x 2009) = 0
# Wald con la varianza del diseño (F, como prueba_wald). Del ingreso se prueba solo el decil 10
# (1 gl). Rechazar H0 indica que el cambio no es lineal: m8 lo resume mal y conviene leer m7.

prueba_linealidad <- function(m, prefijos) {
  b <- coef(m)
  L <- t(sapply(prefijos, \(p) {
    fila <- set_names(numeric(length(b)), names(b))
    cols <- paste0(p, ":ola_cat", c("2009", "2019"))
    stopifnot(all(cols %in% names(b)))
    fila[cols] <- c(-2, 1)
    fila
  }))
  desvio <- drop(L %*% b)
  chi    <- drop(desvio %*% solve(L %*% vcov(m)[names(b), names(b)] %*% t(L), desvio))
  tibble(desvio = paste(f3(desvio), collapse = "; "), gl = nrow(L),
         p = pf(chi / nrow(L), nrow(L), m$gl_diseno, lower.tail = FALSE))
}

tabla_linealidad <- tibble(
  Predictor = c("Ingreso: decil 10", "Percepción de meritocracia", "Brecha salarial"),
  prefijos  = list(wald_decil10(), "percepcion_meritocracia_c",
                   "brecha_salarial_c")
) |>
  mutate(res = map(prefijos, \(p) prueba_linealidad(mods$ola_categorica$m7, p))) |>
  unnest(res) |>
  select(-prefijos)

tabla_linealidad


## 3.4 Modelos de prueba ======================
# Para probar combinaciones sin tocar lo anterior.

m_prueba <- estimar(c("percepcion_meritocracia_c", "ola_cat"), controles = FALSE,
                    x_meritocracia = FALSE)

screenreg(extraer_olr(m_prueba), digits = 3)


# 4. Gráficos ======================

## 4.1 Likert de la variable dependiente ======================
# Barras divergentes: lo injusto a la izquierda del cero y lo justo a la derecha; "ni justo
# ni injusto" se reparte mitad a cada lado. Porcentajes ponderados por ola y de las tres olas
# juntas (Total). Muestra analítica.
# Colores: dos polos (rojo = injusto, azul = justo) y gris en el punto medio.

cats_justicia <- c("Muy injusto", "Algo injusto", "Ni justo ni injusto", "Algo justo", "Muy justo")
cols_justicia <- set_names(c("#ca0020", "#f4a582", "#d9d9d9", "#92c5de", "#0571b0"), cats_justicia)
pal_pres <- c(ciruela = "#4E2C60", naranjo = "#FF7000", fondo = "#F3E6D2")
cols_justicia2 <- set_names(
  c(pal_pres["ciruela"], "#A08999", "#E0D4C3", "#F9AB69", pal_pres["naranjo"]),
  cats_justicia
)

n_ola <- count(cep_modelo, ola_cat) |>
  bind_rows(tibble(ola_cat = "Total", n = nrow(cep_modelo))) |>
  mutate(etiqueta = paste0(ola_cat, "\n(n = ", f0(n), ")"))

datos_likert <- bind_rows(
  as.data.frame(svytable(~ justicia_f + ola_cat, svy_modelo, round = FALSE)),
  as.data.frame(svytable(~ justicia_f, svy_modelo, round = FALSE)) |> mutate(ola_cat = "Total")
) |>
  mutate(cat = factor(justicia_f, levels = cats_justicia),
         ola = factor(as.character(ola_cat), levels = rev(n_ola$ola_cat),
                      labels = rev(n_ola$etiqueta))) |>
  arrange(ola, cat) |>
  group_by(ola) |>
  mutate(
    p      = Freq / sum(Freq),
    inicio = -(sum(p[1:2]) + p[3] / 2),   # cada barra parte en el extremo izquierdo
    xmax   = inicio + cumsum(p),
    xmin   = xmax - p,
    y      = as.numeric(ola)
  ) |>
  ungroup()

# Etiquetas: % injusto (izquierda), % neutro (centro) y % justo (derecha)
pct_es <- label_percent(accuracy = 0.1, decimal.mark = ",")

lab_likert <- datos_likert |>
  group_by(ola, y) |>
  summarise(injusto = sum(p[1:2]), neutro = p[3], justo = sum(p[4:5]),
            izq = min(xmin), der = max(xmax), .groups = "drop")

g_likert <- ggplot(datos_likert) +
  geom_vline(xintercept = 0, linewidth = 0.35, colour = "grey30") +   # detrás de las barras
  geom_rect(aes(xmin = xmin, xmax = xmax, ymin = y - 0.35, ymax = y + 0.35, fill = cat),
            colour = "white", linewidth = 0.6) +
  geom_text(data = lab_likert, aes(x = izq - 0.02, y = y, label = pct_es(injusto)),
            hjust = 1, size = 3.3, colour = "grey20") +
  geom_text(data = lab_likert, aes(x = 0, y = y, label = pct_es(neutro)),
            size = 3, colour = "grey20") +
  geom_text(data = lab_likert, aes(x = der + 0.02, y = y, label = pct_es(justo)),
            hjust = 0, size = 3.3, colour = "grey20") +
  scale_fill_manual(values = cols_justicia2, drop = FALSE) +
  scale_x_continuous(labels = \(z) label_percent(accuracy = 1)(abs(z)), limits = c(-0.85, 0.85),
                     breaks = seq(-0.75, 0.75, 0.25)) +
  scale_y_continuous(breaks = seq_along(levels(datos_likert$ola)),
                     labels = levels(datos_likert$ola), expand = expansion(add = 0.5)) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(x = NULL, y = NULL, fill = NULL,
       caption = paste("Porcentajes ponderados. Muestra analítica. Fuente: Encuestas CEP 39 (1999),",
                       "59 (2009) y 83 (2019).")) +
  theme_minimal() +
  theme(legend.position = "bottom",
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line(colour = "grey92"),
        axis.text.y = element_text(size = 10, colour = "grey20"),
        plot.caption = element_text(size = 8, colour = "grey40", hjust = 1))

g_likert

ggsave(file.path(dir_figuras, "02_justicia_likert.png"), g_likert,
       width = 18, height = 10, units = "cm", dpi = 300, bg = "white")


## 4.2 Forest plot del modelo 6 ======================
# OR = exp(b); IC 95 % = exp(b ± 1,96 EE), con el EE del diseño muestral. Eje X en escala
# logarítmica para que OR = 0,5 y OR = 2 queden a la misma distancia de 1.

coefs_olr <- function(m) {
  b        <- coef(m)
  umbrales <- grep("|", names(b), fixed = TRUE, value = TRUE)
  list(b = b, V = vcov(m), umbrales = umbrales, betas = setdiff(names(b), umbrales))
}

datos_or <- function(m) {
  cf <- coefs_olr(m)
  tibble(termino = cf$betas, b = cf$b[cf$betas], se = sqrt(diag(cf$V))[cf$betas]) |>
    mutate(
      or       = exp(b),
      li       = exp(b - 1.96 * se),
      ls       = exp(b + 1.96 * se),
      p        = 2 * pnorm(-abs(b / se)),
      etiqueta = unlist(nombres_coef[termino]),
      bloque   = coalesce(str_extract(etiqueta, "H\\d"), "Controles") |>
        factor(levels = c("H1", "H2", "H3", "H4", "H5", "Controles")),
      etiqueta = fct_rev(fct_inorder(etiqueta)),
      sig      = if_else(p < 0.05, "p < 0,05", "No significativo")
    )
}

graf_forest <- function(datos, nota) {
  ggplot(datos, aes(x = or, y = etiqueta, colour = sig)) +
    geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
    geom_errorbar(aes(xmin = li, xmax = ls), width = 0.2, orientation = "y") +
    geom_point(size = 2.2) +
    scale_x_log10(breaks = c(0.25, 0.5, 0.7, 1, 1.4, 2, 4),
                  labels = label_number(decimal.mark = ",")) +
    scale_colour_manual(values = c("p < 0,05" = "#0571b0", "No significativo" = "grey60")) +
    labs(x = "Odds ratio (escala logarítmica)", y = NULL, colour = NULL,
         caption = paste(nota, "Regresión logística ordinal con diseño muestral complejo; IC 95 %.",
                         "OR > 1: respuestas más cercanas a \"muy justo\".")) +
    theme_minimal() +
    theme(legend.position = "bottom",
          panel.grid.minor = element_blank(),
          strip.text.y = element_text(angle = 0),
          plot.caption = element_text(size = 8, colour = "grey40"))
}

g_forest <- graf_forest(datos_or(mods$principales_control$m6), "Modelo 6.") +
  geom_text(aes(label = f2(or)), vjust = -0.8, size = 2.8, show.legend = FALSE) +
  facet_grid(bloque ~ ., scales = "free_y", space = "free_y")

g_forest

ggsave(file.path(dir_figuras, "02_forest_m6.png"), g_forest,
       width = 18, height = 14, units = "cm", dpi = 300, bg = "white")


## 4.3 Forest plot por ola ======================

g_forest_olas <- map_dfr(mods$por_ola, datos_or, .id = "ola_cat") |>
  graf_forest("Modelos por ola.") +
  facet_grid(bloque ~ ola_cat, scales = "free_y", space = "free_y")

g_forest_olas

ggsave(file.path(dir_figuras, "02_forest_olas.png"), g_forest_olas,
       width = 24, height = 14, units = "cm", dpi = 300, bg = "white")


## 4.4 Probabilidades predichas según la brecha y meritocracia, por ola ======================
# P(Y <= k) = logit^-1(umbral_k - Xb); la probabilidad de cada categoría es la diferencia
# entre acumuladas consecutivas. Las bandas (IC 95 %) se obtienen simulando 1.000 vectores
# de coeficientes de una normal con la matriz de varianzas del diseño.
# Olas: m8 (interacciones x año continuo) para el texto principal (archivos _m8) y m7
# (interacciones x año categórico) para el anexo (archivos sin sufijo, los que cita hoy
# 04-resultados.qmd).
# Las covariables fijas toman los mismos valores en las tres olas (media o moda de la muestra
# analítica completa), así las diferencias entre paneles vienen solo de los coeficientes.
# Total: m6. Promedio de las predicciones de las tres olas, ponderado por el peso de cada
# ola en la muestra analítica (expandida).

set.seed(555)

moda <- function(x) names(which.max(table(x)))

grilla_pred <- function(var_x, n_puntos = 50) {

  # Valores fijos: media de las continuas, moda de las binarias y factores
  base <- tibble(
    decil_cat               = factor(moda(cep_modelo$decil_cat), levels = levels(cep_modelo$decil_cat)),
    percepcion_meritocracia_c = mean(cep_modelo$percepcion_meritocracia_c),
    brecha_salarial_c         = mean(cep_modelo$brecha_salarial_c),
    sexo_f                  = factor(moda(cep_modelo$sexo_f), levels = levels(cep_modelo$sexo_f)),
    edad                    = mean(cep_modelo$edad),
    educacion               = as.numeric(moda(cep_modelo$educacion)),
    estatus_subjetivo       = mean(cep_modelo$estatus_subjetivo),
    posicion_politica_f     = factor(moda(cep_modelo$posicion_politica_f),
                                     levels = levels(cep_modelo$posicion_politica_f))
  ) |>
    mutate(edad2 = edad^2 / 100) |>
    select(-all_of(var_x))

  rango <- range(cep_modelo[[var_x]])

  expand_grid(
    ola_cat = factor(olas, levels = olas),
    !!var_x   := seq(rango[1], rango[2], length.out = n_puntos)
  ) |>
    bind_cols(base)
}

# Probabilidades de cada fila de la grilla con los coeficientes estimados (sim = 1) y con
# n_sim simulaciones (sim > 1). var_grupo: variable de la grilla que se conserva en la
# columna "grupo" (por ejemplo, decil_cat en 4.9).
sim_probs <- function(m, grilla, var_x, n_sim = 1000, var_grupo = NULL) {
  grilla <- mutate(grilla, ola_decada = (as.numeric(as.character(ola_cat)) - 1999) / 10)   # para m8
  cf   <- coefs_olr(m)
  X    <- model.matrix(delete.response(terms(m)), grilla)[, cf$betas, drop = FALSE]
  sims <- rbind(cf$b, MASS::mvrnorm(n_sim, cf$b, cf$V))

  map_dfr(seq_len(nrow(sims)), \(s) {
    eta  <- drop(X %*% sims[s, cf$betas])
    acum <- plogis(outer(-eta, sims[s, cf$umbrales], "+"))
    p    <- cbind(acum, 1) - cbind(0, acum)
    colnames(p) <- cats_justicia
    as_tibble(p) |>
      mutate(ola_cat = as.character(grilla$ola_cat), x = grilla[[var_x]], sim = s,
             grupo = if (is.null(var_grupo)) NA_character_ else as.character(grilla[[var_grupo]]))
  }) |>
    pivot_longer(all_of(cats_justicia), names_to = "categoria", values_to = "p")
}

# Media que se restó al centrar una variable _c (01_preparacion.R, 2.11)
media_centrado <- function(var_c) {
  as.numeric(cep_modelo[[sub("_c$", "", var_c)]] - cep_modelo[[var_c]])[1]
}

# var_x es la variable centrada (_c); en el resultado, x vuelve a la escala original.
# m_olas: modelo de los paneles por ola (m8 por defecto; m7 para el anexo).
predecir <- function(var_x, m_olas = mods$ola_decadas$m8, n_sim = 1000) {
  grilla   <- grilla_pred(var_x)
  peso_ola <- prop.table(svytable(~ ola_cat, svy_modelo))
  media_x  <- media_centrado(var_x)

  pred_olas <- sim_probs(m_olas, grilla, var_x, n_sim)

  pred_total <- sim_probs(mods$principales_control$m6, grilla, var_x, n_sim) |>
    group_by(sim, x, categoria) |>
    summarise(p = sum(p * peso_ola[ola_cat]), .groups = "drop") |>
    mutate(ola_cat = "Total")

  bind_rows(pred_olas, pred_total) |>
    group_by(ola_cat, x, categoria) |>
    summarise(prob = p[sim == 1],
              li   = quantile(p[sim > 1], 0.025),
              ls   = quantile(p[sim > 1], 0.975), .groups = "drop") |>
    mutate(categoria = factor(categoria, levels = cats_justicia),
           x         = x + media_x)
}

# En las líneas el gris claro de "ni justo ni injusto" casi no se ve: se oscurece
cols_lineas <- replace(cols_justicia, "Ni justo ni injusto", "#7f7f7f")

graf_pred <- function(datos, etiqueta_x, nota) {
  ggplot(datos, aes(x = x, y = prob, colour = categoria, fill = categoria)) +
    geom_ribbon(aes(ymin = li, ymax = ls), alpha = 0.15, colour = NA) +
    geom_line(linewidth = 0.9) +
    scale_colour_manual(values = cols_lineas) +
    scale_fill_manual(values = cols_lineas) +
    scale_y_continuous(labels = label_percent(decimal.mark = ",")) +
    guides(colour = guide_legend(nrow = 1), fill = guide_legend(nrow = 1)) +
    labs(x = etiqueta_x, y = "Probabilidad predicha", colour = NULL, fill = NULL,
         caption = paste(nota, "Resto de las covariables en su media o moda; bandas: IC 95 %",
                         "(1.000 simulaciones).")) +
    theme_minimal() +
    theme(legend.position = "bottom",
          panel.grid.minor = element_blank(),
          plot.caption = element_text(size = 8, colour = "grey40"))
}

graf_pred_olas <- function(pred, etiqueta_x, nota) {
  pred |>
    filter(ola_cat != "Total") |>
    graf_pred(etiqueta_x, nota) +
    facet_wrap(~ ola_cat, nrow = 1)
}

# Variable del eje X: Brecha salarial. m8 (texto principal) y m7 (anexo)
pred_brecha    <- predecir("brecha_salarial_c")
pred_brecha_m7 <- predecir("brecha_salarial_c", mods$ola_categorica$m7)

g_pred_olas    <- graf_pred_olas(pred_brecha, "Brecha salarial percibida", "Modelo 8.")
g_pred_olas_m7 <- graf_pred_olas(pred_brecha_m7, "Brecha salarial percibida", "Modelo 7.")

g_pred_olas
g_pred_olas_m7

ggsave(file.path(dir_figuras, "02_pred_brecha_olas_m8.png"), g_pred_olas,
       width = 24, height = 11, units = "cm", dpi = 300, bg = "white")
ggsave(file.path(dir_figuras, "02_pred_brecha_olas.png"), g_pred_olas_m7,
       width = 24, height = 11, units = "cm", dpi = 300, bg = "white")


# Variable del eje X: Percepción de meritocracia. m8 (texto principal) y m7 (anexo)
pred_merit    <- predecir("percepcion_meritocracia_c")
pred_merit_m7 <- predecir("percepcion_meritocracia_c", mods$ola_categorica$m7)

g_pred_olas_merit    <- graf_pred_olas(pred_merit, "Percepción de meritocracia", "Modelo 8.")
g_pred_olas_merit_m7 <- graf_pred_olas(pred_merit_m7, "Percepción de meritocracia", "Modelo 7.")

g_pred_olas_merit
g_pred_olas_merit_m7

ggsave(file.path(dir_figuras, "02_pred_merit_olas_m8.png"), g_pred_olas_merit,
       width = 24, height = 11, units = "cm", dpi = 300, bg = "white")
ggsave(file.path(dir_figuras, "02_pred_merit_olas.png"), g_pred_olas_merit_m7,
       width = 24, height = 11, units = "cm", dpi = 300, bg = "white")





## 4.5 Probabilidades predichas según la brecha y meritocracia, total ======================

# Brecha 
g_pred_total <- pred_brecha |>
  filter(ola_cat == "Total") |>
  graf_pred("Brecha salarial percibida", "Modelo 6.")

g_pred_total

ggsave(file.path(dir_figuras, "02_pred_brecha_total.png"), g_pred_total,
       width = 18, height = 12, units = "cm", dpi = 300, bg = "white")


# Meritocracia
g_pred_total_merit <- pred_merit  |>
  filter(ola_cat == "Total") |>
  graf_pred("Percepción de meritocracia", "Modelo 6.")

g_pred_total_merit

ggsave(file.path(dir_figuras, "02_pred_merit_total.png"), g_pred_total_merit,
       width = 18, height = 12, units = "cm", dpi = 300, bg = "white")




## 4.8 Diferencias en P(algo o muy justo) según variables categóricas ======================
# Para cada año, P(algo o muy justo) de cada categoría menos la de la categoría de referencia,
# en puntos porcentuales. Sale de un modelo con interacciones x año (un solo modelo con las tres
# olas), así la diferencia puede cambiar entre años: m8 para el texto principal (archivo _m8) y
# m7 para el anexo (archivo sin sufijo). Usa sim_probs (4.4): covariables fijas en su media o
# moda; IC 95 % con 1.000 simulaciones.
# Medida: decil_cat.

# Valores fijos de las covariables del modelo
valores_base <- function(d) {
  moda_f <- function(x) factor(moda(x), levels = levels(x))
  tibble(
    decil_cat               = moda_f(d$decil_cat),
    percepcion_meritocracia_c = mean(d$percepcion_meritocracia_c),
    brecha_salarial_c         = mean(d$brecha_salarial_c),
    sexo_f                  = moda_f(d$sexo_f),
    edad                    = mean(d$edad),
    educacion               = as.numeric(moda(d$educacion)),
    estatus_subjetivo       = mean(d$estatus_subjetivo),
    posicion_politica_f     = moda_f(d$posicion_politica_f)
  ) |>
    mutate(edad2 = edad^2 / 100)
}

# Diferencias simuladas: una fila por simulación, año y categoría (sin la de referencia)
sims_diferencias <- function(m, var, d, n_sim = 1000) {
  niveles <- levels(d[[var]])
  grilla  <- expand_grid(ola_cat = factor(olas, levels = olas),
                         !!var     := factor(niveles, levels = niveles)) |>
    bind_cols(select(valores_base(d), -all_of(var)))

  sim_probs(m, grilla, var, n_sim) |>
    filter(categoria %in% c("Algo justo", "Muy justo")) |>
    group_by(sim, ola_cat, x) |>
    summarise(p = sum(p), .groups = "drop") |>
    group_by(sim, ola_cat) |>
    mutate(dif = p - p[x == niveles[1]]) |>
    ungroup() |>
    filter(x != niveles[1]) |>
    mutate(x = factor(x, levels = niveles))
}

# Gráfico: un panel por año (uno sobre otro); en cada panel, una fila por categoría
graf_diferencias <- function(m, var, d, etiqueta_x, nota) {
  ref <- levels(d[[var]])[1]

  datos <- sims_diferencias(m, var, d) |>
    group_by(ola_cat, x) |>
    summarise(li  = quantile(dif[sim > 1], 0.025),
              ls  = quantile(dif[sim > 1], 0.975),
              dif = dif[sim == 1], .groups = "drop") |>   # dif al final: si no, pisa las simulaciones
    mutate(sig      = if_else(li > 0 | ls < 0, "IC 95 % no incluye 0", "IC 95 % incluye 0"),
           etiqueta = paste0(if_else(dif > 0, "+", ""), num(100 * dif, 1), " pp"),
           x        = fct_rev(x))

  ggplot(datos, aes(x = dif, y = x, colour = sig)) +
    geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
    geom_linerange(aes(xmin = li, xmax = ls), linewidth = 1.1) +
    geom_point(size = 3.2) +
    geom_label(aes(label = etiqueta), vjust = -0.6, size = 3.2, fill = "white",
               label.size = 0, label.padding = unit(0.1, "lines"), show.legend = FALSE) +
    facet_grid(ola_cat ~ ., switch = "y") +
    scale_colour_manual(values = c("IC 95 % no incluye 0" = "#0571b0", "IC 95 % incluye 0" = "grey60")) +
    scale_x_continuous(labels = \(z) paste0(num(100 * z, 0), " pp")) +
    scale_y_discrete(expand = expansion(add = 0.7)) +
    labs(x = paste0("Diferencia en P(algo o muy justo) respecto de \"", ref, "\""),
         y = NULL, colour = NULL,
         caption = str_wrap(paste(nota, "Resto de las covariables en su media o moda;",
                                  "IC 95 % (1.000 simulaciones)."), 90)) +
    theme_minimal() +
    theme(legend.position = "bottom",
          panel.grid.minor = element_blank(),
          panel.grid.major.y = element_blank(),
          panel.spacing.y = unit(0.8, "lines"),
          strip.placement = "outside",
          strip.text.y.left = element_text(angle = 0, face = "bold", size = 10),
          axis.text.y = element_text(size = 10, colour = "grey20"),
          plot.caption = element_text(size = 8, colour = "grey40"),
          plot.caption.position = "plot")
}

g_dif_decil    <- graf_diferencias(mods$ola_decadas$m8, "decil_cat", cep_modelo, "Ingreso", "Modelo 8.")
g_dif_decil_m7 <- graf_diferencias(mods$ola_categorica$m7, "decil_cat", cep_modelo, "Ingreso", "Modelo 7.")

g_dif_decil
g_dif_decil_m7

ggsave(file.path(dir_figuras, "02_dif_decil_cat_m8.png"), g_dif_decil,
       width = 16, height = 14, units = "cm", dpi = 300, bg = "white")
ggsave(file.path(dir_figuras, "02_dif_decil_cat.png"), g_dif_decil_m7,
       width = 16, height = 14, units = "cm", dpi = 300, bg = "white")


## 4.9 Interacción entre ingreso y meritocracia ======================
# P(algo o muy justo) según la percepción de meritocracia, una línea por categoría de ingreso.
# Modelo 6 (incluye ingreso x meritocracia, H3). Promedio de las tres olas ponderado por el peso
# de cada ola, como en 4.5; resto de las covariables en su media o moda; IC 95 % con 1.000
# simulaciones. Si las líneas son paralelas, no hay interacción: la meritocracia se asocia igual
# con la preferencia en todas las categorías de ingreso.

pred_interaccion <- local({
  niveles  <- levels(cep_modelo$decil_cat)
  rango    <- range(cep_modelo$percepcion_meritocracia_c)
  peso_ola <- prop.table(svytable(~ ola_cat, svy_modelo))

  grilla <- expand_grid(
    ola_cat                   = factor(olas, levels = olas),
    decil_cat                 = factor(niveles, levels = niveles),
    percepcion_meritocracia_c = seq(rango[1], rango[2], length.out = 50)
  ) |>
    bind_cols(select(valores_base(cep_modelo), -decil_cat, -percepcion_meritocracia_c))

  sim_probs(mods$principales_control$m6, grilla, "percepcion_meritocracia_c",
            var_grupo = "decil_cat") |>
    filter(categoria %in% c("Algo justo", "Muy justo")) |>
    group_by(sim, ola_cat, x, grupo) |>
    summarise(p = sum(p), .groups = "drop") |>
    group_by(sim, x, grupo) |>
    summarise(p = sum(p * peso_ola[ola_cat]), .groups = "drop") |>
    group_by(x, grupo) |>
    summarise(prob = p[sim == 1],
              li   = quantile(p[sim > 1], 0.025),
              ls   = quantile(p[sim > 1], 0.975), .groups = "drop") |>
    mutate(x     = x + media_centrado("percepcion_meritocracia_c"),
           grupo = factor(grupo, levels = niveles))
})

cols_ingreso <- c("Deciles 1 a 9" = "grey45", "Decil 10" = "#4E2C60", "No reporta" = "#FF7000")

g_interaccion <- ggplot(pred_interaccion, aes(x = x, y = prob, colour = grupo, fill = grupo)) +
  geom_ribbon(aes(ymin = li, ymax = ls), alpha = 0.12, colour = NA) +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = cols_ingreso) +
  scale_fill_manual(values = cols_ingreso) +
  scale_y_continuous(labels = label_percent(decimal.mark = ",")) +
  labs(x = "Percepción de meritocracia", y = "P(algo o muy justo)", colour = "Ingreso",
       fill = "Ingreso",
       caption = paste("Modelo 6. Promedio ponderado de las tres olas. Resto de las covariables",
                       "en su media o moda; bandas: IC 95 % (1.000 simulaciones).")) +
  theme_minimal() +
  theme(legend.position = "bottom",
        panel.grid.minor = element_blank(),
        plot.caption = element_text(size = 8, colour = "grey40"))

g_interaccion

ggsave(file.path(dir_figuras, "02_interaccion_ingreso_merit.png"), g_interaccion,
       width = 18, height = 12, units = "cm", dpi = 300, bg = "white")


# 5. Guardado de tablas ======================
# Todas las tablas en HTML (output/tablas/) y en un solo archivo RDS.
# De los modelos se guarda solo lo que usa la tabla (createTexreg), sin los microdatos.
# Los capítulos leen 02_tablas.rds:
#   04-resultados.qmd y presentacion.qmd: elemento "resultados"
#   03-metodologia.qmd y a-materiales.qmd: elemento "metodologia"

## 5.1 HTML ======================

# gtsave(gt_pond, file.path(dir_tablas, "02_descriptivos_ponderados.html"))
gtsave(gt_cor, file.path(dir_tablas, "02_matriz_correlaciones.html"))
gtsave(gt_met_na, file.path(dir_tablas, "02_tabla_metodologia_perdidos.html"))

print(dfs, method = "render", headings = FALSE, footnote = NA, bootstrap.css = FALSE,
      file = file.path(dir_tablas, "02_dfsummary.html"))

htmlreg(ext_tab, file = file.path(dir_tablas, "02_modelos_ordinal.html"),
        custom.model.names = names(ext_tab), custom.coef.map = nombres_sin_control,
        custom.gof.rows = fila_controles(mods_tab),
        caption = "Regresión logística ordinal (log-odds)",
        caption.above = TRUE, digits = 3,
        custom.note = paste("%stars. En m7, los efectos principales de H1 a H3 son los",
                            "de 1999 y las interacciones, la diferencia respecto de 1999.",
                            "En m8, las interacciones son el cambio por década."))

htmlreg(ext_mods$por_ola, file = file.path(dir_tablas, "02_modelos_por_ola.html"),
        custom.model.names = names(ext_mods$por_ola), custom.coef.map = nombres_coef,
        caption = "Regresión logística ordinal por ola (log-odds)",
        caption.above = TRUE, digits = 3)


## 5.2 RDS ======================

tablas <- list(
  resultados = list(
    # ponderados    = gt_pond,
    correlaciones   = gt_cor,
    modelos         = ext_tab,
    nombres_coef    = nombres_coef,
    linealidad      = tabla_linealidad
  ),
  metodologia = list(
    dfsummary          = dfs,
    perdidos           = gt_met_na,
    muestra_n          = muestra_n
  ),
  modelos_ola = ext_mods$por_ola
)

saveRDS(tablas, file.path(dir_tablas, "02_tablas.rds"))


## 5.3 Resultados en texto para Claude ======================
# Un solo archivo Markdown con las tablas en texto plano, para subirlo a Claude (chat o Cowork)
# al redactar resultados y discusión. 03_anexos.R le agrega los modelos de robustez.
# Queda en output/, que no se versiona.

archivo_claude <- here("output", "resultados_para_claude.md")

# Escribe un bloque: título, nota y la tabla en texto (screenreg o data frame)
escribir_bloque <- function(titulo, tabla, nota = NULL, append = TRUE) {
  ancho <- options(width = 250)   # para que las tablas anchas no se corten en dos bloques
  on.exit(options(ancho))
  texto <- if (is.data.frame(tabla)) {
    capture.output(print(as.data.frame(tabla), row.names = FALSE))
  } else {
    capture.output(print(tabla))
  }
  write_lines(c(paste("##", titulo), "", nota, if (!is.null(nota)) "", "```", texto, "```", ""),
              archivo_claude, append = append)
}

write_lines(c(
  "# Resultados de los modelos",
  "",
  paste0("Generado por procesamiento/02_analisis.R el ", Sys.Date(), "."),
  "",
  "- Variable dependiente: justicia de mercado en salud, cinco categorías (muy injusto a muy justo).",
  "- Modelo: regresión logística ordinal con diseño muestral complejo (svyolr, odds proporcionales).",
  "- Coeficientes en log-odds; positivo = respuestas más cercanas a \"muy justo\". OR = exp(b).",
  "- Errores estándar entre paréntesis; prueba z. *** p < 0,001; ** p < 0,01; * p < 0,05.",
  "- Referencias: deciles 1 a 9, hombre, izquierda, 1999.",
  "- Meritocracia y brecha (_c) centradas en su media ponderada de la muestra analítica.",
  "- \"Wald X (p)\": valor p de la prueba de Wald de X. En el ingreso se prueban solo los coeficientes",
  "  del decil 10 (no reporta está para no perder casos y no tiene hipótesis propia).",
  "- En el modelo con interacciones x año, el efecto principal es el de 1999 y cada interacción,",
  "  la diferencia respecto de 1999.",
  "- En el modelo con interacciones x década (ola_decada = 0, 1, 2), el efecto principal es el de 1999",
  "  y cada interacción, el cambio del efecto por década (supone un cambio lineal).",
  ""
), archivo_claude)

escribir_bloque("Especificación de cada modelo",
                imap_dfr(mods_tab, \(m, nombre) {
                  etiquetas <- attr(terms(m), "term.labels")   # otro nombre: tibble pisaría "terminos"
                  tibble(modelo    = nombre,
                         terminos  = paste(setdiff(etiquetas, vars_control), collapse = " + "),
                         controles = if (all(vars_control %in% etiquetas)) "Sí" else "No")
                }),
                nota = "Términos de cada modelo de la tabla siguiente (los controles se resumen en la última columna).")

escribir_bloque("Modelos principales",
                screenreg(ext_tab, custom.coef.map = nombres_coef, digits = 3),
                nota = "Muestra principal; todos los modelos usan los mismos casos.")

escribir_bloque("Modelos por ola",
                screenreg(ext_mods$por_ola, custom.coef.map = nombres_coef, digits = 3),
                nota = paste("Un modelo estimado por separado en cada ola. Los coeficientes no se",
                             "comparan directamente entre olas (escala distinta en cada modelo)."))

escribir_bloque("Prueba de linealidad del cambio entre olas",
                tabla_linealidad,
                nota = paste("En m7: H0 b(X x 2019) - 2 b(X x 2009) = 0 (cambio lineal, lo que supone m8).",
                             "desvio: estimación del contraste (log-odds). Rechazar H0: el cambio no es lineal."))

datos_dif <- function(g) {
  g$data |>
    transmute(anio = ola_cat, categoria = x,
              dif_pp = round(100 * dif, 1), li_pp = round(100 * li, 1), ls_pp = round(100 * ls, 1))
}
nota_dif <- paste("Diferencia respecto de deciles 1 a 9, en puntos porcentuales, con IC 95 %",
                  "(1.000 simulaciones). Resto de covariables en media o moda.")

escribir_bloque("Diferencias en P(algo o muy justo) según ingreso, por año (modelo 8)",
                datos_dif(g_dif_decil), nota = paste("Modelo 8 (año continuo).", nota_dif))

escribir_bloque("Diferencias en P(algo o muy justo) según ingreso, por año (modelo 7)",
                datos_dif(g_dif_decil_m7), nota = paste("Modelo 7 (año categórico).", nota_dif))

escribir_bloque("Interacción ingreso x meritocracia: P(algo o muy justo) en el mínimo y el máximo de meritocracia",
                pred_interaccion |>
                  filter(x %in% range(x)) |>
                  transmute(ingreso = grupo, meritocracia = round(x, 2),
                            prob_pct = round(100 * prob, 1), li_pct = round(100 * li, 1),
                            ls_pct = round(100 * ls, 1)) |>
                  arrange(ingreso, meritocracia),
                nota = paste("Modelo 6. Promedio ponderado de las tres olas. Resto de covariables en",
                             "media o moda. IC 95 % (1.000 simulaciones)."))

# Probabilidades predichas en el mínimo y el máximo de la variable del eje X
extremos_pred <- function(pred, nombre_x) {
  pred |>
    group_by(ola_cat) |>
    filter(x %in% range(x)) |>
    ungroup() |>
    transmute(anio = ola_cat, !!nombre_x := round(x, 2), categoria,
              prob_pct = round(100 * prob, 1), li_pct = round(100 * li, 1),
              ls_pct = round(100 * ls, 1)) |>
    arrange(anio, .data[[nombre_x]], categoria)
}

nota_pred <- paste("Total: promedio ponderado de las olas con m6 (4.5).",
                   "Resto de covariables en media o moda. IC 95 % (1.000 simulaciones).")

escribir_bloque("Probabilidades predichas en el mínimo y el máximo de la brecha salarial (modelo 8)",
                extremos_pred(pred_brecha, "brecha"),
                nota = paste("Brecha en log. Años: modelo 8.", nota_pred))

escribir_bloque("Probabilidades predichas en el mínimo y el máximo de la brecha salarial (modelo 7)",
                extremos_pred(filter(pred_brecha_m7, ola_cat != "Total"), "brecha"),
                nota = "Brecha en log. Años: modelo 7. IC 95 % (1.000 simulaciones).")

escribir_bloque("Probabilidades predichas en el mínimo y el máximo de la percepción de meritocracia (modelo 8)",
                extremos_pred(pred_merit, "meritocracia"),
                nota = paste("Escala de 1 a 5. Años: modelo 8.", nota_pred))

escribir_bloque("Probabilidades predichas en el mínimo y el máximo de la percepción de meritocracia (modelo 7)",
                extremos_pred(filter(pred_merit_m7, ola_cat != "Total"), "meritocracia"),
                nota = "Escala de 1 a 5. Años: modelo 7. IC 95 % (1.000 simulaciones).")
