# ARCHIVO: 02_analisis.R ======================

# El siguiente script aborda:
# 0. Configuración, medidas y muestras analíticas
# 1. Tablas (casos perdidos y dfSummary)
# 2. Cruces bivariados (matriz de correlaciones)
# 3. Modelos (regresión logística ordinal con diseño muestral complejo, svyolr)
# 4. Gráficos
# 5. Guardado de tablas



# 0. Librerías y configuraciones ======================

if(!require('pacman')) install.packages('pacman')

pacman::p_load(
  tidyverse,
  here,
  srvyr,
  survey,
  polycor,
  texreg,
  gt,
  scales,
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
# Educación (H1b) y posición política (H3) son variables principales, no controles.

vars_control <- c("sexo_f", "edad", "edad2", "estatus_subjetivo")

vars_comunes <- c("justicia_f", "decil_cat", "educacion", "percepcion_meritocracia",
                  "posicion_politica_f", "brecha_salarial", "ola_cat", vars_control)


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
  "Educación (H1b)",                                 "educacion",
  "Percepción de meritocracia (H2a)",                "percepcion_meritocracia",
  "Posición política (H3)",                          "posicion_politica_f",
  "Ingreso percibido del presidente de empresa",     "ingreso_gerente",
  "Ingreso percibido del obrero",                    "ingreso_obrero",
  "Brecha salarial percibida (H4)",                  "brecha_salarial",
  "Estatus social subjetivo",                        "estatus_subjetivo",
  "Sexo",                                            "sexo_f",
  "Edad",                                            "edad"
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
    "no reporta y no salen de la muestra analítica. En la posición política, el no sabe y el no ",
    "contesta quedan en la categoría sin posición. La última fila muestra los casos ",
    "completos (no perdidos) en todas las variables del modelo."))

gt_met_na


## 1.2 dfSummary ======================
# Tabla principal de las variables del modelo, en la muestra analítica, sin ponderar.
# 03-metodologia.qmd lee el elemento "metodologia" de 02_tablas.rds.

datos_dfs <- cep_modelo |>
  transmute(
    `Justicia de mercado en salud`             = justicia_f,
    `Ingreso (H1a)`                            = decil_cat,
    `Educación superior completa (H1b)`        = factor(educacion, levels = 0:1, labels = c("No", "Sí")),
    `Percepción de meritocracia (H2a)`         = as.numeric(percepcion_meritocracia),
    `Posición política (H3)`                   = posicion_politica_f,
    `Brecha salarial percibida, log (H4)`      = as.numeric(brecha_salarial),
    `Año de la encuesta (H5)`                  = ola_cat,
    `Estatus social subjetivo`                 = as.numeric(estatus_subjetivo),
    `Sexo`                                     = sexo_f,
    `Edad`                                     = as.numeric(edad)
  ) |>
  as.data.frame()

st_options(lang = "es")

# dfSummary llama a par() para sus gráficos antes de abrir su propio dispositivo: sin un
# dispositivo abierto, R crea Rplots.pdf. pdf(NULL) es un dispositivo que no escribe archivo.
pdf(NULL)
dfs <- dfSummary(datos_dfs, varnumbers = FALSE, labels.col = FALSE, valid.col = FALSE, na.col = FALSE,
                 graph.magnif = 0.8, round.digits = 2, max.distinct.values = 10)
invisible(dev.off())

dfs




# 2. Cruces bivariados ======================

## 2.1 Matriz de correlaciones ======================
# Muestra analítica, sin ponderar. hetcor elige el coeficiente según el tipo
# de cada par de variables:
#   numérica - numérica: Pearson
#   numérica - ordinal:  polyserial (biserial si la ordinal es binaria)
#   ordinal  - ordinal:  policórica (tetracórica si ambas son binarias)
# Las ordinales deben ser factores ordenados. La meritocracia, la brecha, la edad y el estatus
# se tratan como numéricos, igual que en los modelos. El año no entra. Del ingreso entra solo
# el decil 10 (binaria): no reporta es excluyente con él y la tetracórica entre ambas sería -1
# por construcción. La posición política (nominal) entra como una dummy por categoría (cada una
# frente al resto); por la misma razón, las celdas entre sus categorías quedan en blanco.

cats_pospol <- levels(cep_modelo$posicion_politica_f)
dummies_pospol <- map(set_names(cats_pospol, paste("Posición política:", tolower(cats_pospol))),
                      \(k) factor(cep_modelo$posicion_politica_f == k, ordered = TRUE))

datos_cor <- cep_modelo|>
  transmute(
    `Justicia de mercado en salud` = justicia_f,
    `Ingreso: decil 10`            = factor(decil_10, ordered = TRUE),
    `Educación superior`           = factor(educacion, ordered = TRUE),
    `Percepción de meritocracia`   = as.numeric(percepcion_meritocracia),
    !!!dummies_pospol,
    `Brecha salarial (log)`        = as.numeric(brecha_salarial),
    `Mujer`                        = factor(sexo_f == "Mujer", ordered = TRUE),
    `Edad`                         = as.numeric(edad),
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
es_pospol <- startsWith(rownames(celdas), "Posición política:")
celdas[es_pospol, es_pospol] <- ""
diag(celdas) <- "1"

gt_cor <- as_tibble(celdas, rownames = "Variable") |>
  gt() |>
  fmt_passthrough(columns = everything(), escape = FALSE) |>
  cols_align(align = "center", columns = -Variable) |>
  tab_header(title = "Matriz de correlaciones",
             subtitle = paste0("Muestra analítica, sin ponderar (n = ", f0(nrow(cep_modelo)), ")")) |>
  tab_source_note("P = Pearson; PS = polyserial; PC = policórica.") |>
  tab_source_note(paste("Posición política: cada categoría frente al resto. No se informa la",
                        "correlación entre sus categorías, que son excluyentes.")) |>
  tab_source_note("* p < 0,05; ** p < 0,01; *** p < 0,001 (prueba z con el error estándar de hetcor).")

gt_cor


# 3. Modelos ======================
# Regresión logística ordinal con diseño muestral complejo (svyolr).
# Coeficientes en log-odds; un coeficiente positivo indica respuestas más cercanas a "muy justo".

## 3.1 Funciones ======================
# estimar: estima un modelo. Argumentos:
#   predictores:     vector con las variables del modelo (ver ejemplo en 3.2)
#   controles:       TRUE agrega las variables de control
#   x_meritocracia:  TRUE agrega ingreso x meritocracia (H2b)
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
                    anio_continuo = FALSE, wald = NULL, diseno = svy_modelo,
                    ingreso = "decil_cat") {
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
# cuando svyolr descarta una columna (m9). Con un coeficiente equivale a su prueba z.
prueba_wald <- function(m, termino) {
  cols <- if (all(termino %in% names(coef(m)))) termino else
    intersect(m$columnas[[termino]], names(coef(m)))
  stopifnot(length(cols) > 0)
  b    <- coef(m)[cols]
  chi  <- drop(b %*% solve(vcov(m)[cols, cols, drop = FALSE], b))
  pf(chi / length(cols), length(cols), m$gl_diseno, lower.tail = FALSE)
}

# extraer_olr: prepara un modelo para screenreg/matrixreg (texreg no trae método para svyolr).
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

# Etiquetas de los coeficientes. Ojo: screenreg y matrixreg con custom.coef.map omiten los
# coeficientes que no estén aquí (ver la comprobación al final de 3.2).
nombres_coef <- list(
  "decil_catDecil 10"                                  = "Ingreso: decil 10 (H1a; ref. deciles 1 a 9)",
  "decil_catNo reporta"                                = "Ingreso: no reporta (H1a; ref. deciles 1 a 9)",
  "educacion"                                          = "Educación superior completa (H1b)",
  "percepcion_meritocracia_c"                            = "Percepción de meritocracia (H2a)",
  "posicion_politica_fCentro"                          = "Centro (H3; ref. izquierda)",
  "posicion_politica_fDerecha"                         = "Derecha (H3; ref. izquierda)",
  "posicion_politica_fSin posición"                    = "Sin posición (H3; ref. izquierda)",
  "brecha_salarial_c"                                    = "Brecha salarial, log (H4)",
  "ola_cat2009"                                     = "2009 (H5; ref. 1999)",
  "ola_cat2019"                                     = "2019 (H5; ref. 1999)",
  "sexo_fMujer"                                        = "Mujer (ref. hombre)",
  "edad"                                               = "Edad",
  "edad2"                                              = "Edad al cuadrado / 100",
  "estatus_subjetivo"                                  = "Estatus subjetivo",
  "decil_catDecil 10:percepcion_meritocracia_c"          = "Decil 10 x meritocracia (H2b)",
  "decil_catNo reporta:percepcion_meritocracia_c"        = "No reporta x meritocracia (H2b)",
  "decil_catDecil 10:ola_cat2009"                   = "Decil 10 x 2009",
  "decil_catNo reporta:ola_cat2009"                 = "No reporta x 2009",
  "decil_catDecil 10:ola_cat2019"                   = "Decil 10 x 2019",
  "decil_catNo reporta:ola_cat2019"                 = "No reporta x 2019",
  "educacion:ola_cat2009"                           = "Educación superior x 2009",
  "educacion:ola_cat2019"                           = "Educación superior x 2019",
  "percepcion_meritocracia_c:ola_cat2009"             = "Meritocracia x 2009",
  "percepcion_meritocracia_c:ola_cat2019"             = "Meritocracia x 2019",
  "posicion_politica_fCentro:ola_cat2009"           = "Centro x 2009",
  "posicion_politica_fDerecha:ola_cat2009"          = "Derecha x 2009",
  "posicion_politica_fSin posición:ola_cat2009"     = "Sin posición x 2009",
  "posicion_politica_fCentro:ola_cat2019"           = "Centro x 2019",
  "posicion_politica_fDerecha:ola_cat2019"          = "Derecha x 2019",
  "posicion_politica_fSin posición:ola_cat2019"     = "Sin posición x 2019",
  "brecha_salarial_c:ola_cat2009"                     = "Brecha salarial x 2009",
  "brecha_salarial_c:ola_cat2019"                     = "Brecha salarial x 2019",
  "decil_catDecil 10:ola_decada"                       = "Decil 10 x transcurso del tiempo",
  "decil_catNo reporta:ola_decada"                     = "No reporta x transcurso del tiempo",
  "educacion:ola_decada"                               = "Educación superior x transcurso del tiempo",
  "percepcion_meritocracia_c:ola_decada"               = "Meritocracia x transcurso del tiempo",
  "posicion_politica_fCentro:ola_decada"               = "Centro x transcurso del tiempo",
  "posicion_politica_fDerecha:ola_decada"              = "Derecha x transcurso del tiempo",
  "posicion_politica_fSin posición:ola_decada"         = "Sin posición x transcurso del tiempo",
  "brecha_salarial_c:ola_decada"                       = "Brecha salarial x transcurso del tiempo",
  "Muy injusto|Algo injusto"                           = "Umbral 1|2",
  "Algo injusto|Ni justo ni injusto"                   = "Umbral 2|3",
  "Ni justo ni injusto|Algo justo"                     = "Umbral 3|4",
  "Algo justo|Muy justo"                               = "Umbral 4|5"
)


## 3.2 Lista de modelos ======================
# Todos los modelos en una sola lista, dividida en grupos. Todos usan la muestra principal
# (mismos casos). Referencias: deciles 1 a 9, sin educación superior completa, izquierda,
# hombre y 1999.
#   principales_control:     m1 a m8, con controles. Uno por hipótesis: m1 ingreso (H1a),
#                            m2 educación (H1b), m3 meritocracia (H2a), m4 ingreso x meritocracia
#                            (H2b), m5 posición política (H3), m6 brecha salarial (H4), m7 año
#                            (H5); m8 todas las variables, con la interacción de H2b
#   principales_sin_control: m1_b a m7_b, sin controles
#   tiempo:                  m9, m8 con interacciones con el año continuo (ola_decada, cambio
#                            lineal): el efecto principal es el de 1999 y cada interacción, el
#                            cambio por década. Es el modelo del texto para el cambio en el tiempo
#   complementarios:         anexo.
#                            m_anio: interacciones con el año como factor (ola_cat): el efecto
#                            principal es el de 1999 y cada interacción, la diferencia en 2009
#                            o 2019 respecto de 1999. Comprueba el supuesto lineal de m9.
#   por_ola_h2b:             m8 sin el año, estimado por separado en cada ola (se filtra el
#                            diseño, no la base), con decil 10 x meritocracia (H2b dentro de cada ola)
# Uso: mods$principales_control$m8. Los nombres de los modelos no se repiten entre grupos
# (04-resultados.qmd los busca por nombre). Para agregar un modelo basta con ponerlo en su grupo.

principales <- c("decil_cat", "educacion", "percepcion_meritocracia_c", "posicion_politica_f",
                 "brecha_salarial_c", "ola_cat")

# Especificación de m1 a m7 (se estiman con y sin controles)
por_hipotesis <- list(
  list(pred = "decil_cat", wald = list("Decil 10" = wald_decil10())),
  list(pred = "educacion"),
  list(pred = "percepcion_meritocracia_c"),
  list(pred = c("decil_cat", "percepcion_meritocracia_c"), x_meritocracia = TRUE,
       wald = list("Decil 10 x meritocracia" = wald_decil10(":percepcion_meritocracia_c"))),
  list(pred = "posicion_politica_f", wald = list("Posición política" = "posicion_politica_f")),
  list(pred = "brecha_salarial_c"),
  list(pred = "ola_cat")
)

estimar_hipotesis <- function(controles, sufijo) {
  map(por_hipotesis, \(e) estimar(e$pred, controles = controles,
                                  x_meritocracia = isTRUE(e$x_meritocracia), wald = e$wald)) |>
    set_names(paste0("m", seq_along(por_hipotesis), sufijo))
}

wald_m8 <- list("Posición política"       = "posicion_politica_f",
                "Decil 10 x meritocracia" = wald_decil10(":percepcion_meritocracia_c"))

mods <- list(
  principales_control = c(
    estimar_hipotesis(controles = TRUE, sufijo = ""),
    list(m8 = estimar(principales, controles = TRUE, x_meritocracia = TRUE, wald = wald_m8))
  ),
  principales_sin_control = estimar_hipotesis(controles = FALSE, sufijo = "_b"),
  tiempo = list(
    m9 = estimar(principales, controles = TRUE, x_anio = TRUE, anio_continuo = TRUE,  x_meritocracia = TRUE,
                 wald = list("Decil 10 x transcurso del tiempo"          = wald_decil10(":ola_decada"),
                             "Educación x transcurso del tiempo"         = "educacion:ola_decada",
                             "Meritocracia x transcurso del tiempo"      = "percepcion_meritocracia_c:ola_decada",
                             "Posición política x transcurso del tiempo" = "posicion_politica_f:ola_decada",
                             "Brecha salarial x transcurso del tiempo"   = "brecha_salarial_c:ola_decada",
                             "Decil 10 x meritocracia" = wald_decil10(":percepcion_meritocracia_c")))
  ),
  complementarios = list(
    m_anio = estimar(principales, controles = TRUE, x_anio = TRUE,  x_meritocracia = TRUE,
                     wald = list("Decil 10 x año"          = wald_decil10(c(":ola_cat2009", ":ola_cat2019")),
                                 "Educación x año"         = "educacion:ola_cat",
                                 "Meritocracia x año"      = "percepcion_meritocracia_c:ola_cat",
                                 "Posición política x año" = "posicion_politica_f:ola_cat",
                                 "Brecha salarial x año"   = "brecha_salarial_c:ola_cat",
                                 "Decil 10 x meritocracia" = wald_decil10(":percepcion_meritocracia_c")))
  ),
  por_ola_h2b = map(set_names(olas), \(o) {
    estimar(setdiff(principales, "ola_cat"), controles = TRUE,
            x_meritocracia = TRUE,
            wald = list("Decil 10 x meritocracia" = wald_decil10(":percepcion_meritocracia_c")),
            diseno = filter(svy_modelo, ola_cat == o))
  })
)

ext_mods <- map(mods, \(grupo) map(grupo, extraer_olr))

# Lista plana de todos los modelos salvo los por ola (para la tabla general, el RDS y las comprobaciones)
aplanar  <- \(l) list_flatten(l[names(l) != "por_ola_h2b"], name_spec = "{inner}")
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
# m9 supone que cada efecto cambia de forma lineal entre olas. En m_anio, con olas cada 10 años,
# el cambio es lineal si la diferencia de 2019 es el doble de la de 2009:
#   H0: b(X x 2019) - 2 * b(X x 2009) = 0
# Wald con la varianza del diseño (F, como prueba_wald). Del ingreso se prueba solo el decil 10
# (1 gl); de la posición política, sus tres categorías en conjunto (3 gl).
# Rechazar H0 indica que el cambio no es lineal: m9 lo resume mal y conviene leer m_anio.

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
  Predictor = c("Ingreso: decil 10", "Educación superior", "Percepción de meritocracia",
                "Posición política", "Brecha salarial"),
  prefijos  = list(wald_decil10(), "educacion", "percepcion_meritocracia_c",
                   paste0("posicion_politica_f", c("Centro", "Derecha", "Sin posición")),
                   "brecha_salarial_c")
) |>
  mutate(res = map(prefijos, \(p) prueba_linealidad(mods$complementarios$m_anio, p))) |>
  unnest(res) |>
  select(-prefijos)

tabla_linealidad


# 4. Gráficos ======================

## 4.1 Likert de la variable dependiente ======================
# Barras divergentes: lo injusto a la izquierda del cero y lo justo a la derecha; "ni justo
# ni injusto" se reparte mitad a cada lado. Porcentajes ponderados por ola y de las tres olas
# juntas (Total). Muestra analítica.
# Colores: dos polos (ciruela = injusto, naranjo = justo) y beige en el punto medio.

cats_justicia <- c("Muy injusto", "Algo injusto", "Ni justo ni injusto", "Algo justo", "Muy justo")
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

if (interactive()) print(g_likert)

ggsave(file.path(dir_figuras, "02_justicia_likert.png"), g_likert,
       width = 18, height = 10, units = "cm", dpi = 300, bg = "white")


## 4.2 Probabilidades predichas según la brecha salarial, por ola ======================
# P(Y <= k) = logit^-1(umbral_k - Xb); la probabilidad de cada categoría es la diferencia
# entre acumuladas consecutivas. Las bandas (IC 95 %) se obtienen simulando 1.000 vectores
# de coeficientes de una normal con la matriz de varianzas del diseño.
# Modelo 9 (interacciones x año continuo).
# Las covariables fijas toman los mismos valores en las tres olas (media o moda de la muestra
# analítica completa), así las diferencias entre paneles vienen solo de los coeficientes.
# Las cifras que se reportan usan los percentiles 10 y 90 (ponderados) de la variable del eje X,
# no el mínimo y el máximo, que corresponden a muy pocos casos. Esos percentiles se agregan
# a la grilla para que la predicción se calcule justo en ellos.
#
# Eje de la brecha: se grafica en log, pero se rotula en "veces" (razón presidente / obrero).

set.seed(555)

# Coeficientes, varianza, umbrales y betas de un modelo svyolr
coefs_olr <- function(m) {
  b        <- coef(m)
  umbrales <- grep("|", names(b), fixed = TRUE, value = TRUE)
  list(b = b, V = vcov(m), umbrales = umbrales, betas = setdiff(names(b), umbrales))
}

moda <- function(x) names(which.max(table(x)))

# Percentil ponderado (pond) de una variable de cep_modelo
percentil_pond <- function(var, p) {
  x <- cep_modelo[[var]]
  w <- cep_modelo$pond
  o <- order(x)
  acum <- cumsum(w[o]) / sum(w)
  map_dbl(p, \(q) x[o][which(acum >= q)[1]])
}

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
  p1090 <- percentil_pond(var_x, c(0.1, 0.9))

  expand_grid(
    ola_cat = factor(olas, levels = olas),
    !!var_x   := sort(unique(c(seq(rango[1], rango[2], length.out = n_puntos), p1090)))
  ) |>
    bind_cols(base)
}

# Probabilidades de cada fila de la grilla con los coeficientes estimados (sim = 1) y con
# n_sim simulaciones (sim > 1). var_grupo: variable de la grilla que se conserva en la
# columna "grupo" (por ejemplo, decil_cat en 4.4).
sim_probs <- function(m, grilla, var_x, n_sim = 1000, var_grupo = NULL) {
  grilla <- mutate(grilla, ola_decada = (as.numeric(as.character(ola_cat)) - 1999) / 10)   # para m9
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
predecir <- function(var_x, m = mods$tiempo$m9, n_sim = 1000) {
  sim_probs(m, grilla_pred(var_x), var_x, n_sim) |>
    group_by(ola_cat, x, categoria) |>
    summarise(prob = p[sim == 1],
              li   = quantile(p[sim > 1], 0.025),
              ls   = quantile(p[sim > 1], 0.975), .groups = "drop") |>
    mutate(categoria = factor(categoria, levels = cats_justicia),
           x         = x + media_centrado(var_x))
}

# Misma paleta que la figura Likert; en las líneas el beige claro de "ni justo ni injusto"
# casi no se ve: se oscurece
cols_lineas <- replace(cols_justicia2, "Ni justo ni injusto", "#A89A87")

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

# Eje de la brecha en "veces": la brecha es log(presidente / obrero), así que una razón de
# 7 veces está en log(7). Líneas punteadas: percentiles 10 y 90 (las cifras del texto).
eje_veces <- scale_x_continuous(breaks = log(c(1, 7, 55, 400)), labels = c("1", "7", "55", "400"))
etiqueta_brecha <- "Brecha salarial percibida (veces que gana el presidente de empresa respecto del obrero)"
p1090_brecha <- percentil_pond("brecha_salarial_c", c(0.1, 0.9)) + media_centrado("brecha_salarial_c")
lineas_p1090 <- geom_vline(xintercept = p1090_brecha, linetype = "dotted", colour = "grey40")

pred_brecha <- predecir("brecha_salarial_c")

g_pred_olas <- graf_pred(pred_brecha, etiqueta_brecha, "Modelo 9.") +
  facet_wrap(~ ola_cat, nrow = 1) + eje_veces + lineas_p1090

if (interactive()) print(g_pred_olas)

ggsave(file.path(dir_figuras, "02_pred_brecha_olas_m9.png"), g_pred_olas,
       width = 24, height = 11, units = "cm", dpi = 300, bg = "white")


## 4.3 Valores fijos de las covariables ======================
# Media de las continuas y moda de las binarias y factores (los usa 4.4).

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



## 4.4 Interacción entre ingreso y meritocracia ======================
# P(algo o muy justo) según la percepción de meritocracia, una línea por categoría de ingreso.
# Modelo 8 (incluye ingreso x meritocracia, H2b). Promedio de las tres olas ponderado por el peso
# de cada ola en la muestra analítica (expandida); resto de las covariables en su media o moda;
# IC 95 % con 1.000 simulaciones. Si las líneas son paralelas, no hay interacción: la
# meritocracia se asocia igual con la preferencia en todas las categorías de ingreso.

set.seed(555)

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

  sim_probs(mods$principales_control$m8, grilla, "percepcion_meritocracia_c",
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

cols_ingreso <- c("Deciles 1 a 9" = "#FF7000", "Decil 10" = "#4E2C60")

# "No reporta" queda en el modelo, pero no se grafica
g_interaccion <- pred_interaccion |>
  filter(grupo != "No reporta") |>
  droplevels() |>
  ggplot(aes(x = x, y = prob, colour = grupo, fill = grupo)) +
  geom_ribbon(aes(ymin = li, ymax = ls), alpha = 0.12, colour = NA) +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = cols_ingreso) +
  scale_fill_manual(values = cols_ingreso) +
  scale_y_continuous(labels = label_percent(decimal.mark = ",")) +
  labs(x = "Percepción de meritocracia", y = "P(algo o muy justo)", colour = "Ingreso",
       fill = "Ingreso",
       caption = paste("Modelo 8. Promedio ponderado de las tres olas. Resto de las covariables",
                       "en su media o moda; bandas: IC 95 % (1.000 simulaciones).")) +
  theme_minimal() +
  theme(legend.position = "bottom",
        panel.grid.minor = element_blank(),
        plot.caption = element_text(size = 8, colour = "grey40"))

if (interactive()) print(g_interaccion)

ggsave(file.path(dir_figuras, "02_interaccion_ingreso_merit.png"), g_interaccion,
       width = 18, height = 12, units = "cm", dpi = 300, bg = "white")


## 4.5 Efectos marginales promedio del modelo 8 ======================
# AME: cambio en P(algo o muy justo), en puntos porcentuales. Para cada persona de la muestra
# analítica se predice la probabilidad con sus valores observados en todas las demás variables,
# cambiando solo la variable de interés (de "desde" a "hasta"); las diferencias se promedian
# con los pesos del diseño. IC 95 %: percentiles 2,5 y 97,5 de 1.000 simulaciones de los
# coeficientes (normal con la matriz de varianzas del diseño, como en 4.2), no del EE del
# log-odds. Se calcula a mano porque marginaleffects no documenta soporte para svyolr.
#   Categóricas: decil 10 frente a deciles 1 a 9; educación superior frente a no; derecha y
#                centro frente a izquierda.
#   Continuas:   brecha del percentil 10 al 90 (ponderados); meritocracia de 1 a 5.
#   H2b:         meritocracia de 1 a 5, por separado entre quienes están en el decil 10 y
#                entre quienes están en los deciles 1 a 9 (valores observados de cada grupo).

set.seed(555)

ame_m8 <- local({
  m    <- mods$principales_control$m8
  cf   <- coefs_olr(m)
  d    <- svy_modelo$variables
  w    <- weights(svy_modelo)
  sims <- rbind(cf$b, MASS::mvrnorm(1000, cf$b, cf$V))
  # P(algo o muy justo) = 1 - P(Y <= "ni justo ni injusto")
  umbral <- cf$umbrales[which(cats_justicia == "Ni justo ni injusto")]

  # Probabilidad promedio ponderada en las filas elegidas, una por simulación
  p_justo <- function(datos, filas) {
    X   <- model.matrix(delete.response(terms(m)), datos[filas, ])[, cf$betas, drop = FALSE]
    eta <- X %*% t(sims[, cf$betas])
    p   <- 1 - plogis(sweep(-eta, 2, sims[, umbral], "+"))
    colSums(w[filas] * p) / sum(w[filas])
  }

  # Base con la variable var fijada en valor para todas las personas
  fijar <- function(var, valor) {
    d[[var]] <- if (is.factor(d[[var]])) factor(rep(valor, nrow(d)), levels = levels(d[[var]]))
                else rep(valor, nrow(d))
    d
  }

  merit_1a5 <- 1:5 - media_centrado("percepcion_meritocracia_c")
  merit_1a5 <- merit_1a5[c(1, 5)]
  brecha_p  <- percentil_pond("brecha_salarial_c", c(0.1, 0.9))
  razones   <- round(exp(brecha_p + media_centrado("brecha_salarial_c")))
  todos     <- rep(TRUE, nrow(d))

  # Una fila por contraste; filas: personas sobre las que se promedia
  dec10 <- d$decil_cat == "Decil 10"
  dec19 <- d$decil_cat == "Deciles 1 a 9"
  contrastes <- tibble(
    etiqueta = c("Decil 10 (ref. deciles 1 a 9)", "Educación superior (ref. no)",
                 "Meritocracia de 1 a 5", "Meritocracia de 1 a 5: decil 10",
                 "Meritocracia de 1 a 5: deciles 1 a 9", "Centro (ref. izquierda)",
                 "Derecha (ref. izquierda)",
                 paste0("Brecha de ", razones[1], " a ", razones[2], " veces (p10 a p90)")),
    bloque   = c("H1a", "H1b", "H2a", "H2b", "H2b", "H3", "H3", "H4"),
    var      = c("decil_cat", "educacion", rep("percepcion_meritocracia_c", 3),
                 rep("posicion_politica_f", 2), "brecha_salarial_c"),
    desde    = list("Deciles 1 a 9", 0, merit_1a5[1], merit_1a5[1], merit_1a5[1],
                    "Izquierda", "Izquierda", brecha_p[1]),
    hasta    = list("Decil 10", 1, merit_1a5[2], merit_1a5[2], merit_1a5[2],
                    "Centro", "Derecha", brecha_p[2]),
    filas    = list(todos, todos, todos, dec10, dec19, todos, todos, todos)
  )

  pmap_dfr(contrastes, \(etiqueta, bloque, var, desde, hasta, filas) {
    dif <- 100 * (p_justo(fijar(var, hasta), filas) - p_justo(fijar(var, desde), filas))
    tibble(etiqueta = etiqueta, bloque = bloque, ame = dif[1],
           li = quantile(dif[-1], 0.025), ls = quantile(dif[-1], 0.975))
  }) |>
    mutate(sig      = if_else(li > 0 | ls < 0, "IC 95 % excluye 0", "IC 95 % incluye 0"),
           etiqueta = fct_rev(fct_inorder(etiqueta)),
           bloque   = fct_inorder(bloque))
})

ame_m8

g_ame <- ggplot(ame_m8, aes(x = ame, y = etiqueta, colour = sig)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_errorbar(aes(xmin = li, xmax = ls), width = 0.2, orientation = "y") +
  geom_point(size = 2.2) +
  geom_text(aes(label = f1(ame)), vjust = -0.8, size = 2.8, show.legend = FALSE) +
  facet_grid(bloque ~ ., scales = "free_y", space = "free_y") +
  scale_x_continuous(labels = label_number(decimal.mark = ",")) +
  scale_colour_manual(values = c("IC 95 % excluye 0" = unname(pal_pres["ciruela"]),
                                 "IC 95 % incluye 0" = "grey60")) +
  labs(x = "Cambio en P(algo o muy justo), en puntos porcentuales", y = NULL, colour = NULL,
       caption = paste("Modelo 8. Efecto marginal promedio sobre los valores observados, ponderado",
                       "con los pesos del diseño; IC 95 % (1.000 simulaciones).")) +
  theme_minimal() +
  theme(legend.position = "bottom",
        panel.grid.minor = element_blank(),
        strip.text.y = element_text(angle = 0),
        plot.caption = element_text(size = 8, colour = "grey40"))

if (interactive()) print(g_ame)

ggsave(file.path(dir_figuras, "02_ame_m8.png"), g_ame,
       width = 18, height = 12, units = "cm", dpi = 300, bg = "white")


# 5. Guardado de tablas ======================
# Todas las tablas en un solo archivo RDS. De los modelos se guarda solo lo que usa la tabla
# (createTexreg), sin los microdatos. Los capítulos leen 02_tablas.rds:
#   04-resultados.qmd: elemento "resultados"
#   03-metodologia.qmd: elemento "metodologia"
#   a-materiales.qmd: elementos "resultados", "metodologia" y "modelos_ola_h2b"

## 5.1 RDS ======================

tablas <- list(
  resultados = list(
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
  modelos_ola_h2b = ext_mods$por_ola_h2b
)

saveRDS(tablas, file.path(dir_tablas, "02_tablas.rds"))


## 5.2 Resultados en texto ======================
# Un solo archivo Markdown con las tablas en texto plano, como apoyo para redactar resultados
# y discusión. 03_anexos.R le agrega el nivel por ola en la base completa.
# Queda en output/resultados.md.

archivo_resultados <- here("output", "resultados.md")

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
              archivo_resultados, append = append)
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
  "- Referencias: deciles 1 a 9, sin educación superior completa, izquierda, hombre, 1999.",
  "- Meritocracia y brecha (_c) centradas en su media ponderada de la muestra analítica.",
  "- \"Wald X (p)\": valor p de la prueba de Wald de X. En el ingreso se prueban solo los coeficientes",
  "  del decil 10 (no reporta está para no perder casos y no tiene hipótesis propia).",
  "- m1 a m7: una hipótesis por modelo (H1a ingreso, H1b educación, H2a meritocracia,",
  "  H2b ingreso x meritocracia, H3 posición política, H4 brecha, H5 año). m8: todas, con H2b.",
  "- m9 (texto): m8 con interacciones x década (ola_decada = 0, 1, 2); el efecto principal es el de",
  "  1999 y cada interacción, el cambio del efecto por década (supone un cambio lineal).",
  "- m_anio (anexo): interacciones x año; el efecto principal es el de 1999 y cada interacción,",
  "  la diferencia respecto de 1999.",
  ""
), archivo_resultados)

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

escribir_bloque("Modelos por ola con decil 10 x meritocracia (H2b dentro de cada ola)",
                screenreg(ext_mods$por_ola_h2b, custom.coef.map = nombres_coef, digits = 3),
                nota = paste("Un modelo estimado por separado en cada ola, con la interacción de H2b.",
                             "Los coeficientes no se comparan directamente entre olas (escala distinta",
                             "en cada modelo)."))

escribir_bloque("Prueba de linealidad del cambio entre olas",
                tabla_linealidad,
                nota = paste("En m_anio: H0 b(X x 2019) - 2 b(X x 2009) = 0 (cambio lineal, lo que supone m9).",
                             "desvio: estimación del contraste (log-odds). Rechazar H0: el cambio no es lineal."))

escribir_bloque("Interacción ingreso x meritocracia: P(algo o muy justo) en el mínimo y el máximo de meritocracia",
                pred_interaccion |>
                  filter(x %in% range(x)) |>
                  transmute(ingreso = grupo, meritocracia = round(x, 2),
                            prob_pct = round(100 * prob, 1), li_pct = round(100 * li, 1),
                            ls_pct = round(100 * ls, 1)) |>
                  arrange(ingreso, meritocracia),
                nota = paste("Modelo 8. Promedio ponderado de las tres olas. Resto de covariables en",
                             "media o moda. IC 95 % (1.000 simulaciones)."))

# Probabilidades predichas en los percentiles 10 y 90 (ponderados) de la variable del eje X
p1090_pred <- function(pred, var_c, nombre_x) {
  valores <- percentil_pond(var_c, c(0.1, 0.9)) + media_centrado(var_c)
  pred |>
    filter(map_lgl(x, \(v) any(abs(v - valores) < 1e-9))) |>
    transmute(anio = ola_cat, !!nombre_x := round(x, 2), veces = round(exp(x), 1), categoria,
              prob_pct = round(100 * prob, 1), li_pct = round(100 * li, 1),
              ls_pct = round(100 * ls, 1)) |>
    arrange(anio, .data[[nombre_x]], categoria)
}

escribir_bloque("Probabilidades predichas en los percentiles 10 y 90 de la brecha salarial (modelo 9)",
                p1090_pred(pred_brecha, "brecha_salarial_c", "brecha"),
                nota = paste("Percentiles 10 y 90 ponderados de la brecha (log); veces = razón presidente / obrero.",
                             "Resto de covariables en media o moda. IC 95 % (1.000 simulaciones)."))


# 6. Limpieza del entorno ======================
# Queda solo lo que usa 03_anexos.R, incluido lo que necesitan por dentro sus funciones:
# estimar() usa vars_control y svy_modelo; escribir_bloque() usa archivo_resultados; f0() y f1() usan num().
# Al ejecutar este script con source() desde otro, también se borra lo que ese script haya
# creado antes del source().

rm(list = setdiff(ls(), c(
  # Bases y diseños
  "svy_cep", "svy_modelo",
  # Modelos y funciones para estimar y probar
  "mods", "estimar", "prueba_wald", "principales", "vars_comunes", "vars_control",
  "nombres_sin_control",
  # Figuras, formato y guardado
  "lab_likert", "cols_justicia2", "num", "f0", "f1",
  "dir_figuras", "dir_tablas", "escribir_bloque", "archivo_resultados"
)))
