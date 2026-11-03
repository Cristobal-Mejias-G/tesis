# ARCHIVO: 01_preparacion.R ======================

# El siguiente script aborda:
# A. Selección de variables
# B. Recodificación de variables junto a sus label/labels
# C. Definición de diseño vía paquete srvyr
#
# Entrada: input/data/proc/cep_completa.rds (ejecutar antes 00_bases.R)
# Salida : objetos en memoria cep_proc (variables recodificadas) y svy_cep (diseño muestral).
#          En input/data/proc/: cep_proc.rds y svy_cep.rds.
#          02_analisis.R ejecuta este script con source().


# 0. Librerías y configuraciones ======================

if(!require('pacman')) install.packages('pacman')

pacman::p_load(
  tidyverse,
  haven,
  here,
  sjmisc,
  sjlabelled,
  purrr,
  srvyr
)

options(scipen = 999)


# 1. Funciones ======================

# -9 (no contesta) y -8 (no sabe) pasan a NA
limpieza_na <- function(data, var) {
  data %>%
    mutate({{ var }} := ifelse({{ var }} %in% c(-9, -8), NA, {{ var }}))
}

ver_variable_x_ola <- function(data, group, var) {
  data |>
    group_by({{ group }}) |>
    group_walk(~ {
      nombre_grupo <- .y[[1]]
      cat("\n==============================\n")
      cat("Ola:", as.character(nombre_grupo), "\n")
      cat("==============================\n")
      print(sjmisc::frq(.x, {{ var }}, show.na = TRUE))
    })
}

# Rango relativo ponderado (0 a 1). Las personas con el mismo valor comparten
# el rango medio de su grupo, así que el resultado no depende del orden de las filas.
rango_pond <- function(x, w) {
  ok <- !is.na(x) & !is.na(w)
  tab <- tibble(x = x[ok], w = w[ok]) |>
    group_by(x) |>
    summarise(w = sum(w), .groups = "drop") |>
    arrange(x) |>
    mutate(p = (cumsum(w) - w / 2) / sum(w))
  out <- rep(NA_real_, length(x))
  out[ok] <- tab$p[match(x[ok], tab$x)]
  out
}

ruta_proc <- function(archivo) here("input", "data", "proc", archivo)


# 2. Selección y tratamiento de variables ======================

cep_completa <- readRDS(ruta_proc("cep_completa.rds"))

## 2.1 Selección y nombres ======================
# Las variables que cambian de nombre entre olas quedan con sufijo _99 y _0919,
# y se unifican en su propia subsección.

cep_proc <- cep_completa |>
  select(
    # Identificación y diseño muestral
    id_bu, id_bu_encuesta, encuesta, pond, estrato, secu,
    # Variable dependiente
    justicia_mercado_salud = pobreza_38_a,
    # H1: posición socioeconómica
    tramo_personal_99    = info_enc_20,
    tramo_personal_0919  = info_enc_20_b,
    personas_hogar       = info_hogar_1,
    tramo_hogar_99       = info_hogar_3_a,
    tramo_hogar_0919     = info_hogar_3_b,
    # H2: percepción de meritocracia
    merito_remunera      = pobreza_30_a,
    merito_trabajo       = pobreza_68_e,
    # H3: brecha salarial
    ingreso_gerente      = pobreza_32_c_agregados,
    ingreso_obrero       = pobreza_32_h_agregados,
    # Controles
    posicion_politica    = iden_pol_1,
    estatus_subjetivo    = pobreza_40_agregados,
    sexo, edad,
    educacion_99         = esc_nivel_1,
    educacion_0919       = esc_nivel_1_b
  )


## 2.2 Año de la encuesta ======================
# 39 = 1999, 59 = 2009, 83 = 2019. En ola_cat, 1999 queda como categoría de referencia.
# ola_decada: décadas desde 1999 (0, 1, 2). Solo para las interacciones con el año como continua:
# el efecto principal de cada predictor es el de 1999 y la interacción, el cambio por década.

cep_proc <- cep_proc |>
  mutate(
    ola        = case_when(encuesta == 39 ~ 1999, encuesta == 59 ~ 2009, encuesta == 83 ~ 2019) |>
      sjlabelled::set_label(label = "Año de la encuesta"),
    ola_cat    = factor(encuesta, levels = c(39, 59, 83), labels = c("1999", "2009", "2019")) |>
      sjlabelled::set_label(label = "Año de la encuesta (factor)"),
    ola_decada = ((ola - 1999) / 10) |>
      sjlabelled::set_label(label = "Décadas desde 1999 (0, 1, 2)")
  )


## 2.3 Justicia de mercado en salud ======================
# 1 = muy justo ... 5 = muy injusto. Se invierte: 5 = muy justo.

cep_proc <- cep_proc |>
  limpieza_na(justicia_mercado_salud) |>
  mutate(
    justicia_mercado_salud = justicia_mercado_salud |>
      sjmisc::rec(rec = "1=5;2=4;3=3;4=2;5=1") |>
      sjlabelled::set_label(label = "Preferencia por justicia de mercado en salud") |>
      sjlabelled::set_labels(labels = c("Muy injusto" = 1, "Algo injusto" = 2, "Ni justo ni injusto" = 3,
                                        "Algo justo" = 4, "Muy justo" = 5)),
      justicia_f = factor(justicia_mercado_salud, levels = 1:5, ordered = TRUE,
                        labels = c("Muy injusto", "Algo injusto", "Ni justo ni injusto",
                                   "Algo justo", "Muy justo")) |>
      sjlabelled::set_label(label = "Preferencia por justicia de mercado en salud (factor)"))




## 2.4 Ingreso: per cápita del hogar o personal, deciles, quintiles y categorías ======================
# Prioridad: el ingreso per cápita del hogar (punto medio del tramo del hogar / personas del
# hogar; info_hogar_3_a en 1999, info_hogar_3_b en 2009 y 2019). Solo si no se puede calcular
# (sin tramo del hogar o sin tamaño del hogar) se usa el ingreso personal (info_enc_20 en 1999,
# info_enc_20_b en 2009 y 2019). Si responde ambas preguntas, solo cuenta el del hogar.
# Así, quien no tiene ingreso propio queda en la posición de su hogar en las tres olas.
# 1999, código 15 del ingreso personal ("No tiene ningún tipo de ingreso", 413 casos): no es
# un tramo, así que pasa a NA; solo importa si tampoco hay dato del hogar.
# En 2009 y 2019 esa categoría no existe.
# Tramo a punto medio (el primero toma su límite superior y el último su límite inferior).
# Los tramos de 1999 son distintos a los de 2009 y 2019 (estos dos comparten los mismos
# montos nominales); los tramos personales y del hogar de cada ola son los mismos.
# Por eso el ingreso se lleva a deciles dentro de cada encuesta.

tramos_99 <- list(
  90000, c(91000, 120000), c(121000, 150000), c(151000, 180000), c(181000, 210000),
  c(211000, 240000), c(241000, 290000), c(291000, 390000), c(391000, 600000),
  c(601000, 1000000), c(1000001, 1500000), c(1500001, 2000000), c(2000001, 3000000), 3000000
) |> map_dbl(mean)

tramos_0919 <- list(
  35000, c(36000, 56000), c(57000, 78000), c(79000, 101000), c(102000, 134000),
  c(135000, 179000), c(180000, 224000), c(225000, 291000), c(292000, 358000),
  c(359000, 448000), c(449000, 1000000), c(1000000, 2000000), c(2000000, 3000000), 3000000
) |> map_dbl(mean)

cep_proc <- cep_proc |>
  mutate(
    tramo_personal = coalesce(as.numeric(tramo_personal_99), as.numeric(tramo_personal_0919)),
    tramo_personal = if_else(tramo_personal == 15, NA_real_, tramo_personal),   # sin ingreso (1999)
    tramo_hogar    = coalesce(as.numeric(tramo_hogar_99), as.numeric(tramo_hogar_0919))
  ) |>
  limpieza_na(tramo_personal) |>
  limpieza_na(tramo_hogar) |>
  limpieza_na(personas_hogar) |>
  mutate(
    ingreso_personal = case_when(
      encuesta == 39 ~ tramos_99[tramo_personal],
      TRUE           ~ tramos_0919[tramo_personal]
    ),
    ingreso_hogar = case_when(
      encuesta == 39 ~ tramos_99[tramo_hogar],
      TRUE           ~ tramos_0919[tramo_hogar]
    ),
    ingreso_percapita = ingreso_hogar / personas_hogar,
    # Si hay ingreso per cápita del hogar, el personal no se considera
    fuente_ingreso = case_when(
      !is.na(ingreso_percapita) ~ "Hogar per cápita",
      !is.na(ingreso_personal)  ~ "Personal",
      TRUE                      ~ "No reporta"
    ),
    ingreso = coalesce(ingreso_percapita, ingreso_personal),

    tramo_personal    = sjlabelled::set_label(tramo_personal, label = "Tramo de ingreso personal (distintos en 1999 y 2009/2019)"),
    tramo_hogar       = sjlabelled::set_label(tramo_hogar, label = "Tramo de ingreso del hogar (distintos en 1999 y 2009/2019)"),
    personas_hogar    = sjlabelled::set_label(personas_hogar, label = "Personas que viven en el hogar"),
    ingreso_personal  = sjlabelled::set_label(ingreso_personal, label = "Ingreso personal (punto medio del tramo)"),
    ingreso_hogar     = sjlabelled::set_label(ingreso_hogar, label = "Ingreso del hogar (punto medio del tramo)"),
    ingreso_percapita = sjlabelled::set_label(ingreso_percapita, label = "Ingreso per cápita del hogar"),
    ingreso           = sjlabelled::set_label(ingreso, label = "Ingreso per cápita del hogar o, si no responde, personal")
  ) |>
  select(-tramo_personal_99, -tramo_personal_0919, -tramo_hogar_99, -tramo_hogar_0919)

# Decil y quintil ponderados dentro de cada encuesta, a partir del rango medio (ver rango_pond).
# Cada uno queda en tres versiones:
#   - numérica (decil_ingreso 1 a 10, quintil_ingreso 1 a 5): no reporta = NA
#   - factor (decil_f, quintil_f): no reporta es una categoría más; referencia: el primero
#   - categorías (decil_cat, quintil_cat) y sus dummies: decil_1_9 / quintil_1_4 (referencia),
#     decil_10 / quintil_5 y no_reporta (sin dato del hogar ni personal), común a ambas.
cep_proc <- cep_proc |>
  group_by(ola_cat) |>
  mutate(
    rango_ingreso   = rango_pond(ingreso, pond),
    decil_ingreso   = pmin(ceiling(rango_ingreso * 10), 10),
    quintil_ingreso = pmin(ceiling(rango_ingreso * 5), 5)
  ) |>
  ungroup() |>
  mutate(
    no_reporta  = as.numeric(is.na(rango_ingreso)),
    # Deciles
    decil_f     = factor(coalesce(as.character(decil_ingreso), "No reporta"),
                         levels = c(1:10, "No reporta"),
                         labels = c(paste("Decil", 1:10), "No reporta")),
    decil_1_9   = as.numeric(decil_ingreso %in% 1:9),
    decil_10    = as.numeric(decil_ingreso %in% 10),
    decil_cat   = factor(case_when(decil_1_9 == 1 ~ "Deciles 1 a 9",
                                   decil_10 == 1  ~ "Decil 10",
                                   TRUE           ~ "No reporta"),
                         levels = c("Deciles 1 a 9", "Decil 10", "No reporta")),
    # Quintiles
    quintil_f   = factor(coalesce(as.character(quintil_ingreso), "No reporta"),
                         levels = c(1:5, "No reporta"),
                         labels = c(paste("Quintil", 1:5), "No reporta")),
    quintil_1_4 = as.numeric(quintil_ingreso %in% 1:4),
    quintil_5   = as.numeric(quintil_ingreso %in% 5),
    quintil_cat = factor(case_when(quintil_1_4 == 1 ~ "Quintiles 1 a 4",
                                   quintil_5 == 1   ~ "Quintil 5",
                                   TRUE             ~ "No reporta"),
                         levels = c("Quintiles 1 a 4", "Quintil 5", "No reporta")),

    no_reporta      = sjlabelled::set_label(no_reporta, label = "Ingreso: no reporta"),
    decil_ingreso   = sjlabelled::set_label(decil_ingreso, label = "Decil de ingreso (ponderado, dentro de cada encuesta)"),
    decil_f         = sjlabelled::set_label(decil_f, label = "Decil de ingreso (factor, con no reporta)"),
    decil_1_9       = sjlabelled::set_label(decil_1_9, label = "Ingreso: deciles 1 a 9"),
    decil_10        = sjlabelled::set_label(decil_10, label = "Ingreso: decil 10"),
    decil_cat       = sjlabelled::set_label(decil_cat, label = "Ingreso (deciles 1 a 9, decil 10, no reporta)"),
    quintil_ingreso = sjlabelled::set_label(quintil_ingreso, label = "Quintil de ingreso (ponderado, dentro de cada encuesta)"),
    quintil_f       = sjlabelled::set_label(quintil_f, label = "Quintil de ingreso (factor, con no reporta)"),
    quintil_1_4     = sjlabelled::set_label(quintil_1_4, label = "Ingreso: quintiles 1 a 4"),
    quintil_5       = sjlabelled::set_label(quintil_5, label = "Ingreso: quintil 5"),
    quintil_cat     = sjlabelled::set_label(quintil_cat, label = "Ingreso (quintiles 1 a 4, quintil 5, no reporta)")
  )

# Comprobación 1: en cada versión, las tres dummies son excluyentes y cubren todos los casos
stopifnot(all(cep_proc$decil_1_9 + cep_proc$decil_10 + cep_proc$no_reporta == 1))
stopifnot(all(cep_proc$quintil_1_4 + cep_proc$quintil_5 + cep_proc$no_reporta == 1))

# Comprobación 2: de dónde viene el ingreso, por encuesta
cep_proc |> count(ola_cat, fuente_ingreso) |> pivot_wider(names_from = ola_cat, values_from = n)

# Comprobación 3: casos en cada categoría de ingreso, por encuesta
cep_proc |> count(ola_cat, decil_cat) |> pivot_wider(names_from = ola_cat, values_from = n)
cep_proc |> count(ola_cat, quintil_cat) |> pivot_wider(names_from = ola_cat, values_from = n)

# Comprobación 4: % de población (ponderado) en cada decil y quintil, por encuesta.
# Los empates (mismo monto) quedan en el mismo decil o quintil,
# por eso no suman exactamente 10% o 20% cada uno, y algunos pueden quedar vacíos.
cep_proc |>
  filter(!is.na(decil_ingreso)) |>
  group_by(ola_cat, decil_ingreso) |>
  summarise(n = n(), peso = sum(pond), .groups = "drop") |>
  group_by(ola_cat) |>
  mutate(pct_pond = round(100 * peso / sum(peso), 1)) |>
  select(-peso) |>
  pivot_wider(names_from = ola_cat, values_from = c(n, pct_pond))

cep_proc |>
  filter(!is.na(quintil_ingreso)) |>
  group_by(ola_cat, quintil_ingreso) |>
  summarise(n = n(), peso = sum(pond), .groups = "drop") |>
  group_by(ola_cat) |>
  mutate(pct_pond = round(100 * peso / sum(peso), 1)) |>
  select(-peso) |>
  pivot_wider(names_from = ola_cat, values_from = c(n, pct_pond))


## 2.5 Percepción de meritocracia ======================
# Ítem de esfuerzo de cada ola (ver decisiones.md, 2026-10-28):
#   merito_remunera (pobreza_30_a, solo 1999): "En Chile las personas son remuneradas... por sus
#     esfuerzos". 1 = muy de acuerdo ... 5 = muy en desacuerdo.
#   merito_trabajo (pobreza_68_e, 2009 y 2019): importancia del trabajo duro para surgir.
#     1 = esencial ... 5 = no es importante.
# En ambos el valor más bajo es el mayor apoyo al esfuerzo, así que se invierten (5 = mayor apoyo)
# y se unen en percepcion_meritocracia, que entra a los modelos como continua (1 a 5).
cep_proc <- cep_proc |>
  limpieza_na(merito_remunera) |>
  limpieza_na(merito_trabajo) |>
  mutate(
    merito_remunera = merito_remunera |>
      sjmisc::rec(rec = "1=5;2=4;3=3;4=2;5=1") |>
      sjlabelled::set_label(label = "En Chile las personas son remuneradas por sus esfuerzos (1999)") |>
      sjlabelled::set_labels(labels = c("Muy en desacuerdo" = 1, "En desacuerdo" = 2, "Ni de acuerdo ni en desacuerdo" = 3,
                                        "De acuerdo" = 4, "Muy de acuerdo" = 5)),
    merito_trabajo = merito_trabajo |>
      sjmisc::rec(rec = "1=5;2=4;3=3;4=2;5=1") |>
      sjlabelled::set_label(label = "Importancia del trabajo duro para surgir en la vida (2009 y 2019)") |>
      sjlabelled::set_labels(labels = c("No es importante" = 1, "No muy importante" = 2, "Bastante importante" = 3,
                                        "Muy importante" = 4, "Esencial" = 5)),
    percepcion_meritocracia = coalesce(as.numeric(merito_remunera), as.numeric(merito_trabajo)) |>
      sjlabelled::set_label(label = "Percepción de meritocracia") |>
      sjlabelled::set_labels(labels = c("Menor percepción" = 1, "Mayor percepción" = 5))
  )

# Comprobación: cada ítem solo tiene datos en sus olas y la variable unida los recoge
cep_proc |> count(ola_cat, merito_remunera, merito_trabajo, percepcion_meritocracia) |> print(n = Inf)


## 2.6 Brecha salarial percibida ======================
# Ingreso percibido del presidente de una gran empresa nacional ("gerente") y de un obrero
# no calificado de una fábrica. Límites de ingreso del procesamiento anterior; lo que
# queda fuera pasa a NA. Brecha = logaritmo de la razón gerente / obrero.
# Obrero menor a 1.000 se asume declarado en miles de pesos y se multiplica por 1.000
# antes de aplicar los límites (26 casos: 17 en 2009 y 9 en 2019). Lo mismo para gerente
# menor a 100.000 (4 casos en 2009).

cep_proc <- cep_proc |>
  limpieza_na(ingreso_gerente) |>
  limpieza_na(ingreso_obrero) |>
  mutate(
    ingreso_obrero  = if_else(ingreso_obrero < 1000, ingreso_obrero * 1000, ingreso_obrero),
    ingreso_gerente = if_else(ingreso_gerente < 100000, ingreso_gerente * 1000, ingreso_gerente),
    ingreso_gerente = if_else(ingreso_gerente > 250000 & ingreso_gerente < 100000001, ingreso_gerente, NA_real_),
    ingreso_obrero  = if_else(ingreso_obrero > 40000 & ingreso_obrero < 1000000, ingreso_obrero, NA_real_),
    razon_salarial  = ingreso_gerente / ingreso_obrero,
    brecha_salarial = log(razon_salarial),

    ingreso_gerente = sjlabelled::set_label(ingreso_gerente, label = "Ingreso percibido del presidente de una gran empresa nacional"),
    ingreso_obrero  = sjlabelled::set_label(ingreso_obrero, label = "Ingreso percibido de un obrero no calificado de una fábrica"),
    razon_salarial  = sjlabelled::set_label(razon_salarial, label = "Razón salarial percibida (gerente / obrero)"),
    brecha_salarial = sjlabelled::set_label(brecha_salarial, label = "Brecha salarial percibida (logaritmo)")
  )

# Versión categórica: terciles ponderados de la razón, con cortes comunes a las tres olas
# (a diferencia del ingreso, la razón no tiene unidad y se puede comparar entre olas, así que
# "alta" significa lo mismo en 1999 y en 2019). Usa el mismo rango medio del ingreso (rango_pond).
# Quien no tiene brecha queda en "Sin dato", que reúne el no sabe, el no contesta y los montos
# depurados, de cualquiera de las dos preguntas. Con esa categoría la brecha no resta casos.
cep_proc <- cep_proc |>
  mutate(
    rango_brecha  = rango_pond(razon_salarial, pond),
    tercil_brecha = pmin(ceiling(rango_brecha * 3), 3),
    brecha_cat    = factor(coalesce(as.character(tercil_brecha), "Sin dato"),
                           levels = c(1:3, "Sin dato"),
                           labels = c("Baja", "Media", "Alta", "Sin dato")) |>
      sjlabelled::set_label(label = "Brecha salarial percibida (terciles, con sin dato)")
  )

# Comprobación: casos válidos y mediana de la razón por encuesta
cep_proc |>
  group_by(ola_cat) |>
  summarise(validos = sum(!is.na(brecha_salarial)),
            mediana_razon = median(razon_salarial, na.rm = TRUE))


cep_proc |>
  group_by(ola_cat) |>
  summarise(
    ambos_validos = sum(!is.na(ingreso_gerente) & !is.na(ingreso_obrero)),
    razon_menor_1 = sum(razon_salarial < 1, na.rm = TRUE)
  )

# Comprobación: casos por categoría de brecha, por encuesta, y límites de cada tercil
cep_proc |> count(ola_cat, brecha_cat) |> pivot_wider(names_from = ola_cat, values_from = n)

cep_proc |>
  filter(!is.na(tercil_brecha)) |>
  group_by(brecha_cat) |>
  summarise(n = n(), peso = sum(pond), min_razon = min(razon_salarial), max_razon = max(razon_salarial)) |>
  mutate(pct_pond = round(100 * peso / sum(peso), 1)) |>
  select(-peso)

## 2.7 Educación ======================
# Completó educación superior (6, 8 y 9) o no (0 a 5 y 7).
# 1999 usa esc_nivel_1 (sin postgrado); 2009 y 2019, esc_nivel_1_b (9 = postgrado).

cep_proc <- cep_proc |>
  mutate(educacion = coalesce(as.numeric(educacion_99), as.numeric(educacion_0919))) |>
  limpieza_na(educacion) |>
  mutate(
    educacion = educacion |>
      sjmisc::rec(rec = "0,1,2,3,4,5,7=0; 6,8,9=1") |>
      sjlabelled::set_label(label = "Educación superior completa") |>
      sjlabelled::set_labels(labels = c("No completó educación superior" = 0, "Completó educación superior" = 1))
  ) |>
  select(-educacion_99, -educacion_0919)


## 2.8 Estatus social subjetivo ======================
# En la CEP 1 = alto y 10 = bajo (2009 y 2019 ya se llevaron a esa escala en 00_bases.R, sección 3).
# Se invierte: 10 = alto.

cep_proc <- cep_proc |>
  limpieza_na(estatus_subjetivo) |>
  mutate(
    estatus_subjetivo = estatus_subjetivo |>
      sjmisc::rec(rec = "1=10;2=9;3=8;4=7;5=6;6=5;7=4;8=3;9=2;10=1") |>
      sjlabelled::set_label(label = "Estatus social subjetivo") |>
      sjlabelled::set_labels(labels = c("Bajo" = 1, "Alto" = 10))
  )


## 2.9 Posición política ======================
# 1 izquierda (centro izquierda e izquierda), 2 centro, 3 derecha (centro derecha y derecha),
# 4 sin posición (independiente y ninguna). Para los modelos entra como factor.

cep_proc <- cep_proc |>
  limpieza_na(posicion_politica) |>
  mutate(
    posicion_politica = posicion_politica |>
      sjmisc::rec(rec = "4,5=1;3=2;1,2=3;6,7=4") |>
      sjlabelled::set_label(label = "Posición política") |>
      sjlabelled::set_labels(labels = c("Izquierda" = 1, "Centro" = 2, "Derecha" = 3, "Sin posición" = 4)),
    posicion_politica_f = sjlabelled::as_label(posicion_politica, drop.na = TRUE)
  )


## 2.10 Sexo y edad ======================
# Edad continua y edad al cuadrado (ambas de control). La edad al cuadrado se divide por 100
# para que quede en una escala parecida a la edad: sin eso svyolr no converge (matriz singular).
# El coeficiente de edad2 equivale a 100 veces el de edad^2.

cep_proc <- cep_proc |>
  limpieza_na(sexo) |>
  limpieza_na(edad) |>
  mutate(
    sexo = sexo |>
      sjlabelled::set_label(label = "Sexo") |>
      sjlabelled::set_labels(labels = c("Hombre" = 1, "Mujer" = 2)),
    sexo_f = sjlabelled::as_label(sexo, drop.na = TRUE),
    edad  = as.numeric(edad) |> sjlabelled::set_label(label = "Edad (años)"),
    edad2 = (edad^2 / 100) |> sjlabelled::set_label(label = "Edad al cuadrado / 100")
  )


## 2.11 Centrado de las variables continuas ======================
# percepcion_meritocracia y brecha_salarial se centran en su media ponderada (pond) en la
# muestra analítica: casos completos en todas las variables de los modelos principales.
# vars_muestra debe coincidir con vars_comunes de 02_analisis.R (allí se comprueba).
# El 0 de las variables _c es el promedio de la muestra analítica. Las originales quedan para
# descriptivos y gráficos.

vars_muestra <- c("justicia_f", "decil_cat", "percepcion_meritocracia", "brecha_salarial",
                  "ola_cat", "sexo_f", "edad", "edad2", "educacion", "estatus_subjetivo",
                  "posicion_politica_f")

centrar <- function(x, w, en_muestra) {
  x <- as.numeric(x)
  x - weighted.mean(x[en_muestra], w[en_muestra])
}

cep_proc <- cep_proc |>
  mutate(
    en_muestra = if_all(all_of(vars_muestra), ~ !is.na(.x)),
    percepcion_meritocracia_c = centrar(percepcion_meritocracia, pond, en_muestra) |>
      sjlabelled::set_label(label = "Percepción de meritocracia (centrada en la media de la muestra analítica)"),
    brecha_salarial_c = centrar(brecha_salarial, pond, en_muestra) |>
      sjlabelled::set_label(label = "Brecha salarial percibida, log (centrada en la media de la muestra analítica)")
  ) |>
  select(-en_muestra)


## 2.12 Revisión ======================
# Una variable por vez, por ola. Cambia la variable según lo que quieras revisar.

cep_proc |> ver_variable_x_ola(ola_cat, posicion_politica)
cep_proc |> ver_variable_x_ola(ola_cat, justicia_f)
cep_proc |> ver_variable_x_ola(ola_cat, percepcion_meritocracia)
cep_proc |> ver_variable_x_ola(ola_cat, decil_cat)
cep_proc |> ver_variable_x_ola(ola_cat, brecha_cat)

## 2.13 Guardar la base recodificada ======================
saveRDS(cep_proc, ruta_proc("cep_proc.rds"))


# 3. Declaración de diseño ======================

# Para trabajar desde aquí sin correr la sección 2 (requiere las secciones 0 y 1):
# cep_proc <- readRDS(ruta_proc("cep_proc.rds"))

# Estrato con un solo conglomerado: aporta varianza cero (equivale a singleunit(certainty) de Stata)
options(survey.lonely.psu = "certainty")

svy_cep <- cep_proc |>
  mutate(secu_encuesta = paste(encuesta, secu, sep = "-")) |>   # conglomerado único entre encuestas
  as_survey(weights = pond, strata = estrato, ids = secu_encuesta, nest = TRUE)

# Comprobaciones
cep_proc |> distinct(encuesta, secu) |> count(encuesta)    # esperado: 301, 301 y 321

svy_cep |>
  group_by(ola_cat) |>
  summarise(n = unweighted(n()), N_pond = survey_total(vartype = NULL))

## 3.1 Guardar el diseño ======================
saveRDS(svy_cep, ruta_proc("svy_cep.rds"))


# 4. Limpieza del entorno ======================
# Quedan solo cep_proc y svy_cep. Al ejecutar este script con source() desde otro,
# también se borra lo que ese script haya creado antes del source().

rm(list = setdiff(ls(), c("cep_proc", "svy_cep")))
