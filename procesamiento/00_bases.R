# ARCHIVO: 00_bases.R ======================

# El siguiente script aborda:
# A. Carga de las bases (CEP consolidada e ISSP)
# B. Recuperación de variables desde la ISSP y unión con la CEP
#
# Entrada: input/data/original/ (CEP 39, 59 y 83; ISSP 1999, 2009 y 2019)
# Salida : input/data/proc/cep_completa.rds (base unida, variables originales).
#          01_preparacion.R parte de ese archivo. Este script se ejecuta una vez, y de nuevo
#          solo si cambian las bases o la unión.


# 0. Librerías y configuraciones ======================

if(!require('pacman')) install.packages('pacman')

pacman::p_load(
  tidyverse,
  haven,
  here
)

options(scipen = 999)


# 1. Funciones ======================

# Une las respuestas de vars en un solo texto (ej. "1_45_2_-8_..."), que sirve de llave
crear_clave <- function(data, vars) {
  data |>
    mutate(across(all_of(vars), ~ as.character(haven::zap_labels(.x)))) |>
    unite("clave", all_of(vars), sep = "_", remove = FALSE)
}

# Monto en pesos de la ISSP 1999 -> tramo de pobreza_32_*_2 de la CEP 39 (1 a 14, -8, -9)
a_tramo_cep99 <- function(x) {
  limites <- c(90000, 120000, 150000, 180000, 210000, 240000, 290000, 390000,
               600000, 1000000, 1500000, 2000000, 3000000)
  case_when(
    x == 99999999998 ~ -8,
    x >= 99999999997 ~ -9,
    TRUE ~ findInterval(x, limites + 999, left.open = TRUE) + 1
  )
}

# La variable nueva hereda label y labels de la variable CEP original
heredar_cep <- function(nuevo, original) {
  nuevo <- as.numeric(nuevo)
  attributes(nuevo) <- attributes(original)
  nuevo
}

ruta      <- function(archivo) here("input", "data", "original", archivo)
ruta_proc <- function(archivo) here("input", "data", "proc", archivo)


# 2. Bases de datos ======================

# Base de CEP consolidado
# Se recomienda cargar solamente si desea explorar la base de datos completa. Con el siguiente código se guarda una base filtrada para ahorrar tiempo

# cep_consolidada <- readRDS(ruta("base_consolidada_1994_2026_09092026.rds")) |> filter(encuesta %in% c(39, 59, 83))
# saveRDS(cep_consolidada, file = "input/data/original/cep_filtrada_39_59_83.rds")

cep_consolidada <- readRDS(ruta("cep_filtrada_39_59_83.rds"))

# ISSP filtrado por CH y nombres en minúscula
issp99 <- read_sav(ruta("ISSP_1999.sav")) |> rename_with(tolower) |> filter(v3 == 30)
issp09 <- read_sav(ruta("ISSP_2009.sav")) |> rename_with(tolower) |> filter(v4 == 152)
issp19 <- read_sav(ruta("ISSP_2019.sav")) |> rename_with(tolower) |> filter(country == 152)


# 3. Recuperación de variables desde la ISSP ======================
# La ISSP y la CEP de cada año son la misma encuesta (las mismas personas), pero cada
# base publica variables distintas. De la ISSP se toman:
#   - 1999: ingreso percibido del presidente de empresa (v16) y del obrero (v21).
#           La CEP 39 solo los trae en tramos.
#   - 2009 y 2019: estatus social subjetivo, que la CEP no trae.
#
# En cada año se siguen los mismos pasos:
#   a. Llave: dar a cada caso ISSP el id_bu de su caso en la CEP.
#   b. Comprobación: verificar que la llave junta a la misma persona.
#      Si alguna comprobación falla, el script se detiene.
#   c. Variables: dejarlas con la codificación de la CEP.
# Resultado de cada año: una tabla con id_bu y las variables recuperadas.
# En 3.4 esas tablas se agregan a la CEP.

## 3.1 ISSP 1999 ======================

cep99 <- cep_consolidada |>
  filter(encuesta == 39)

### a. Llave ----
# La ISSP 1999 no trae el id de la CEP. Como llave se usa la combinación de 13 respuestas
# que están en ambas bases: si dos casos dan las mismas 13 respuestas, son la misma persona.
# Cada fila empareja la variable ISSP (izquierda) con la CEP (derecha).
llave_99 <- c(
  sex     = "sexo",
  age     = "edad",
  marital = "estado_civil_b",
  wrkst   = "info_enc_12_b",   # situación laboral
  v4      = "pobreza_29_a",    # importancia de venir de familia rica
  v5      = "pobreza_29_b",    # importancia de tener contactos
  v6      = "pobreza_30_a",    # se paga por el esfuerzo
  v7      = "pobreza_30_b",    # se paga por las capacidades
  v8      = "pobreza_30_c",    # para llegar arriba hay que ser corrupto
  v9      = "pobreza_30_e",    # desigualdad beneficia a los ricos
  v10     = "pobreza_30_f",    # se estudia para ganar más
  v11     = "pobreza_30_d",    # diferencias de ingreso son necesarias
  v12     = "pobreza_30_g"     # desigualdad por falta de unión
)

# Antes de comparar, la ISSP se lleva a los códigos de la CEP:
# no sabe 8 -> -8, no contesta 9 -> -9, y los NA de estado civil y situación laboral -> -9
issp99_rec <- issp99 |>
  mutate(
    fila_issp = row_number(),
    across(all_of(names(llave_99)), ~ as.numeric(haven::zap_labels(.x))),
    across(c(marital, wrkst), ~ tidyr::replace_na(.x, -9)),
    across(c(v4, v5, v6, v7, v8, v9, v10, v11, v12),
           ~ case_when(.x == 8 ~ -8, .x == 9 ~ -9, TRUE ~ .x))
  )

# Puente: cada fila ISSP con el id_bu de su caso CEP.
# "one-to-one" detiene el script si una llave se repite en alguna de las dos bases.
puente_99 <- issp99_rec |>
  crear_clave(names(llave_99)) |>
  select(fila_issp, clave) |>
  left_join(
    cep99 |> crear_clave(unname(llave_99)) |> select(clave, id_bu),
    by = "clave", relationship = "one-to-one"
  )

### b. Comprobación ----
# 1. Los 1503 casos ISSP encuentran su caso CEP
stopifnot(nrow(puente_99) == nrow(cep99), !anyNA(puente_99$id_bu))

# 2. Prueba con variables que no están en la llave: el monto que da la ISSP debe caer
#    en el tramo que la CEP registró para la misma persona
validacion_99 <- puente_99 |>
  left_join(issp99_rec |> select(fila_issp, v16, v21), by = "fila_issp") |>
  left_join(cep99 |> select(id_bu, pobreza_32_c_2, pobreza_32_h_2), by = "id_bu")

stopifnot(
  all(a_tramo_cep99(as.numeric(validacion_99$v16)) == as.numeric(validacion_99$pobreza_32_c_2)),
  all(a_tramo_cep99(as.numeric(validacion_99$v21)) == as.numeric(validacion_99$pobreza_32_h_2))
)

### c. Variables ----
# v16: presidente de una gran empresa nacional; v21: obrero no calificado de una fábrica.
# 99999999998 (no sabe) y 99999999999 (no contesta) pasan a -9.
issp99_vars <- puente_99 |>
  left_join(issp99_rec |> select(fila_issp, v16, v21), by = "fila_issp") |>
  transmute(
    id_bu,
    gerente_issp = if_else(as.numeric(v16) >= 99999999996, -9, as.numeric(v16)),
    obrero_issp  = if_else(as.numeric(v21) >= 99999999996, -9, as.numeric(v21))
  )

## 3.2 ISSP 2009 ======================

### a. Llave ----
# v3 de la ISSP es el id_bu_encuesta de la CEP
issp09_rec <- issp09 |>
  transmute(
    id_bu  = paste0(as.numeric(haven::zap_labels(v3)), "-59"),
    sex    = as.numeric(haven::zap_labels(sex)),
    age    = as.numeric(haven::zap_labels(age)),
    v44    = as.numeric(haven::zap_labels(v44))
  )

### b. Comprobación ----
# Los 1505 casos se unen y en todos coinciden sexo y edad
chequeo_09 <- cep_consolidada |>
  filter(encuesta == 59) |>
  select(id_bu, sexo, edad) |>
  inner_join(issp09_rec, by = "id_bu", relationship = "one-to-one")

stopifnot(nrow(chequeo_09) == 1505,
          all(chequeo_09$sexo == chequeo_09$sex),
          all(chequeo_09$edad == chequeo_09$age))

### c. Variables ----
# v44: estatus subjetivo, 1 = abajo y 10 = arriba. La CEP usa la escala al revés
# (1 = alto, 10 = bajo), así que se invierte con 11 - x. Otros códigos pasan a -9.
issp09_vars <- issp09_rec |>
  transmute(
    id_bu,
    estatus_issp = case_when(v44 %in% 1:10 ~ 11 - v44, !is.na(v44) ~ -9)
  )

## 3.3 ISSP 2019 ======================

### a. Llave ----
# Los últimos 4 dígitos de caseid son el id_bu_encuesta de la CEP
issp19_rec <- issp19 |>
  transmute(
    id_bu  = paste0(as.numeric(haven::zap_labels(caseid)) %% 10000, "-83"),
    sex    = as.numeric(haven::zap_labels(sex)),
    age    = as.numeric(haven::zap_labels(age)),
    topbot = as.numeric(haven::zap_labels(topbot))
  )

### b. Comprobación ----
# 1374 de los 1380 casos CEP están en la ISSP; en todos coinciden sexo y edad
chequeo_19 <- cep_consolidada |>
  filter(encuesta == 83) |>
  select(id_bu, sexo, edad) |>
  inner_join(issp19_rec, by = "id_bu", relationship = "one-to-one")

stopifnot(nrow(chequeo_19) == 1374,
          all(chequeo_19$sexo == chequeo_19$sex),
          all(chequeo_19$edad == chequeo_19$age))

### c. Variables ----
# topbot: misma escala y misma inversión que v44 en 2009
issp19_vars <- issp19_rec |>
  transmute(
    id_bu,
    estatus_issp = case_when(topbot %in% 1:10 ~ 11 - topbot, !is.na(topbot) ~ -9)
  )

## 3.4 Unión con la CEP ======================
# Las tres tablas se agregan a la CEP por id_bu. Cada variable nueva toma el valor
# de la CEP cuando existe y el de la ISSP cuando la CEP viene vacía:
#   - pobreza_32_c y pobreza_32_h vienen vacías en 1999 -> ahí se usa la ISSP
#   - pobreza_40 viene vacía en 2009 y 2019 -> ahí se usa la ISSP

issp_vars <- bind_rows(issp99_vars, issp09_vars, issp19_vars)

cep_completa <- cep_consolidada |>
  left_join(issp_vars, by = "id_bu", relationship = "one-to-one") |>
  mutate(
    pobreza_32_c_agregados = coalesce(as.numeric(pobreza_32_c), gerente_issp),
    pobreza_32_h_agregados = coalesce(as.numeric(pobreza_32_h), obrero_issp),
    pobreza_40_agregados   = coalesce(as.numeric(pobreza_40),   estatus_issp),

    # Label y labels de la versión CEP se heredan de la variable original
    pobreza_32_c_agregados = heredar_cep(pobreza_32_c_agregados, pobreza_32_c),
    pobreza_32_h_agregados = heredar_cep(pobreza_32_h_agregados, pobreza_32_h),
    pobreza_40_agregados   = heredar_cep(pobreza_40_agregados,   pobreza_40)
  ) |>
  select(-gerente_issp, -obrero_issp, -estatus_issp)

# Comprobaciones
stopifnot(nrow(cep_completa) == nrow(cep_consolidada))   # no se pierden ni duplican casos

# Casos con dato válido por encuesta
cep_completa |>
  group_by(encuesta) |>
  summarise(across(c(pobreza_32_c_agregados, pobreza_32_h_agregados, pobreza_40_agregados),
                   ~ sum(!is.na(.x) & .x >= 0)))

## 3.5 Guardar la base unida ======================
saveRDS(cep_completa, ruta_proc("cep_completa.rds"))


# 4. Limpieza del entorno ======================

rm(list = setdiff(ls(), "cep_completa"))
