# ARCHIVO: 03_anexos.R ======================

# Análisis para el anexo. Usa los objetos de 02_analisis.R (si no están en memoria, lo ejecuta).
# 1. Nivel de la variable dependiente por ola: base completa, muestra analítica y excluidos
# 2. Descriptivos por ola en la muestra analítica (ponderados): variables continuas y categóricas
# 3. Pruebas del modelo: odds proporcionales (Brant y logit acumulados), Wald conjuntas,
#    pseudo-R2 y forma funcional (año lineal y términos cuadráticos)
# 4. Guardado: output/tablas/03_anexos.rds (lo lee apendices/a-materiales.qmd) y un bloque
#    agregado a output/resultados.md
#
# El modelo por año (m_anio), los modelos por ola con H2b y los modelos sin controles se
# estiman en 02_analisis.R; el anexo los lee de 02_tablas.rds.


# 0. Configuración ======================

if (!exists("mods") || !exists("escribir_bloque")) {
  source(here::here("procesamiento", "02_analisis.R"), encoding = "UTF-8")
}

options(survey.lonely.psu = "certainty")
set.seed(555)


# 1. Nivel por ola en la base completa ======================
# ¿La caída entre 1999 y 2009 depende de la muestra analítica? En 1999 la muestra pierde 44 %
# de los casos (sobre todo por la brecha), pero la pregunta de justicia solo tiene 4 % de
# perdidos. Se compara la distribución ponderada (injusto, ni justo ni injusto, justo) en la
# base completa, en la muestra analítica y en los casos excluidos de ella.
# Se filtra sobre el diseño, no sobre la base.

svy_nivel <- svy_cep |>
  filter(!is.na(justicia_f)) |>
  mutate(completo = if_all(all_of(vars_comunes), ~ !is.na(.x)))

pct_nivel <- function(d, muestra) {
  t <- svytable(~ justicia_f + ola_cat, d, round = FALSE)
  p <- prop.table(t, 2)
  n <- table(d$variables$ola_cat)
  tibble(
    Ola     = colnames(p),
    Muestra = muestra,
    n       = as.numeric(n[colnames(p)]),
    injusto = 100 * colSums(p[c("Muy injusto", "Algo injusto"), , drop = FALSE]),
    neutro  = 100 * p["Ni justo ni injusto", ],
    justo   = 100 * colSums(p[c("Algo justo", "Muy justo"), , drop = FALSE])
  )
}

tabla_nivel <- bind_rows(
  pct_nivel(svy_nivel, "Base completa"),
  pct_nivel(filter(svy_nivel, completo), "Muestra analítica"),
  pct_nivel(filter(svy_nivel, !completo), "Excluidos")
) |>
  mutate(Muestra = factor(Muestra, levels = c("Base completa", "Muestra analítica", "Excluidos"))) |>
  arrange(Ola, Muestra)

tabla_nivel

# Comprobación: la muestra analítica coincide con la figura de distribución (4.1 de 02_analisis.R)
stopifnot(abs(filter(tabla_nivel, Ola == "1999", Muestra == "Muestra analítica")$justo -
                100 * filter(lab_likert, grepl("^1999", ola))$justo) < 1e-6)

gt_nivel <- tabla_nivel |>
  mutate(n = f0(n), across(c(injusto, neutro, justo), f1)) |>
  gt(groupname_col = "Ola") |>
  cols_label(n = "n", injusto = "Injusto (%)", neutro = "Ni justo ni injusto (%)",
             justo = "Justo (%)") |>
  cols_align(align = "center", columns = -Muestra) |>
  tab_header(title = "Justicia de mercado en salud por ola: base completa, muestra analítica y excluidos") |>
  tab_source_note(paste("Porcentajes ponderados (pond), sin intervalos. n sin ponderar. Base completa:",
                        "casos con respuesta en la variable dependiente. Excluidos: casos de la base",
                        "completa que no entran a la muestra analítica."))

gt_nivel


# 2. Descriptivos por ola ======================
# Muestra analítica (svy_modelo), ponderados con el diseño. Variables continuas: media con
# IC 95 %, mediana y desviación estándar; categóricas: porcentajes por ola.
# La brecha va también como razón gerente / obrero (sin logaritmo), que es más fácil de leer.
# La razón no tiene unidad y se compara entre olas; los montos de gerente y obrero están en
# pesos nominales de cada año, así que su nivel no se compara entre olas sin deflactar.
# La razón es muy asimétrica: la media queda arriba de la mediana.

vars_cont <- c(
  "Razón salarial percibida (gerente / obrero)"            = "razon_salarial",
  "Brecha salarial percibida (log)"                        = "brecha_salarial",
  "Ingreso percibido del presidente de una gran empresa"  = "ingreso_gerente",
  "Ingreso percibido de un obrero no calificado"           = "ingreso_obrero",
  "Percepción de meritocracia (1 a 5)"                     = "percepcion_meritocracia",
  "Estatus social subjetivo"                               = "estatus_subjetivo",
  "Edad"                                                   = "edad"
)

desc_cont <- imap_dfr(vars_cont, \(v, etiqueta) {
  svy_modelo |>
    mutate(x = as.numeric(!!sym(v))) |>
    group_by(ola_cat) |>
    summarise(media   = survey_mean(x, vartype = "ci"),
              mediana = survey_median(x, vartype = NULL),
              de      = survey_sd(x),
              n       = unweighted(n())) |>
    mutate(Variable = etiqueta, .before = 1)
}) |>
  mutate(Variable = factor(Variable, levels = names(vars_cont))) |>
  rename(Ola = ola_cat, li = media_low, ls = media_upp)

desc_cont

vars_cat <- c(
  "Justicia de mercado en salud" = "justicia_f",
  "Ingreso"                      = "decil_cat",
  "Educación superior completa"  = "educacion_f",
  "Posición política"            = "posicion_politica_f",
  "Sexo"                         = "sexo_f"
)

svy_desc <- svy_modelo |>
  mutate(educacion_f = factor(educacion, levels = 0:1, labels = c("No", "Sí")))

desc_cat <- imap_dfr(vars_cat, \(v, etiqueta) {
  t <- svytable(reformulate(c(v, "ola_cat")), svy_desc, round = FALSE)
  as.data.frame(100 * prop.table(t, 2), responseName = "pct") |>
    rename(Categoria = 1, Ola = ola_cat) |>
    mutate(Variable = etiqueta, Categoria = as.character(Categoria), .before = 1)
}) |>
  pivot_wider(names_from = Ola, values_from = pct)

desc_cat

# Comprobación: los porcentajes de cada variable suman 100 en cada ola
stopifnot(desc_cat |> group_by(Variable) |> summarise(across(c(`1999`, `2009`, `2019`), sum)) |>
            select(-Variable) |> unlist() |> (\(x) abs(x - 100) < 1e-8)() |> all())

# Decimales según la escala de cada variable
dec_cont <- c(razon_salarial = 1, brecha_salarial = 2, ingreso_gerente = 0, ingreso_obrero = 0,
              percepcion_meritocracia = 2, estatus_subjetivo = 2, edad = 1)

gt_desc_cont <- desc_cont |>
  mutate(d = dec_cont[vars_cont[as.character(Variable)]],
         across(c(media, li, ls, mediana, de), \(x) map2_chr(x, d, num)),
         IC = paste0("[", li, "; ", ls, "]"),
         n  = f0(n)) |>
  select(Variable, Ola, n, media, IC, mediana, de) |>
  gt(groupname_col = "Variable") |>
  cols_label(n = "n", media = "Media", IC = "IC 95 %", mediana = "Mediana", de = "DE") |>
  cols_align(align = "center", columns = -Ola) |>
  tab_header(title = "Variables continuas por ola (muestra analítica, ponderado)") |>
  tab_source_note(paste("Media, mediana y DE ponderadas (pond); IC 95 % con el diseño muestral.",
                        "n sin ponderar. Ingresos percibidos en pesos nominales de cada año."))

gt_desc_cat <- desc_cat |>
  mutate(across(c(`1999`, `2009`, `2019`), f1)) |>
  gt(groupname_col = "Variable") |>
  cols_label(Categoria = "") |>
  cols_align(align = "center", columns = c(`1999`, `2009`, `2019`)) |>
  tab_spanner(label = "Porcentaje ponderado", columns = c(`1999`, `2009`, `2019`)) |>
  tab_header(title = "Variables categóricas por ola (muestra analítica, ponderado)") |>
  tab_source_note("Porcentajes ponderados (pond) por columna.")

gt_desc_cont
gt_desc_cat


# 3. Pruebas del modelo ======================
# Sobre el modelo 8 (modelo principal sin interacciones con el tiempo).

m8       <- mods$principales_control$m8
f8       <- formula(terms(m8))
terminos <- attr(terms(m8), "term.labels")
datos8   <- svy_modelo$variables

## 3.1 Odds proporcionales ======================
# a) Brant: polr sin ponderar (brant no acepta svyolr). Solo diagnóstico: con N grande rechaza
#    con facilidad.
polr8  <- MASS::polr(f8, data = datos8, Hess = TRUE)
brant8 <- brant::brant(polr8)   # imprime la tabla; devuelve la matriz X2, df, probability

tabla_brant <- as_tibble(brant8, rownames = "termino") |>
  rename(chi2 = X2, gl = df, p = probability)

# b) Logit acumulados con el diseño: un svyglm por corte (y >= 2, ..., y >= 5), mismos términos.
#    Mismo signo que svyolr (positivo = más cerca de "muy justo"). Si los coeficientes son
#    parecidos entre cortes, el supuesto se sostiene en lo sustantivo.
cortes <- set_names(2:5, c(">= Algo injusto", ">= Ni justo ni injusto", ">= Algo justo", "= Muy justo"))

mods_corte <- map(cortes, \(k) {
  d <- mutate(svy_modelo, y_corte = as.numeric(as.integer(justicia_f) >= k))
  svyglm(reformulate(terminos, response = "y_corte"), design = d, family = quasibinomial())
})

coef_corte <- imap_dfr(mods_corte, \(m, corte) {
  b <- coef(m)[-1]; se <- sqrt(diag(vcov(m)))[names(b)]
  tibble(corte, termino = names(b), b, li = b - 1.96 * se, ls = b + 1.96 * se)
}) |>
  bind_rows(tibble(corte = "Ordinal (modelo 8)", termino = names(coef(m8)), b = coef(m8),
                   li = b - 1.96 * sqrt(diag(vcov(m8)))[names(b)],
                   ls = b + 1.96 * sqrt(diag(vcov(m8)))[names(b)])) |>
  filter(termino %in% names(nombres_sin_control), !grepl("\\|", termino)) |>
  mutate(termino = factor(unlist(nombres_sin_control[termino]), levels = rev(unlist(nombres_sin_control))),
         corte   = factor(corte, levels = c(names(cortes), "Ordinal (modelo 8)")))

# Colores de las categorías de respuesta (cols_justicia2 de 02_analisis.R): de ciruela a naranjo
# según el corte; el ordinal en el neutro oscuro de las figuras de líneas.
cols_corte <- set_names(c(cols_justicia2[c(1, 2, 4, 5)], "#A89A87"), levels(coef_corte$corte))

g_corte <- ggplot(coef_corte, aes(b, termino, colour = corte)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_pointrange(aes(xmin = li, xmax = ls), position = position_dodge(width = 0.6), size = 0.25) +
  scale_colour_manual(values = cols_corte) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(x = "Coeficiente (log-odds, IC 95 %)", y = NULL, colour = "Corte") +
  theme_minimal(base_size = 10) +
  theme(legend.position = "bottom")

if (interactive()) print(g_corte)

ggsave(file.path(dir_figuras, "03_odds_proporcionales.png"), g_corte,
       width = 18, height = 14, units = "cm", dpi = 300, bg = "white")

## 3.2 Wald conjuntas ======================
# Términos con más de un coeficiente en m8 y bloque completo de interacciones con el tiempo en m9.
# prueba_wald (02_analisis.R) equivale a regTermTest y busca los coeficientes por nombre.
m9 <- mods$tiempo$m9
x_tiempo <- grep(":ola_decada$", names(coef(m9)), value = TRUE)

tabla_wald <- tribble(
  ~Modelo,    ~Prueba,                                        ~modelo, ~termino,
  "Modelo 8", "Ingreso (decil 10 y no reporta)",               m8,      "decil_cat",
  "Modelo 8", "Año (2009 y 2019)",                             m8,      "ola_cat",
  "Modelo 8", "Posición política",                             m8,      "posicion_politica_f",
  "Modelo 8", "Ingreso x meritocracia (bloque)",               m8,      "decil_cat:percepcion_meritocracia_c",
  "Modelo 9", "Interacciones con el transcurso del tiempo (bloque)", m9, x_tiempo
) |>
  mutate(gl = map2_int(modelo, termino, \(m, t) length(if (all(t %in% names(coef(m)))) t else
                                                          intersect(m$columnas[[t]], names(coef(m))))),
         p  = map2_dbl(modelo, termino, prueba_wald)) |>
  select(Modelo, Prueba, gl, p)

tabla_wald

# Pseudo-R2 (McFadden y Nagelkerke): solo descriptivos, con polr sin ponderar.
pseudo_r2 <- function(m) {
  ajuste <- MASS::polr(formula(terms(m)), data = datos8)
  nulo   <- MASS::polr(justicia_f ~ 1, data = datos8)
  ll1 <- as.numeric(logLik(ajuste)); ll0 <- as.numeric(logLik(nulo)); n <- nrow(datos8)
  tibble(mcfadden   = 1 - ll1 / ll0,
         nagelkerke = (1 - exp(2 * (ll0 - ll1) / n)) / (1 - exp(2 * ll0 / n)))
}

# Mismos modelos que la tabla principal de 04-resultados.qmd: m1_b a m7_b (sin controles), m8 y m9
tabla_r2 <- map_dfr(c(mods$principales_sin_control, mods$principales_control["m8"], mods$tiempo),
                    pseudo_r2) |>
  mutate(Modelo = paste("Modelo", 1:9), .before = 1)

tabla_r2

## 3.3 Forma funcional ======================
# a) Año en m8: con olas cada 10 años, el efecto es lineal si b(2019) = 2 b(2009) (1 gl).
#    La linealidad de las interacciones con el tiempo está en 02_analisis.R (tabla_linealidad).
# b) Predictores continuos en m8: término cuadrático; si no es significativo, la forma lineal
#    basta (la brecha ya está en logaritmo).
L_anio <- set_names(numeric(length(coef(m8))), names(coef(m8)))
L_anio[c("ola_cat2009", "ola_cat2019")] <- c(-2, 1)
desvio_anio <- sum(L_anio * coef(m8))
p_anio <- pf(desvio_anio^2 / drop(t(L_anio) %*% vcov(m8)[names(L_anio), names(L_anio)] %*% L_anio),
             1, m8$gl_diseno, lower.tail = FALSE)

cuadratico <- function(var) {
  t2 <- paste0("I(", var, "^2)")
  m  <- estimar(c(principales, t2), controles = TRUE, x_meritocracia = TRUE)
  tibble(b = coef(m)[t2], p = prueba_wald(m, t2))
}

tabla_forma <- bind_rows(
  tibble(Prueba = "Año: b(2019) - 2 b(2009)", b = desvio_anio, p = p_anio),
  mutate(cuadratico("brecha_salarial_c"), Prueba = "Brecha salarial (log) al cuadrado"),
  mutate(cuadratico("percepcion_meritocracia_c"), Prueba = "Meritocracia al cuadrado")
) |>
  select(Prueba, b, p)

tabla_forma


# 4. Guardado ======================

anexos <- list(
  nivel            = gt_nivel,
  desc_cont        = gt_desc_cont,
  desc_cat         = gt_desc_cat,
  brant            = tabla_brant,
  wald             = tabla_wald,
  r2               = tabla_r2,
  forma            = tabla_forma
)

saveRDS(anexos, file.path(dir_tablas, "03_anexos.rds"))

escribir_bloque("Anexo: nivel por ola en la base completa, la muestra analítica y los excluidos",
                mutate(tabla_nivel, across(c(injusto, neutro, justo), \(x) round(x, 1))),
                nota = "Porcentajes ponderados. n sin ponderar.")
