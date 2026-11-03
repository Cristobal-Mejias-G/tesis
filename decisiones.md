# Decisiones metodológicas vigentes

Solo decisiones que siguen en pie, organizadas por tema. Si una decisión se reemplaza, se borra la anterior.

## Datos
- Fuente y versión de cada base: pendiente de registrar.

## Variables
- Percepción de meritocracia y brecha salarial (log) entran a los modelos centradas en su media ponderada (`pond`) de la muestra analítica (`percepcion_meritocracia_c`, `brecha_salarial_c`; 01_preparacion.R, 2.11). Las versiones originales se usan en descriptivos y gráficos.
- Año de la encuesta en dos versiones (01_preparacion.R, 2.2): `ola_cat`, factor con 1999 como referencia, para el efecto principal del año; y `ola_decada`, décadas desde 1999 (0, 1, 2), solo para las interacciones con el año como continua.

## Modelos
- Muestra analítica: casos completos en las variables de los modelos principales (justicia, `decil_cat`, meritocracia, brecha salarial continua, año y controles). Todos los modelos principales usan los mismos casos; `decil_cat` no resta casos porque "no reporta" es una categoría.
- Pruebas de Wald del ingreso: el modelo incluye `decil_cat` completo (decil 10 y no reporta, contra deciles 1 a 9), pero por la formulación teórica de las hipótesis las pruebas usan solo los coeficientes del decil 10 (efecto principal, interacción con meritocracia, interacciones con el año y prueba de linealidad). No reporta está para no perder casos y no tiene hipótesis propia.
- Los modelos principales (02_analisis.R) usan solo `decil_cat` como ingreso y `brecha_salarial` continua como brecha. Las medidas alternativas se revisan en un script de anexos.
- Cambio entre olas: dos especificaciones, ambas con `ola_cat` como efecto principal del año.
  - m7: cada predictor interactúa con `ola_cat`. El efecto principal es el de 1999 y cada interacción, la diferencia en 2009 o 2019 respecto de 1999. No supone una forma para el cambio.
  - m8 (sugerencia del profesor): cada predictor interactúa con `ola_decada`. El efecto principal es el de 1999 y cada interacción, el cambio del efecto por década ("transcurso del tiempo" en las tablas). Supone un cambio lineal y usa un coeficiente por predictor (una prueba de Wald con menos grados de libertad).
  - m8 va en el texto principal; m7 va en tabla aparte o anexo, porque contiene mucha información.
  - Las hipótesis se evalúan de forma lineal (m8) y no lineal (m7). La linealidad se contrasta en m7 con H0: b(X x 2019) - 2 b(X x 2009) = 0, por predictor (el ingreso en conjunto, 2 gl). Si se rechaza, el cambio no es lineal y se lee m7.
  - Gráficos de probabilidades predichas por ola y de diferencias según ingreso: m8 para el texto principal y m7 para el anexo. Los gráficos del total usan m6.
- Interacción ingreso x meritocracia (H3): se grafica con m6, como P(algo o muy justo) según meritocracia para cada categoría de ingreso, promediando las tres olas.
