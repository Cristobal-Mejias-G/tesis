# Guía personal para leer los resultados

Insumo para entender y defender los modelos. No va en la tesis. Los números son de la corrida del 3 de noviembre de 2026 (`output/resultados_para_claude.md`).

## 1. Cómo leer una fila de la tabla

- Coeficiente (log-odds). Positivo: más probabilidad de responder cerca de "muy justo". Negativo: más cerca de "muy injusto". El mismo coeficiente vale para los cuatro cortes entre categorías (supuesto de odds proporcionales).
- OR = exp(coeficiente). Brecha en el modelo 6: exp(-0,159) = 0,85, es decir, cada unidad de brecha (log) baja 15% los odds de responder en una categoría más alta.
- Error estándar entre paréntesis. Coeficiente dividido por su error estándar da el z; con |z| > 1,96 el valor p es menor que 0,05. Ejemplo: decil 10 en el modelo 1 es 0,254 / 0,131 = 1,94, por eso queda en el límite (p ≈ 0,052).
- Umbrales (1|2, 2|3, ...): solo posicionan las categorías; no se interpretan.
- El coeficiente no es un cambio en probabilidad. Para eso están las probabilidades predichas y las diferencias en puntos porcentuales.

## 2. Prueba de Wald

Un término con varios coeficientes (el ingreso tiene dos: decil 10 y no reporta; cada interacción tiene entre dos y cuatro) se evalúa junto. Hipótesis nula: todos son cero a la vez. Un p < 0,05 dice que el término aporta, no dice cuál coeficiente ni en qué dirección. Por eso en H3 puede haber un coeficiente significativo (decil 10 x meritocracia, p < 0,05) y una Wald que no lo es (p = 0,126): la Wald incluye también `no reporta x meritocracia`, que no aporta nada y le resta potencia.

## 3. Interacciones

- Modelo 3 o 6: el coeficiente de meritocracia es la pendiente en los deciles 1 a 9. La pendiente en el decil 10 es la suma: -0,016 + 0,207 = 0,191 (modelo 3). El coeficiente del decil 10 solo corresponde a meritocracia igual a 0, que no existe en la escala (1 a 5), así que no se lee solo.
- Modelo 7: 1999 es la referencia. El coeficiente de cada variable es su asociación en 1999. La de 2009 es la suma con su interacción: meritocracia 0,429 + (-0,437) = -0,008; brecha -0,033 + (-0,040) = -0,073 en 2009 y -0,033 + (-0,290) = -0,323 en 2019; decil 10 -0,095 + 0,693 = 0,598 en 2009.
- Los coeficientes de 2009 y 2019 en el modelo 7 (0,688 y 2,144) no se interpretan: corresponden a meritocracia 0, brecha 0 y decil de referencia.
- Una interacción significativa dice que las pendientes difieren. Que una pendiente sea significativa y otra no, por sí solo, no lo dice (por eso se mira la interacción y no solo los modelos por ola).

## 4. Por qué no comparar coeficientes entre modelos

En un logit ordinal la escala del coeficiente cambia al agregar variables o al cambiar la muestra (los modelos por ola tienen escala distinta cada uno). Se comparan signos y significancia; para magnitudes, probabilidades predichas.

## 5. Modelo por modelo, en una línea

- M1: ingreso solo. Decil 10 positivo, límite de significancia con controles.
- M2: meritocracia sola. Nula (0,006).
- M3: ingreso, meritocracia e interacción. La interacción decil 10 x meritocracia es 0,207.
- M4: brecha sola. Negativa y clara (-0,145).
- M5: año solo. Caída en 2009 (-0,489) y 2019 (-0,309) respecto de 1999.
- M6: todo junto, con la interacción de H3. Brecha -0,159, año -0,605 y -0,485, interacción 0,202.
- M7: M6 sin la interacción de H3 y con cada variable principal por año. Wald: ingreso 0,044, meritocracia < 0,001, brecha 0,005.
- Sufijo `_b`: mismo modelo sin controles.

## 6. Frases para no equivocarse al defender

- "No significativo" no es "no hay asociación": con 837 casos en 1999 el intervalo del decil 10 va de -12,8 a 11,2 puntos.
- El modelo 7 no está anidado en el 6 (no tiene la interacción de H3), así que no se pueden comparar con una prueba conjunta.
- Meritocracia 1999 vs 2009 y 2019 mezcla cambio real y cambio de ítem. La comparación limpia es 2009 vs 2019.
- Los extremos de la brecha (-0,29 y 7,13 en log, razón de 0,75 a unas 1.250 veces) son pocos casos; las probabilidades en los extremos exageran.

## 7. Preguntas que pueden hacerte

- ¿Por qué cayó la preferencia si H5 esperaba un aumento? Respuesta honesta: los datos no lo explican; las asociaciones cambian, pero eso describe, no explica.
- ¿Por qué el ingreso solo importa en 2009? No lo sabemos; el modelo no lo explica. Poder estadístico limitado en 1999 y 2019.
- ¿La meritocracia importó solo en 1999? Con el ítem de 1999, sí; con el ítem común de 2009 y 2019, no. El diseño no separa ítem de período.
- ¿Los casos perdidos sesgan? En 1999 se pierde 44% por la brecha; la versión con brecha categórica (anexo) intenta responder esto.
