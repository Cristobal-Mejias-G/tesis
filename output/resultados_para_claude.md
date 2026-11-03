# Resultados de los modelos

Generado por procesamiento/02_analisis.R el 2026-11-03.

- Variable dependiente: justicia de mercado en salud, cinco categorías (muy injusto a muy justo).
- Modelo: regresión logística ordinal con diseño muestral complejo (svyolr, odds proporcionales).
- Coeficientes en log-odds; positivo = respuestas más cercanas a "muy justo". OR = exp(b).
- Errores estándar entre paréntesis; prueba z. *** p < 0,001; ** p < 0,01; * p < 0,05.
- Referencias: deciles 1 a 9, hombre, izquierda, 1999.
- Meritocracia y brecha (_c) centradas en su media ponderada de la muestra analítica.
- "Wald X (p)": valor p de la prueba de Wald de X. En el ingreso se prueban solo los coeficientes
  del decil 10 (no reporta está para no perder casos y no tiene hipótesis propia).
- En el modelo con interacciones x año, el efecto principal es el de 1999 y cada interacción,
  la diferencia respecto de 1999.
- En el modelo con interacciones x década (ola_decada = 0, 1, 2), el efecto principal es el de 1999
  y cada interacción, el cambio del efecto por década (supone un cambio lineal).

## Especificación de cada modelo

Términos de cada modelo de la tabla siguiente (los controles se resumen en la última columna).

```
 modelo                                                                                                                                                                      terminos controles
     m1                                                                                                                                                                     decil_cat        Sí
     m2                                                                                                                                                     percepcion_meritocracia_c        Sí
     m3                                                                                                   decil_cat + percepcion_meritocracia_c + decil_cat:percepcion_meritocracia_c        Sí
     m4                                                                                                                                                             brecha_salarial_c        Sí
     m5                                                                                                                                                                       ola_cat        Sí
     m6                                                                     decil_cat + percepcion_meritocracia_c + brecha_salarial_c + ola_cat + decil_cat:percepcion_meritocracia_c        Sí
   m1_b                                                                                                                                                                     decil_cat        No
   m2_b                                                                                                                                                     percepcion_meritocracia_c        No
   m3_b                                                                                                   decil_cat + percepcion_meritocracia_c + decil_cat:percepcion_meritocracia_c        No
   m4_b                                                                                                                                                             brecha_salarial_c        No
   m5_b                                                                                                                                                                       ola_cat        No
     m8 decil_cat + percepcion_meritocracia_c + brecha_salarial_c + ola_cat + ola_decada + decil_cat:ola_decada + percepcion_meritocracia_c:ola_decada + brecha_salarial_c:ola_decada        Sí
     m7                       decil_cat + percepcion_meritocracia_c + brecha_salarial_c + ola_cat + decil_cat:ola_cat + percepcion_meritocracia_c:ola_cat + brecha_salarial_c:ola_cat        Sí
```

## Modelos principales

Muestra principal; todos los modelos usan los mismos casos.

```

======================================================================================================================================================================================================================================
                                                  m1            m2            m3            m4            m5            m6            m1_b          m2_b          m3_b          m4_b          m5_b          m8            m7          
--------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
Ingreso: decil 10 (H1; ref. deciles 1 a 9)           0.254                       0.242                                     0.256         0.356 **                    0.333 **                                  0.109        -0.095    
                                                    (0.131)                     (0.131)                                   (0.133)       (0.121)                     (0.120)                                   (0.234)       (0.267)   
Ingreso: no reporta (H1; ref. deciles 1 a 9)        -0.056                      -0.052                                    -0.016        -0.030                      -0.034                                    -0.169        -0.481    
                                                    (0.108)                     (0.111)                                   (0.117)       (0.106)                     (0.110)                                   (0.230)       (0.262)   
Percepción de meritocracia (H2)                                    0.006        -0.016                                     0.070                       0.015        -0.015                                     0.376 ***     0.429 ***
                                                                  (0.037)       (0.042)                                   (0.045)                     (0.037)       (0.042)                                   (0.064)       (0.073)   
Brecha salarial, log (H4)                                                                     -0.145 ***                  -0.159 ***                                              -0.121 ***                   0.001        -0.033    
                                                                                              (0.037)                     (0.038)                                                 (0.036)                     (0.066)       (0.076)   
2009 (H5; ref. 1999)                                                                                        -0.489 ***    -0.606 ***                                                            -0.458 ***    -0.837 ***    -0.988 ***
                                                                                                            (0.118)       (0.124)                                                               (0.119)       (0.131)       (0.143)   
2019 (H5; ref. 1999)                                                                                        -0.309 *      -0.485 ***                                                            -0.280 *      -0.710 ***    -0.790 ***
                                                                                                            (0.131)       (0.145)                                                               (0.126)       (0.164)       (0.171)   
Mujer (ref. hombre)                                 -0.095        -0.103        -0.091        -0.121        -0.105        -0.103                                                                              -0.103        -0.106    
                                                    (0.073)       (0.073)       (0.074)       (0.073)       (0.073)       (0.074)                                                                             (0.073)       (0.073)   
Edad                                                -0.008        -0.007        -0.008        -0.007        -0.008        -0.008                                                                              -0.009        -0.009    
                                                    (0.012)       (0.012)       (0.012)       (0.012)       (0.012)       (0.012)                                                                             (0.012)       (0.012)   
Edad al cuadrado / 100                               0.011         0.011         0.011         0.011         0.012         0.013                                                                               0.013         0.013    
                                                    (0.012)       (0.012)       (0.012)       (0.012)       (0.012)       (0.012)                                                                             (0.012)       (0.012)   
Educación superior completa                          0.077         0.121         0.063         0.160         0.147         0.126                                                                               0.146         0.125    
                                                    (0.098)       (0.094)       (0.100)       (0.093)       (0.095)       (0.101)                                                                             (0.102)       (0.102)   
Estatus subjetivo                                    0.027         0.034         0.026         0.036         0.031         0.023                                                                               0.024         0.026    
                                                    (0.027)       (0.027)       (0.027)       (0.027)       (0.027)       (0.027)                                                                             (0.027)       (0.027)   
Centro (ref. izquierda)                              0.249         0.235         0.248         0.232         0.280 *       0.299 *                                                                             0.324 *       0.323 *  
                                                    (0.130)       (0.129)       (0.130)       (0.128)       (0.131)       (0.133)                                                                             (0.133)       (0.133)   
Derecha (ref. izquierda)                             0.172         0.170         0.158         0.163         0.206         0.188                                                                               0.208         0.192    
                                                    (0.119)       (0.119)       (0.120)       (0.117)       (0.120)       (0.121)                                                                             (0.117)       (0.117)   
Sin posición (ref. izquierda)                        0.024         0.000         0.021        -0.040         0.024         0.014                                                                               0.018        -0.003    
                                                    (0.105)       (0.104)       (0.105)       (0.103)       (0.111)       (0.110)                                                                             (0.108)       (0.107)   
Decil 10 x meritocracia (H3)                                                     0.207 *                                   0.202 *                                   0.223 *                                                          
                                                                                (0.099)                                   (0.101)                                   (0.098)                                                           
No reporta x meritocracia (H3)                                                   0.015                                    -0.002                                     0.027                                                            
                                                                                (0.110)                                   (0.113)                                   (0.108)                                                           
Decil 10 x 2009                                                                                                                                                                                                              0.693 *  
                                                                                                                                                                                                                            (0.309)   
No reporta x 2009                                                                                                                                                                                                            0.739 *  
                                                                                                                                                                                                                            (0.322)   
Decil 10 x 2019                                                                                                                                                                                                              0.328    
                                                                                                                                                                                                                            (0.325)   
No reporta x 2019                                                                                                                                                                                                            0.497    
                                                                                                                                                                                                                            (0.306)   
Meritocracia x 2009                                                                                                                                                                                                         -0.437 ***
                                                                                                                                                                                                                            (0.093)   
Meritocracia x 2019                                                                                                                                                                                                         -0.553 ***
                                                                                                                                                                                                                            (0.106)   
Brecha salarial x 2009                                                                                                                                                                                                      -0.040    
                                                                                                                                                                                                                            (0.095)   
Brecha salarial x 2019                                                                                                                                                                                                      -0.290 ** 
                                                                                                                                                                                                                            (0.102)   
Decil 10 x transcurso del tiempo                                                                                                                                                                               0.163                  
                                                                                                                                                                                                              (0.163)                 
No reporta x transcurso del tiempo                                                                                                                                                                             0.143                  
                                                                                                                                                                                                              (0.149)                 
Meritocracia x transcurso del tiempo                                                                                                                                                                          -0.284 ***              
                                                                                                                                                                                                              (0.053)                 
Brecha salarial x transcurso del tiempo                                                                                                                                                                       -0.143 **               
                                                                                                                                                                                                              (0.051)                 
Umbral 1|2                                          -0.622        -0.597        -0.635        -0.594        -0.891 **     -1.012 **     -0.672 ***    -0.699 ***    -0.673 ***    -0.700 ***    -0.987 ***    -1.272 ***    -1.388 ***
                                                    (0.326)       (0.324)       (0.327)       (0.320)       (0.336)       (0.334)       (0.060)       (0.054)       (0.060)       (0.053)       (0.101)       (0.335)       (0.339)   
Umbral 2|3                                           0.398         0.421         0.387         0.432         0.130         0.022         0.345 ***     0.314 ***     0.346 ***     0.319 ***     0.028        -0.223        -0.334    
                                                    (0.329)       (0.327)       (0.330)       (0.322)       (0.339)       (0.336)       (0.060)       (0.052)       (0.060)       (0.051)       (0.101)       (0.337)       (0.339)   
Umbral 3|4                                           1.105 ***     1.127 ***     1.094 **      1.141 ***     0.840 *       0.739 *       1.049 ***     1.018 ***     1.052 ***     1.025 ***     0.735 ***     0.504         0.397    
                                                    (0.332)       (0.329)       (0.333)       (0.324)       (0.342)       (0.339)       (0.066)       (0.057)       (0.066)       (0.057)       (0.105)       (0.337)       (0.339)   
Umbral 4|5                                           2.197 ***     2.219 ***     2.187 ***     2.234 ***     1.945 ***     1.848 ***     2.139 ***     2.106 ***     2.142 ***     2.114 ***     1.835 ***     1.625 ***     1.521 ***
                                                    (0.328)       (0.325)       (0.329)       (0.321)       (0.338)       (0.335)       (0.084)       (0.077)       (0.083)       (0.078)       (0.123)       (0.334)       (0.335)   
--------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
N                                                 3033          3033          3033          3033          3033          3033          3033          3033          3033          3033          3033          3033          3033        
Wald Decil 10 (p)                                    0.053                                                                               0.003                                                                                        
Wald Decil 10 x meritocracia (p)                                                 0.038                                     0.047                                     0.023                                                            
Wald Decil 10 x transcurso del tiempo (p)                                                                                                                                                                      0.320                  
Wald Meritocracia x transcurso del tiempo (p)                                                                                                                                                                  0.000                  
Wald Brecha salarial x transcurso del tiempo (p)                                                                                                                                                               0.005                  
Wald Decil 10 x año (p)                                                                                                                                                                                                      0.062    
Wald Meritocracia x año (p)                                                                                                                                                                                                  0.000    
Wald Brecha salarial x año (p)                                                                                                                                                                                               0.005    
======================================================================================================================================================================================================================================
*** p < 0.001; ** p < 0.01; * p < 0.05
```

## Modelos por ola

Un modelo estimado por separado en cada ola. Los coeficientes no se comparan directamente entre olas (escala distinta en cada modelo).

```

====================================================================================
                                              1999         2009          2019       
------------------------------------------------------------------------------------
Ingreso: decil 10 (H1; ref. deciles 1 a 9)      0.143         0.546 **     0.137    
                                               (0.238)       (0.194)      (0.244)   
Ingreso: no reporta (H1; ref. deciles 1 a 9)   -0.355         0.283        0.014    
                                               (0.229)       (0.205)      (0.180)   
Percepción de meritocracia (H2)                 0.336 ***    -0.017       -0.154    
                                               (0.058)       (0.060)      (0.088)   
Brecha salarial, log (H4)                      -0.001        -0.081       -0.376 ***
                                               (0.061)       (0.058)      (0.080)   
Mujer (ref. hombre)                            -0.155        -0.034       -0.133    
                                               (0.134)       (0.105)      (0.146)   
Edad                                           -0.015        -0.009       -0.004    
                                               (0.022)       (0.017)      (0.022)   
Edad al cuadrado / 100                          0.020         0.015        0.005    
                                               (0.022)       (0.018)      (0.023)   
Educación superior completa                    -0.233         0.137        0.330    
                                               (0.200)       (0.162)      (0.179)   
Estatus subjetivo                              -0.011         0.083 *      0.000    
                                               (0.045)       (0.041)      (0.055)   
Centro (ref. izquierda)                         0.454         0.460 **    -0.379    
                                               (0.239)       (0.155)      (0.352)   
Derecha (ref. izquierda)                        0.300         0.012        0.182    
                                               (0.197)       (0.156)      (0.279)   
Sin posición (ref. izquierda)                   0.308        -0.154       -0.229    
                                               (0.159)       (0.157)      (0.245)   
Umbral 1|2                                     -1.173 *      -0.210       -0.992    
                                               (0.547)       (0.466)      (0.686)   
Umbral 2|3                                     -0.337         0.886        0.230    
                                               (0.546)       (0.467)      (0.692)   
Umbral 3|4                                      0.127         1.675 ***    1.173    
                                               (0.547)       (0.473)      (0.690)   
Umbral 4|5                                      0.861         3.119 ***    2.637 ***
                                               (0.545)       (0.484)      (0.638)   
------------------------------------------------------------------------------------
N                                             837          1237          959        
Wald Decil 10 (p)                               0.548         0.005        0.574    
====================================================================================
*** p < 0.001; ** p < 0.01; * p < 0.05
```

## Prueba de linealidad del cambio entre olas

En m7: H0 b(X x 2019) - 2 b(X x 2009) = 0 (cambio lineal, lo que supone m8). desvio: estimación del contraste (log-odds). Rechazar H0: el cambio no es lineal.

```
                  Predictor desvio gl          p
          Ingreso: decil 10 -1,058  1 0.02190529
 Percepción de meritocracia  0,322  1 0.03876490
            Brecha salarial -0,210  1 0.16833364
```

## Diferencias en P(algo o muy justo) según ingreso, por año (modelo 8)

Modelo 8 (año continuo). Diferencia respecto de deciles 1 a 9, en puntos porcentuales, con IC 95 % (1.000 simulaciones). Resto de covariables en media o moda.

```
 anio  categoria dif_pp li_pp ls_pp
 1999   Decil 10    2.5  -7.8  13.5
 1999 No reporta   -3.7 -12.3   5.7
 2009   Decil 10    4.5   0.1   9.3
 2009 No reporta   -0.4  -3.8   3.5
 2019   Decil 10    8.1   1.6  15.4
 2019 No reporta    2.0  -2.7   7.3
```

## Diferencias en P(algo o muy justo) según ingreso, por año (modelo 7)

Modelo 7 (año categórico). Diferencia respecto de deciles 1 a 9, en puntos porcentuales, con IC 95 % (1.000 simulaciones). Resto de covariables en media o moda.

```
 anio  categoria dif_pp li_pp ls_pp
 1999   Decil 10   -2.2 -13.5  10.3
 1999 No reporta  -10.4 -20.1  -0.1
 2009   Decil 10   10.5   4.2  17.5
 2009 No reporta    4.1  -1.7  11.1
 2019   Decil 10    4.2  -2.4  12.7
 2019 No reporta    0.3  -5.1   5.4
```

## Interacción ingreso x meritocracia: P(algo o muy justo) en el mínimo y el máximo de meritocracia

Modelo 6. Promedio ponderado de las tres olas. Resto de covariables en media o moda. IC 95 % (1.000 simulaciones).

```
       ingreso meritocracia prob_pct li_pct ls_pct
 Deciles 1 a 9            1     20.1   16.1   24.6
 Deciles 1 a 9            5     25.0   21.1   29.4
      Decil 10            1     16.4   10.1   26.0
      Decil 10            5     36.5   29.0   46.1
    No reporta            1     20.0   12.3   31.0
    No reporta            5     24.6   18.2   32.4
```

## Probabilidades predichas en el mínimo y el máximo de la brecha salarial (modelo 8)

Brecha en log. Años: modelo 8. Total: promedio ponderado de las olas con m6 (4.5). Resto de covariables en media o moda. IC 95 % (1.000 simulaciones).

```
  anio brecha           categoria prob_pct li_pct ls_pct
  1999  -0.29         Muy injusto     24.0   15.2   35.5
  1999  -0.29        Algo injusto     23.4   18.4   26.4
  1999  -0.29 Ni justo ni injusto     17.7   15.0   19.5
  1999  -0.29          Algo justo     20.0   14.3   25.4
  1999  -0.29           Muy justo     14.9    9.2   23.9
  1999   7.13         Muy injusto     23.8   16.4   33.5
  1999   7.13        Algo injusto     23.3   18.8   26.5
  1999   7.13 Ni justo ni injusto     17.7   15.1   19.6
  1999   7.13          Algo justo     20.1   15.0   24.5
  1999   7.13           Muy justo     15.0    9.7   22.3
  2009  -0.29         Muy injusto     30.0   23.4   37.8
  2009  -0.29        Algo injusto     25.0   22.5   27.1
  2009  -0.29 Ni justo ni injusto     16.7   14.2   19.0
  2009  -0.29          Algo justo     16.9   13.3   20.8
  2009  -0.29           Muy justo     11.4    8.3   15.3
  2009   7.13         Muy injusto     55.1   46.6   64.2
  2009   7.13        Algo injusto     22.7   19.2   25.5
  2009   7.13 Ni justo ni injusto     10.1    7.5   12.7
  2009   7.13          Algo justo      7.8    5.6   10.3
  2009   7.13           Muy justo      4.3    2.9    6.1
  2019  -0.29         Muy injusto     18.1   13.1   25.1
  2019  -0.29        Algo injusto     20.6   16.6   24.3
  2019  -0.29 Ni justo ni injusto     17.9   15.6   19.7
  2019  -0.29          Algo justo     23.4   18.8   27.4
  2019  -0.29           Muy justo     19.9   14.2   26.9
  2019   7.13         Muy injusto     64.7   50.5   76.5
  2019   7.13        Algo injusto     19.2   13.7   24.2
  2019   7.13 Ni justo ni injusto      7.6    4.7   11.4
  2019   7.13          Algo justo      5.5    3.2    9.3
  2019   7.13           Muy justo      2.9    1.6    5.3
 Total  -0.29         Muy injusto     25.0   19.7   31.3
 Total  -0.29        Algo injusto     23.0   20.3   25.4
 Total  -0.29 Ni justo ni injusto     17.1   15.1   18.9
 Total  -0.29          Algo justo     19.7   16.2   23.1
 Total  -0.29           Muy justo     15.2   11.5   19.5
 Total   7.13         Muy injusto     51.5   42.6   60.5
 Total   7.13        Algo injusto     23.1   20.1   25.7
 Total   7.13 Ni justo ni injusto     11.0    8.6   13.6
 Total   7.13          Algo justo      9.1    6.8   12.1
 Total   7.13           Muy justo      5.3    3.6    7.6
```

## Probabilidades predichas en el mínimo y el máximo de la brecha salarial (modelo 7)

Brecha en log. Años: modelo 7. IC 95 % (1.000 simulaciones).

```
 anio brecha           categoria prob_pct li_pct ls_pct
 1999  -0.29         Muy injusto     20.2   12.0   32.2
 1999  -0.29        Algo injusto     21.9   15.9   26.1
 1999  -0.29 Ni justo ni injusto     18.1   15.2   19.7
 1999  -0.29          Algo justo     22.2   15.6   27.2
 1999  -0.29           Muy justo     17.7   10.1   29.0
 1999   7.13         Muy injusto     24.4   15.1   36.6
 1999   7.13        Algo injusto     23.7   18.6   26.7
 1999   7.13 Ni justo ni injusto     17.7   14.5   19.6
 1999   7.13          Algo justo     19.7   13.6   25.1
 1999   7.13           Muy justo     14.4    8.6   23.7
 2009  -0.29         Muy injusto     36.8   26.4   47.8
 2009  -0.29        Algo injusto     25.8   23.2   27.4
 2009  -0.29 Ni justo ni injusto     15.1   11.7   18.0
 2009  -0.29          Algo justo     13.8    9.8   18.7
 2009  -0.29           Muy justo      8.6    5.5   13.2
 2009   7.13         Muy injusto     50.1   38.4   61.2
 2009   7.13        Algo injusto     24.1   20.2   26.7
 2009   7.13 Ni justo ni injusto     11.4    8.4   14.7
 2009   7.13          Algo justo      9.2    6.2   13.2
 2009   7.13           Muy justo      5.2    3.2    8.2
 2019  -0.29         Muy injusto     15.9   10.4   22.7
 2019  -0.29        Algo injusto     19.3   14.4   23.3
 2019  -0.29 Ni justo ni injusto     17.8   15.4   19.6
 2019  -0.29          Algo justo     24.6   20.3   28.7
 2019  -0.29           Muy justo     22.4   16.0   31.5
 2019   7.13         Muy injusto     67.6   53.3   79.7
 2019   7.13        Algo injusto     18.1   12.0   23.7
 2019   7.13 Ni justo ni injusto      6.9    3.9   10.6
 2019   7.13          Algo justo      4.9    2.7    8.4
 2019   7.13           Muy justo      2.5    1.3    4.7
```

## Probabilidades predichas en el mínimo y el máximo de la percepción de meritocracia (modelo 8)

Escala de 1 a 5. Años: modelo 8. Total: promedio ponderado de las olas con m6 (4.5). Resto de covariables en media o moda. IC 95 % (1.000 simulaciones).

```
  anio meritocracia           categoria prob_pct li_pct ls_pct
  1999            1         Muy injusto     44.7   36.3   53.0
  1999            1        Algo injusto     25.1   22.5   27.2
  1999            1 Ni justo ni injusto     12.9   10.5   15.6
  1999            1          Algo justo     10.9    8.3   14.0
  1999            1           Muy justo      6.4    4.4    9.3
  1999            5         Muy injusto     15.2   10.9   20.6
  1999            5        Algo injusto     18.6   15.1   22.5
  1999            5 Ni justo ni injusto     17.6   15.3   19.5
  1999            5          Algo justo     25.0   21.1   28.0
  1999            5           Muy justo     23.5   17.2   31.9
  2009            1         Muy injusto     47.7   40.4   55.6
  2009            1        Algo injusto     24.5   21.8   26.8
  2009            1 Ni justo ni injusto     12.1    9.8   14.5
  2009            1          Algo justo     10.0    7.6   12.7
  2009            1           Muy justo      5.7    4.1    7.8
  2009            5         Muy injusto     38.7   33.1   44.6
  2009            5        Algo injusto     25.6   23.4   27.6
  2009            5 Ni justo ni injusto     14.6   12.5   16.6
  2009            5          Algo justo     13.1   10.8   15.7
  2009            5           Muy justo      8.1    6.3   10.5
  2019            1         Muy injusto     28.2   20.2   38.0
  2019            1        Algo injusto     24.7   21.6   27.0
  2019            1 Ni justo ni injusto     17.0   14.2   19.1
  2019            1          Algo justo     17.8   13.1   22.7
  2019            1           Muy justo     12.3    8.4   17.9
  2019            5         Muy injusto     45.8   39.6   52.6
  2019            5        Algo injusto     24.9   22.4   27.0
  2019            5 Ni justo ni injusto     12.6   10.5   14.8
  2019            5          Algo justo     10.6    8.2   12.9
  2019            5           Muy justo      6.1    4.6    8.1
 Total            1         Muy injusto     41.4   34.9   48.0
 Total            1        Algo injusto     24.8   22.5   26.7
 Total            1 Ni justo ni injusto     13.7   11.4   15.9
 Total            1          Algo justo     12.4   10.1   15.2
 Total            1           Muy justo      7.7    5.9   10.2
 Total            5         Muy injusto     34.9   30.0   39.9
 Total            5        Algo injusto     24.8   22.7   26.7
 Total            5 Ni justo ni injusto     15.3   13.4   17.1
 Total            5          Algo justo     15.0   12.9   17.5
 Total            5           Muy justo     10.0    7.9   12.9
```

## Probabilidades predichas en el mínimo y el máximo de la percepción de meritocracia (modelo 7)

Escala de 1 a 5. Años: modelo 7. IC 95 % (1.000 simulaciones).

```
 anio meritocracia           categoria prob_pct li_pct ls_pct
 1999            1         Muy injusto     45.6   36.3   53.6
 1999            1        Algo injusto     25.0   22.6   27.2
 1999            1 Ni justo ni injusto     12.7   10.3   15.4
 1999            1          Algo justo     10.6    8.0   13.9
 1999            1           Muy justo      6.1    4.1    9.2
 1999            5         Muy injusto     13.1    9.0   18.2
 1999            5        Algo injusto     17.1   13.2   20.9
 1999            5 Ni justo ni injusto     17.1   14.6   19.3
 1999            5          Algo justo     26.1   22.5   29.4
 1999            5           Muy justo     26.6   19.3   35.4
 2009            1         Muy injusto     42.8   33.5   51.8
 2009            1        Algo injusto     25.4   22.9   27.5
 2009            1 Ni justo ni injusto     13.5   10.7   16.3
 2009            1          Algo justo     11.5    8.6   15.3
 2009            1           Muy justo      6.8    4.6   10.1
 2009            5         Muy injusto     43.6   37.1   50.2
 2009            5        Algo injusto     25.3   23.2   27.3
 2009            5 Ni justo ni injusto     13.2   11.1   15.5
 2009            5          Algo justo     11.3    9.0   13.9
 2009            5           Muy justo      6.6    5.0    8.7
 2019            1         Muy injusto     31.4   21.7   43.1
 2019            1        Algo injusto     25.4   21.9   27.4
 2019            1 Ni justo ni injusto     16.4   13.3   19.1
 2019            1          Algo justo     16.2   11.1   22.0
 2019            1           Muy justo     10.6    6.8   16.5
 2019            5         Muy injusto     42.9   35.9   49.9
 2019            5        Algo injusto     25.4   23.2   27.4
 2019            5 Ni justo ni injusto     13.4   11.2   15.7
 2019            5          Algo justo     11.5    9.0   14.4
 2019            5           Muy justo      6.8    5.0    9.2
```

