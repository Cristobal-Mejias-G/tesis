# Resultados de los modelos

Generado por procesamiento/02_analisis.R el 2026-12-15.

- Variable dependiente: justicia de mercado en salud, cinco categorías (muy injusto a muy justo).
- Modelo: regresión logística ordinal con diseño muestral complejo (svyolr, odds proporcionales).
- Coeficientes en log-odds; positivo = respuestas más cercanas a "muy justo". OR = exp(b).
- Errores estándar entre paréntesis; prueba z. *** p < 0,001; ** p < 0,01; * p < 0,05.
- Referencias: deciles 1 a 9, sin educación superior completa, izquierda, hombre, 1999.
- Meritocracia y brecha (_c) centradas en su media ponderada de la muestra analítica.
- "Wald X (p)": valor p de la prueba de Wald de X. En el ingreso se prueban solo los coeficientes
  del decil 10 (no reporta está para no perder casos y no tiene hipótesis propia).
- m1 a m7: una hipótesis por modelo (H1a ingreso, H1b educación, H2a meritocracia,
  H2b ingreso x meritocracia, H3 posición política, H4 brecha, H5 año). m8: todas, con H2b.
- m9 (texto): m8 con interacciones x década (ola_decada = 0, 1, 2); el efecto principal es el de
  1999 y cada interacción, el cambio del efecto por década (supone un cambio lineal).
- m_anio (anexo): interacciones x año; el efecto principal es el de 1999 y cada interacción,
  la diferencia respecto de 1999.

## Especificación de cada modelo

Términos de cada modelo de la tabla siguiente (los controles se resumen en la última columna).

```
 modelo
     m1
     m2
     m3
     m4
     m5
     m6
     m7
     m8
   m1_b
   m2_b
   m3_b
   m4_b
   m5_b
   m6_b
   m7_b
     m9
 m_anio
                                                                                                                                                                                                                                                                                                      terminos
                                                                                                                                                                                                                                                                                                     decil_cat
                                                                                                                                                                                                                                                                                                     educacion
                                                                                                                                                                                                                                                                                     percepcion_meritocracia_c
                                                                                                                                                                                                                                   decil_cat + percepcion_meritocracia_c + decil_cat:percepcion_meritocracia_c
                                                                                                                                                                                                                                                                                           posicion_politica_f
                                                                                                                                                                                                                                                                                             brecha_salarial_c
                                                                                                                                                                                                                                                                                                       ola_cat
                                                                                                                                                                   decil_cat + educacion + percepcion_meritocracia_c + posicion_politica_f + brecha_salarial_c + ola_cat + decil_cat:percepcion_meritocracia_c
                                                                                                                                                                                                                                                                                                     decil_cat
                                                                                                                                                                                                                                                                                                     educacion
                                                                                                                                                                                                                                                                                     percepcion_meritocracia_c
                                                                                                                                                                                                                                   decil_cat + percepcion_meritocracia_c + decil_cat:percepcion_meritocracia_c
                                                                                                                                                                                                                                                                                           posicion_politica_f
                                                                                                                                                                                                                                                                                             brecha_salarial_c
                                                                                                                                                                                                                                                                                                       ola_cat
 decil_cat + educacion + percepcion_meritocracia_c + posicion_politica_f + brecha_salarial_c + ola_cat + ola_decada + decil_cat:percepcion_meritocracia_c + decil_cat:ola_decada + educacion:ola_decada + percepcion_meritocracia_c:ola_decada + posicion_politica_f:ola_decada + brecha_salarial_c:ola_decada
                             decil_cat + educacion + percepcion_meritocracia_c + posicion_politica_f + brecha_salarial_c + ola_cat + decil_cat:percepcion_meritocracia_c + decil_cat:ola_cat + educacion:ola_cat + percepcion_meritocracia_c:ola_cat + posicion_politica_f:ola_cat + brecha_salarial_c:ola_cat
 controles
        Sí
        Sí
        Sí
        Sí
        Sí
        Sí
        Sí
        Sí
        No
        No
        No
        No
        No
        No
        No
        Sí
        Sí
```

## Modelos principales

Muestra principal; todos los modelos usan los mismos casos.

```

================================================================================================================================================================================================================================================================================================
                                                    m1            m2            m3            m4            m5            m6            m7            m8            m1_b          m2_b          m3_b          m4_b          m5_b          m6_b          m7_b          m9            m_anio      
------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
Ingreso: decil 10 (H1a; ref. deciles 1 a 9)            0.281 *                                   0.259 *                                                 0.241         0.352 **                                  0.327 **                                                0.429         0.304    
                                                      (0.123)                                   (0.124)                                                 (0.132)       (0.120)                                   (0.120)                                                 (0.250)       (0.297)   
Ingreso: no reporta (H1a; ref. deciles 1 a 9)         -0.064                                    -0.068                                                  -0.030        -0.033                                    -0.041                                                  -0.155        -0.452    
                                                      (0.104)                                   (0.106)                                                 (0.113)       (0.104)                                   (0.106)                                                 (0.223)       (0.256)   
Educación superior completa (H1b)                                    0.141                                                                               0.136                       0.178 *                                                                            -0.205        -0.345    
                                                                    (0.093)                                                                             (0.100)                     (0.090)                                                                             (0.192)       (0.235)   
Percepción de meritocracia (H2a)                                                   0.022        -0.000                                                   0.086                                     0.029         0.004                                                   0.351 ***     0.416 ***
                                                                                  (0.036)       (0.041)                                                 (0.045)                                   (0.036)       (0.041)                                                 (0.068)       (0.079)   
Centro (H3; ref. izquierda)                                                                                    0.232                                     0.295 *                                                               0.234                                     0.751 **      0.573    
                                                                                                              (0.128)                                   (0.133)                                                               (0.128)                                   (0.250)       (0.301)   
Derecha (H3; ref. izquierda)                                                                                   0.172                                     0.182                                                                 0.180                                     0.305         0.388    
                                                                                                              (0.119)                                   (0.120)                                                               (0.119)                                   (0.206)       (0.246)   
Sin posición (H3; ref. izquierda)                                                                             -0.005                                     0.008                                                                -0.016                                     0.246         0.324    
                                                                                                              (0.102)                                   (0.109)                                                               (0.102)                                   (0.170)       (0.194)   
Brecha salarial, log (H4)                                                                                                   -0.130 ***                  -0.157 ***                                                                          -0.121 ***                   0.015        -0.007    
                                                                                                                            (0.036)                     (0.038)                                                                             (0.036)                     (0.066)       (0.076)   
2009 (H5; ref. 1999)                                                                                                                      -0.438 ***    -0.589 ***                                                                                        -0.432 ***    -0.655 ***    -0.728 ***
                                                                                                                                          (0.118)       (0.126)                                                                                           (0.119)       (0.170)       (0.217)   
2019 (H5; ref. 1999)                                                                                                                      -0.286 *      -0.466 **                                                                                         -0.250 *      -0.359        -0.459    
                                                                                                                                          (0.125)       (0.144)                                                                                           (0.124)       (0.283)       (0.291)   
Mujer (ref. hombre)                                   -0.081        -0.092        -0.090        -0.078        -0.095        -0.108        -0.090        -0.092                                                                                                          -0.085        -0.083    
                                                      (0.073)       (0.073)       (0.073)       (0.073)       (0.073)       (0.073)       (0.073)       (0.074)                                                                                                         (0.072)       (0.073)   
Edad                                                  -0.003        -0.005        -0.002        -0.004        -0.003        -0.001        -0.002        -0.006                                                                                                          -0.007        -0.006    
                                                      (0.012)       (0.011)       (0.012)       (0.012)       (0.012)       (0.011)       (0.012)       (0.012)                                                                                                         (0.011)       (0.011)   
Edad al cuadrado / 100                                 0.007         0.009         0.006         0.008         0.007         0.005         0.007         0.011                                                                                                           0.011         0.011    
                                                      (0.012)       (0.012)       (0.012)       (0.012)       (0.012)       (0.012)       (0.012)       (0.012)                                                                                                         (0.012)       (0.012)   
Estatus subjetivo                                      0.039         0.040         0.051 *       0.037         0.046         0.056 *       0.050 *       0.024                                                                                                           0.027         0.030    
                                                      (0.026)       (0.026)       (0.025)       (0.026)       (0.025)       (0.025)       (0.025)       (0.026)                                                                                                         (0.026)       (0.026)   
Decil 10 x meritocracia (H2b)                                                                    0.200 *                                                 0.182                                                   0.202 *                                                 0.225 *       0.158    
                                                                                                (0.097)                                                 (0.099)                                                 (0.096)                                                 (0.103)       (0.099)   
No reporta x meritocracia (H2b)                                                                  0.016                                                  -0.010                                                   0.018                                                   0.103         0.021    
                                                                                                (0.104)                                                 (0.109)                                                 (0.105)                                                 (0.115)       (0.116)   
Decil 10 x 2009                                                                                                                                                                                                                                                                        0.168    
                                                                                                                                                                                                                                                                                      (0.352)   
No reporta x 2009                                                                                                                                                                                                                                                                      0.680 *  
                                                                                                                                                                                                                                                                                      (0.328)   
Decil 10 x 2019                                                                                                                                                                                                                                                                       -0.280    
                                                                                                                                                                                                                                                                                      (0.382)   
No reporta x 2019                                                                                                                                                                                                                                                                      0.447    
                                                                                                                                                                                                                                                                                      (0.309)   
Educación superior x 2009                                                                                                                                                                                                                                                              0.537    
                                                                                                                                                                                                                                                                                      (0.275)   
Educación superior x 2019                                                                                                                                                                                                                                                              0.626 *  
                                                                                                                                                                                                                                                                                      (0.277)   
Meritocracia x 2009                                                                                                                                                                                                                                                                   -0.443 ***
                                                                                                                                                                                                                                                                                      (0.094)   
Meritocracia x 2019                                                                                                                                                                                                                                                                   -0.538 ***
                                                                                                                                                                                                                                                                                      (0.108)   
Centro x 2009                                                                                                                                                                                                                                                                         -0.143    
                                                                                                                                                                                                                                                                                      (0.337)   
Derecha x 2009                                                                                                                                                                                                                                                                        -0.369    
                                                                                                                                                                                                                                                                                      (0.288)   
Sin posición x 2009                                                                                                                                                                                                                                                                   -0.461    
                                                                                                                                                                                                                                                                                      (0.242)   
Centro x 2019                                                                                                                                                                                                                                                                         -0.906 *  
                                                                                                                                                                                                                                                                                      (0.434)   
Derecha x 2019                                                                                                                                                                                                                                                                        -0.270    
                                                                                                                                                                                                                                                                                      (0.346)   
Sin posición x 2019                                                                                                                                                                                                                                                                   -0.510    
                                                                                                                                                                                                                                                                                      (0.288)   
Brecha salarial x 2009                                                                                                                                                                                                                                                                -0.083    
                                                                                                                                                                                                                                                                                      (0.094)   
Brecha salarial x 2019                                                                                                                                                                                                                                                                -0.312 ** 
                                                                                                                                                                                                                                                                                      (0.102)   
Decil 10 x transcurso del tiempo                                                                                                                                                                                                                                        -0.150                  
                                                                                                                                                                                                                                                                        (0.186)                 
No reporta x transcurso del tiempo                                                                                                                                                                                                                                       0.096                  
                                                                                                                                                                                                                                                                        (0.149)                 
Educación superior x transcurso del tiempo                                                                                                                                                                                                                               0.281 *                
                                                                                                                                                                                                                                                                        (0.133)                 
Meritocracia x transcurso del tiempo                                                                                                                                                                                                                                    -0.285 ***              
                                                                                                                                                                                                                                                                        (0.054)                 
Centro x transcurso del tiempo                                                                                                                                                                                                                                          -0.457 *                
                                                                                                                                                                                                                                                                        (0.219)                 
Derecha x transcurso del tiempo                                                                                                                                                                                                                                         -0.144                  
                                                                                                                                                                                                                                                                        (0.172)                 
Sin posición x transcurso del tiempo                                                                                                                                                                                                                                    -0.240                  
                                                                                                                                                                                                                                                                        (0.144)                 
Brecha salarial x transcurso del tiempo                                                                                                                                                                                                                                 -0.151 **               
                                                                                                                                                                                                                                                                        (0.051)                 
Umbral 1|2                                            -0.545        -0.550        -0.484        -0.569        -0.467        -0.438        -0.745 *      -0.940 **     -0.668 ***    -0.656 ***    -0.693 ***    -0.670 ***    -0.643 ***    -0.695 ***    -0.960 ***    -1.050 **     -1.117 ** 
                                                      (0.312)       (0.308)       (0.310)       (0.313)       (0.319)       (0.307)       (0.322)       (0.328)       (0.059)       (0.057)       (0.053)       (0.059)       (0.090)       (0.052)       (0.101)       (0.330)       (0.345)   
Umbral 2|3                                             0.474         0.467         0.533         0.452         0.551         0.585         0.272         0.094         0.348 ***     0.359 ***     0.321 ***     0.349 ***     0.372 ***     0.324 ***     0.055         0.002        -0.058    
                                                      (0.314)       (0.311)       (0.313)       (0.315)       (0.323)       (0.309)       (0.325)       (0.331)       (0.059)       (0.057)       (0.051)       (0.059)       (0.092)       (0.051)       (0.101)       (0.332)       (0.347)   
Umbral 3|4                                             1.174 ***     1.167 ***     1.232 ***     1.153 ***     1.251 ***     1.287 ***     0.975 **      0.804 *       1.047 ***     1.058 ***     1.019 ***     1.049 ***     1.071 ***     1.024 ***     0.756 ***     0.727 *       0.671    
                                                      (0.317)       (0.314)       (0.316)       (0.318)       (0.326)       (0.311)       (0.328)       (0.333)       (0.065)       (0.063)       (0.057)       (0.065)       (0.095)       (0.056)       (0.105)       (0.333)       (0.347)   
Umbral 4|5                                             2.246 ***     2.239 ***     2.303 ***     2.225 ***     2.324 ***     2.359 ***     2.058 ***     1.893 ***     2.119 ***     2.128 ***     2.089 ***     2.120 ***     2.143 ***     2.095 ***     1.837 ***     1.834 ***     1.780 ***
                                                      (0.316)       (0.312)       (0.314)       (0.316)       (0.322)       (0.310)       (0.327)       (0.330)       (0.083)       (0.082)       (0.076)       (0.083)       (0.100)       (0.077)       (0.124)       (0.333)       (0.345)   
------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
N                                                   3154          3154          3154          3154          3154          3154          3154          3154          3154          3154          3154          3154          3154          3154          3154          3154          3154        
Wald Decil 10 (p)                                      0.023                                                                                                           0.004                                                                                                                    
Wald Decil 10 x meritocracia (p)                                                                 0.039                                                   0.068                                                   0.036                                                   0.029         0.112    
Wald Posición política (p)                                                                                     0.095                                     0.049                                                                 0.067                                                            
Wald Decil 10 x transcurso del tiempo (p)                                                                                                                                                                                                                                0.419                  
Wald Educación x transcurso del tiempo (p)                                                                                                                                                                                                                               0.035                  
Wald Meritocracia x transcurso del tiempo (p)                                                                                                                                                                                                                            0.000                  
Wald Posición política x transcurso del tiempo (p)                                                                                                                                                                                                                       0.169                  
Wald Brecha salarial x transcurso del tiempo (p)                                                                                                                                                                                                                         0.003                  
Wald Decil 10 x año (p)                                                                                                                                                                                                                                                                0.264    
Wald Educación x año (p)                                                                                                                                                                                                                                                               0.071    
Wald Meritocracia x año (p)                                                                                                                                                                                                                                                            0.000    
Wald Posición política x año (p)                                                                                                                                                                                                                                                       0.075    
Wald Brecha salarial x año (p)                                                                                                                                                                                                                                                         0.004    
================================================================================================================================================================================================================================================================================================
*** p < 0.001; ** p < 0.01; * p < 0.05
```

## Modelos por ola con decil 10 x meritocracia (H2b dentro de cada ola)

Un modelo estimado por separado en cada ola, con la interacción de H2b. Los coeficientes no se comparan directamente entre olas (escala distinta en cada modelo).

```

=====================================================================================
                                               1999         2009          2019       
-------------------------------------------------------------------------------------
Ingreso: decil 10 (H1a; ref. deciles 1 a 9)      0.467         0.520 **     0.092    
                                                (0.255)       (0.184)      (0.277)   
Ingreso: no reporta (H1a; ref. deciles 1 a 9)   -0.170         0.343       -0.032    
                                                (0.230)       (0.205)      (0.193)   
Educación superior completa (H1b)               -0.269         0.175        0.335    
                                                (0.197)       (0.162)      (0.182)   
Percepción de meritocracia (H2a)                 0.277 ***     0.013       -0.157    
                                                (0.068)       (0.066)      (0.117)   
Centro (H3; ref. izquierda)                      0.449         0.455 **    -0.413    
                                                (0.238)       (0.155)      (0.359)   
Derecha (H3; ref. izquierda)                     0.291         0.021        0.155    
                                                (0.195)       (0.159)      (0.283)   
Sin posición (H3; ref. izquierda)                0.257        -0.130       -0.229    
                                                (0.156)       (0.153)      (0.248)   
Brecha salarial, log (H4)                       -0.003        -0.080       -0.359 ***
                                                (0.061)       (0.056)      (0.080)   
Mujer (ref. hombre)                             -0.107        -0.068       -0.101    
                                                (0.137)       (0.104)      (0.146)   
Edad                                            -0.010        -0.005       -0.004    
                                                (0.021)       (0.017)      (0.022)   
Edad al cuadrado / 100                           0.016         0.012        0.006    
                                                (0.022)       (0.018)      (0.022)   
Estatus subjetivo                               -0.010         0.085 *      0.001    
                                                (0.044)       (0.040)      (0.054)   
Decil 10 x meritocracia (H2b)                    0.362 **     -0.081        0.070    
                                                (0.139)       (0.167)      (0.228)   
No reporta x meritocracia (H2b)                  0.286        -0.294        0.093    
                                                (0.220)       (0.218)      (0.200)   
Umbral 1|2                                      -0.952        -0.130       -0.989    
                                                (0.553)       (0.454)      (0.699)   
Umbral 2|3                                      -0.124         0.964 *      0.243    
                                                (0.552)       (0.455)      (0.704)   
Umbral 3|4                                       0.334         1.739 ***    1.189    
                                                (0.554)       (0.460)      (0.703)   
Umbral 4|5                                       1.050         3.141 ***    2.659 ***
                                                (0.553)       (0.470)      (0.651)   
-------------------------------------------------------------------------------------
N                                              875          1281          998        
Wald Decil 10 x meritocracia (p)                 0.010         0.628        0.758    
=====================================================================================
*** p < 0.001; ** p < 0.01; * p < 0.05
```

## Prueba de linealidad del cambio entre olas

En m_anio: H0 b(X x 2019) - 2 b(X x 2009) = 0 (cambio lineal, lo que supone m9). desvio: estimación del contraste (log-odds). Rechazar H0: el cambio no es lineal.

```
                  Predictor               desvio gl          p
          Ingreso: decil 10               -0,616  1 0.22090249
         Educación superior               -0,447  1 0.26400954
 Percepción de meritocracia                0,348  1 0.02671894
          Posición política -0,621; 0,468; 0,412  3 0.12520741
            Brecha salarial               -0,146  1 0.32418895
```

## Interacción ingreso x meritocracia: P(algo o muy justo) en el mínimo y el máximo de meritocracia

Modelo 8. Promedio ponderado de las tres olas. Resto de covariables en media o moda. IC 95 % (1.000 simulaciones).

```
       ingreso meritocracia prob_pct li_pct ls_pct
 Deciles 1 a 9            1     19.8   15.9   24.6
 Deciles 1 a 9            5     25.7   21.6   30.3
      Decil 10            1     16.6   10.1   25.9
      Decil 10            5     36.4   28.6   45.0
    No reporta            1     19.7   12.2   30.5
    No reporta            5     24.9   18.5   32.1
```

## Probabilidades predichas en los percentiles 10 y 90 de la brecha salarial (modelo 9)

Percentiles 10 y 90 ponderados de la brecha (log); veces = razón presidente / obrero. Resto de covariables en media o moda. IC 95 % (1.000 simulaciones).

```
 anio brecha veces           categoria prob_pct li_pct ls_pct
 1999   2.08   8.0         Muy injusto     22.5   16.8   29.2
 1999   2.08   8.0        Algo injusto     22.9   19.6   25.7
 1999   2.08   8.0 Ni justo ni injusto     17.8   15.7   19.7
 1999   2.08   8.0          Algo justo     20.6   16.9   24.5
 1999   2.08   8.0           Muy justo     16.1   11.7   22.1
 1999   4.72 112.5         Muy injusto     21.9   16.9   27.5
 1999   4.72 112.5        Algo injusto     22.6   19.3   25.3
 1999   4.72 112.5 Ni justo ni injusto     17.8   15.8   19.7
 1999   4.72 112.5          Algo justo     21.0   17.4   24.6
 1999   4.72 112.5           Muy justo     16.7   12.7   21.8
 2009   2.08   8.0         Muy injusto     36.7   31.4   42.6
 2009   2.08   8.0        Algo injusto     25.7   23.5   27.5
 2009   2.08   8.0 Ni justo ni injusto     15.0   13.0   17.1
 2009   2.08   8.0          Algo justo     13.8   11.4   16.6
 2009   2.08   8.0           Muy justo      8.8    6.9   11.2
 2009   4.72 112.5         Muy injusto     45.5   39.2   51.5
 2009   4.72 112.5        Algo injusto     25.0   22.6   27.0
 2009   4.72 112.5 Ni justo ni injusto     12.7   10.8   14.7
 2009   4.72 112.5          Algo justo     10.6    8.7   12.9
 2009   4.72 112.5           Muy justo      6.3    4.9    8.1
 2019   2.08   8.0         Muy injusto     30.9   26.0   36.0
 2019   2.08   8.0        Algo injusto     25.2   23.0   27.2
 2019   2.08   8.0 Ni justo ni injusto     16.4   14.5   18.5
 2019   2.08   8.0          Algo justo     16.3   13.7   19.4
 2019   2.08   8.0           Muy justo     11.1    8.9   13.8
 2019   4.72 112.5         Muy injusto     48.9   40.5   56.6
 2019   4.72 112.5        Algo injusto     24.3   21.5   26.7
 2019   4.72 112.5 Ni justo ni injusto     11.7    9.4   14.4
 2019   4.72 112.5          Algo justo      9.5    7.3   12.4
 2019   4.72 112.5           Muy justo      5.5    4.0    7.7
```

## Anexo: nivel por ola en la base completa, la muestra analítica y los excluidos

Porcentajes ponderados. n sin ponderar.

```
  Ola           Muestra    n injusto neutro justo
 1999     Base completa 1439    52.2   11.2  36.6
 1999 Muestra analítica  875    53.3   10.5  36.2
 1999         Excluidos  564    50.2   12.5  37.3
 2009     Base completa 1464    62.3   15.7  22.1
 2009 Muestra analítica 1281    61.7   15.7  22.6
 2009         Excluidos  183    66.9   14.9  18.1
 2019     Base completa 1341    55.8   22.2  22.0
 2019 Muestra analítica  998    57.2   19.6  23.1
 2019         Excluidos  343    50.4   31.8  17.8
```

