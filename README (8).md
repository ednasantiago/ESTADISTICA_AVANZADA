# ¿Qué paga el mercado además del tamaño de una casa?

Proyecto final de **Estadística Avanzada**.

- **Integrantes:** Mexica Contreras Yaretzi · Santiago Trejo Edna Jania
- **Profesor:** Alejandro López Gómez
- **Datos:** Ames Housing (De Cock, 2011): 2,930 ventas de casas en Ames, Iowa, entre 2006 y 2010.

**Pregunta:** una vez que sabemos el tamaño de una casa, ¿qué más paga el mercado y cuánto?

El proyecto aplica PCA, regresión simple y múltiple por bloques, polinomios y splines, mínimos cuadrados con pesos, selección de variables (mejor subconjunto, R² ajustado, Cp, BIC), validación cruzada, ridge, LASSO, regresión logística y regresión de Poisson.

## Contenido

```
Proyecto_Ames/
├── README.md
├── documento/
│   ├── Proyecto_Estadistica.docx    documento final
│   └── Proyecto_Estadistica.pdf     el mismo documento en PDF
├── notebook/
│   └── Proyecto_Estadistica.ipynb   cuaderno ejecutado, con todas las tablas y gráficas
└── codigo/
    └── proyecto_ames.R              el mismo código del cuaderno como script de R
```

## Requisitos

- R 4.x (el cuaderno se ejecutó con R 4.6.2).
- Paquetes de CRAN: `modeldata`, `AmesHousing`, `glmnet` (5.2), `leaps` (3.2).
- Paquetes que ya vienen con R: `stats`, `splines`, `boot`.
- Conexión a internet la primera vez, para instalar los paquetes. Los datos vienen dentro de `modeldata` y `AmesHousing`; no hay archivos de datos aparte.

La primera celda del cuaderno instala los paquetes que falten.

## Cómo ejecutar el cuaderno

**En Google Colab**

1. Abrir Colab y elegir *Archivo → Subir cuaderno*, y subir `notebook/Proyecto_Estadistica.ipynb`.
2. Verificar que el entorno sea de R: *Entorno de ejecución → Cambiar tipo de entorno de ejecución → R*.
3. *Entorno de ejecución → Ejecutar todo*.

**En Jupyter local**

```r
# una sola vez, desde R
install.packages("IRkernel")
IRkernel::installspec()
```

Después abrir el cuaderno con `jupyter notebook` o `jupyter lab`, elegir el núcleo **R** y ejecutar todas las celdas.

Opcionalmente, para ejecutarlo completo desde la terminal y guardar las salidas en el mismo archivo:

```
jupyter nbconvert --to notebook --execute --inplace notebook/Proyecto_Estadistica.ipynb
```

**Como script de R (sin Jupyter)**

```
Rscript codigo/proyecto_ames.R
```

o, desde RStudio, `source("codigo/proyecto_ames.R", echo = TRUE)`. Con `Rscript` las gráficas se guardan en `Rplots.pdf`; en RStudio aparecen en el panel de gráficas.

## Reproducibilidad

Los resultados se reproducen exactamente con las semillas del código:

| Semilla | Uso |
|---|---|
| `set.seed(2026)` | partición en entrenamiento (2,340 casas) y prueba (585) |
| `set.seed(17)` | 100 submuestras para elegir la forma de la edad; validación cruzada de los bloques |
| `set.seed(1)` | validación cruzada del mejor subconjunto |
| `set.seed(3)` | validación cruzada de ridge y LASSO |
| `set.seed(5)`, `set.seed(6)` | ridge con las 7 variables de tamaño y sus 100 submuestras |

La ejecución completa tarda unos minutos; las partes más lentas son la comparación de formas de la edad (sección 6.3) y la validación cruzada del mejor subconjunto (sección 8.1).

## Qué produce cada sección del cuaderno

| Sección | Contenido | Sección del documento |
|---|---|---|
| 0. Configuración | Instala y carga paquetes; carga las dos versiones de los datos | 3 |
| 1. Datos y limpieza | Vacíos de la versión original, columnas eliminadas, atípicos, preparación; cálculo de las 271 columnas | 4.1–4.3, 5.1 |
| 2. Análisis exploratorio | Precio, tamaño, edad, barrio, correlación, precio por pie cuadrado, tipo de vivienda, estado y año de venta | 5.2, 6.2 |
| 3. PCA | Varianza explicada, diagrama de sedimentación, biplot y elección de las variables de tamaño | 5.3 |
| 4. Entrenamiento y prueba | Partición 80/20 y función para registrar errores | 4.4 |
| 5. Regresión simple | Línea base con el área habitable | 5.4 |
| 6. Regresión por bloques | Residuos, forma de la edad (polinomios y splines), bloques 1 a 4, pruebas F, diagnóstico, aporte de cada bloque, año de venta | 5.4–5.7 |
| 7. Mínimos cuadrados con pesos | Corrección de la heterocedasticidad, montos a igual tamaño, curva de la edad, primas por barrio | 5.8, 6.1, 6.4 |
| 8. Selección de variables | Mejor subconjunto con R² ajustado, Cp, BIC y validación cruzada; comparación con el PCA | 5.9 |
| 9. Ridge | Ridge con 271 columnas, columnas no estimables, estabilidad con 7 variables de tamaño | 5.10 |
| 10. LASSO | LASSO con 271 columnas y comparación con mínimos cuadrados y ridge | 5.10 |
| 11. Modelos lineales generalizados | Regresión logística (casas de lujo) y de Poisson (9 categorías de precio) | 5.11, 5.12 |
| 12. Errores en prueba | Tabla de errores de todos los modelos; precio real contra predicho | 5.13 |
| `sessionInfo()` | Versión de R y de los paquetes | 3.1 |

## Referencia de los datos

De Cock, D. (2011). Ames, Iowa: Alternative to the Boston Housing Data as an End of Semester Regression Project. *Journal of Statistics Education, 19*(3). Diccionario de datos: https://jse.amstat.org/v19n3/decock/DataDocumentation.txt
