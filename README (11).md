# ¿Qué paga el mercado además del tamaño de una casa?

Proyecto final de **Estadística Avanzada**.

- **Integrantes:** Mexica Contreras Yaretzi · Santiago Trejo Edna Jania
- **Profesor:** Alejandro López Gómez
- **Datos:** Ames Housing, 2,930 ventas de casas en Ames, Iowa, entre 2006 y 2010.

**Pregunta:** una vez que sabemos el tamaño de una casa, ¿qué más paga el mercado y cuánto?

El proyecto aplica PCA, regresión simple y múltiple por bloques, polinomios y splines, mínimos cuadrados con pesos, selección de variables (mejor subconjunto, R² ajustado, Cp, BIC), validación cruzada, ridge, LASSO, regresión logística y regresión de Poisson.

## Contenido

```
ESTADÍSTICA_AVANZADA/
├── README.md                    este archivo
├── Proyecto_Estadística.ipynb   cuaderno ejecutado, con todas las tablas y gráficas
└── proyecto_ames.R              el mismo código del cuaderno como script de R
```

## Requisitos

- R 4.x (el cuaderno se ejecutó con R 4.6.2).
- Paquetes de CRAN: `modeldata`, `AmesHousing`, `glmnet` (5.2), `leaps` (3.2).
- Paquetes que ya vienen con R: `stats`, `splines`, `boot`.
- Conexión a internet la primera vez, para instalar los paquetes. Los datos vienen dentro de `modeldata` y `AmesHousing`; no hay archivos de datos aparte.

La primera celda del cuaderno instala los paquetes que falten. El script `proyecto_ames.R` hace lo mismo al inicio, así que tampoco requiere instalar nada a mano.

## Cómo ejecutar

### El cuaderno (`.ipynb`)

**En Google Colab**

1. Abrir Colab y elegir *Archivo → Subir cuaderno*, y subir `Proyecto_Estadística.ipynb`.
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
jupyter nbconvert --to notebook --execute --inplace "Proyecto_Estadística.ipynb"
```

### El script (`.R`)

Requiere tener R instalado (https://cran.r-project.org). RStudio es opcional, pero es lo más cómodo.

**En RStudio**

1. Abrir `proyecto_ames.R` con *File → Open File*.
2. Dar clic en *Source* (o Ctrl + Shift + S) para ejecutar todo el script. Para ver también el código y los resultados en la consola, elegir *Source with Echo* en la flecha junto a *Source*.
3. Las gráficas aparecen en el panel *Plots*. También se puede ejecutar por partes seleccionando líneas y presionando Ctrl + Enter.

**En la consola de R**

```r
setwd("ruta/a/la/carpeta/del/repositorio")
source("proyecto_ames.R", echo = TRUE)
```

**Desde la terminal**

```
Rscript proyecto_ames.R
```

Los resultados se muestran en la terminal y las gráficas se guardan en `Rplots.pdf`, en la carpeta desde donde se ejecutó.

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

## Funcionamiento

**Entrada.** El código no lee archivos: carga los datos desde los paquetes `AmesHousing` (versión original, 2,930 casas y 82 columnas) y `modeldata` (versión procesada, 74 columnas).

**Flujo.**

1. **Preparación (sección 1).** Compara las dos versiones, corrige el frente del terreno y el sótano terminado, elimina las 5 casas de más de 4,000 ft², calcula la edad y agrupa los barrios con menos de 10 ventas. Resultado: el objeto `dat` (2,925 casas, 75 columnas), que usan todas las secciones siguientes.
2. **Exploración y PCA (secciones 2 y 3).** No ajustan modelos del precio. El PCA produce `vars_tam`, las cuatro variables de tamaño que usan los modelos.
3. **Partición (sección 4).** Divide `dat` en `train` (2,340 casas) y `test` (585). Todos los modelos se ajustan con `train`; `test` solo se usa para medir el error final, que se registra con la función `guardar()`.
4. **Modelos del precio (secciones 5 a 10).** Regresión simple, bloques, forma de la edad (`f_edad`), mínimos cuadrados con pesos, mejor subconjunto, ridge y LASSO. Ridge y LASSO usan `X`, la matriz de 271 columnas creada con `model.matrix`.
5. **Modelos generalizados (sección 11).** Crean dos respuestas a partir del precio (`Lujo` y `Cat`) y ajustan la regresión logística y la de Poisson.
6. **Comparación (sección 12).** Reúne el error de prueba de todos los modelos del precio.

**Salida.** Tablas y gráficas en pantalla (en el cuaderno, debajo de cada celda; con `Rscript`, en la terminal y en `Rplots.pdf`). El código no guarda archivos.

**Diferencias entre el cuaderno y el script.** Los dos archivos tienen el mismo código, en el mismo orden, así que el flujo anterior aplica a ambos. Solo cambia la forma de usarlos:

| | `Proyecto_Estadística.ipynb` | `proyecto_ames.R` |
|---|---|---|
| Dónde se ejecuta | Google Colab o Jupyter con núcleo de R | RStudio, consola de R o terminal (`Rscript`) |
| Cómo se ejecuta | *Ejecutar todo*, o celda por celda | *Source*, `source(..., echo = TRUE)` o `Rscript` |
| Dónde aparecen tablas y gráficas | Debajo de cada celda, guardadas en el archivo | En la consola y en el panel de gráficas (RStudio) o en `Rplots.pdf` (`Rscript`) |
| Resultados ya incluidos | Sí, el cuaderno está ejecutado | No, hay que ejecutarlo |
| Títulos de las secciones | Celdas de texto | Comentarios con `#` |

## Qué produce cada sección

El script `proyecto_ames.R` tiene exactamente el mismo código y las mismas secciones, marcadas como comentarios, así que esta tabla aplica a los dos archivos.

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

## Fuentes de los datos

- Origen y diccionario de datos (Dean De Cock, *Journal of Statistics Education*, 2011): https://jse.amstat.org/v19n3/decock/DataDocumentation.txt
- Versión original: paquete AmesHousing, https://CRAN.R-project.org/package=AmesHousing
- Versión procesada: paquete modeldata, https://CRAN.R-project.org/package=modeldata
