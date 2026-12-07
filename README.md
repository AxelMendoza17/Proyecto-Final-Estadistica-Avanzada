# ¿Qué explica la calificación final? — Student Performance

Proyecto final de **Estadística Avanzada** (grupo 6AM1, ESCOM-IPN).
Profesor: López Gómez Alejandro.

**Integrantes:** Godínez Piña Grisel · Mendoza Cruz Axel Ademar

Analizamos la calificación final de Portugués (G3, de 0 a 20) de 649 alumnos de preparatoria de Portugal.
Usamos solo lo que se conoce al inicio del curso; las calificaciones parciales G1 y G2 quedan fuera.
Todo el análisis está en R. El reporte en PDF está en `reporte/reporte_proyecto_final.pdf`.

## Contenido del repositorio

```
Proyecto_Student_Performance.ipynb   notebook de R ejecutado: toda la implementación
data/student-por.csv                 datos originales (UCI)
resultados/*.csv                     tablas de resultados exportadas del análisis
scripts/exportar_resultados.R        reproduce el análisis y exporta resultados/
scripts/figuras_reporte.R            dibuja las figuras del reporte
reporte/reporte_proyecto_final.pdf   reporte (con su fuente .tex y figuras)
```

## Instalación

Se necesita **R (versión 4.3 o posterior)**. El notebook se ejecuta con **Jupyter** y el kernel de R (`IRkernel`).

1. Instalar R desde <https://cran.r-project.org>.
2. Instalar los paquetes. Abrir R y correr:

   ```r
   install.packages(c("glmnet", "leaps", "boot", "repr", "IRkernel"))
   IRkernel::installspec()   # registra el kernel de R en Jupyter
   ```

   | Paquete | Para qué se usa |
   |---|---|
   | `glmnet` | Ridge, Lasso y Lasso adaptativo (`cv.glmnet`, `glmnet`) |
   | `leaps` | selección de variables (`regsubsets`) |
   | `boot` | validación cruzada (`cv.glm`) |
   | `repr` | tamaño de las gráficas en Jupyter |
   | `IRkernel` | kernel de R para Jupyter |

3. Instalar Jupyter si no se tiene (`pip install notebook`). Alternativa sin Jupyter: ejecutar los scripts de la sección siguiente.

## Cómo usarlo

Todos los comandos se corren desde la **carpeta raíz del repositorio**, porque el código lee `data/student-por.csv` con ruta relativa.

**Opción A: notebook (recomendada).**

```bash
jupyter notebook Proyecto_Student_Performance.ipynb
```

En el menú: *Kernel → Restart & Run All*. Puede tardar unos minutos. El notebook ya incluye las salidas de una ejecución completa.

También se puede ejecutar sin abrirlo:

```bash
jupyter nbconvert --to notebook --execute --inplace Proyecto_Student_Performance.ipynb
```

**Opción B: scripts de R, sin Jupyter.**

```bash
Rscript scripts/exportar_resultados.R   # recalcula todo y reescribe resultados/*.csv
Rscript scripts/figuras_reporte.R       # figuras del reporte (en Linux/Mac: LC_ALL=C.UTF-8)
```

**Compilar el reporte** (opcional, requiere LaTeX con español):

```bash
cd reporte
latexmk -pdf reporte_proyecto_final.tex
```

Las semillas están fijas (`set.seed(1)` para la partición 50/50 y la validación cruzada de los modelos, `set.seed(17)` para la validación cruzada de las faltas), así que los resultados se reproducen exactamente. Se ejecutó con R 4.3.3.

## Documentación: qué hace cada sección del notebook

| Sección | Qué hace | Funciones de R |
|---|---|---|
| 1. Carga y limpieza | Lee los datos, quita a los 15 alumnos con G3 = 0 (dejaron el curso) y las columnas G1 y G2. Quedan 634 alumnos y 39 predictores con dummies. | `read.csv`, `subset` |
| 2. Exploración | Correlación de cada variable numérica con G3 y diagramas de caja. | `cor`, `hist`, `boxplot` |
| 3. PCA | Componentes principales de las 13 variables numéricas estandarizadas. | `prcomp` |
| 4. Regresión múltiple | Modelo completo con 39 predictores, diagnósticos, prueba de Breusch-Pagan, variable dummy e interacción `failures * higher`. | `lm`, `anova`, `pchisq` |
| 5. No linealidad | Polinomios de grado 1 a 6 en las faltas; el grado se elige con validación cruzada LOO y 10-fold. | `poly`, `cv.glm` |
| 6. Selección de variables | Selección delantera y eliminación posterior; tamaño elegido con R² ajustado, Cp, BIC y validación cruzada. | `regsubsets` |
| 7. Regularización | Ridge, Lasso y Lasso adaptativo; λ elegido con validación cruzada solo en entrenamiento. | `cv.glmnet`, `glmnet` |
| 8. Comparación | Nueve modelos evaluados en los mismos 317 alumnos de prueba (MSE, RMSE, R² de prueba). | `predict` |
| 9. Modelos lineales generalizados | Regresión logística (¿aprueba, G3 ≥ 10?) y de Poisson (número de faltas). | `glm` (`binomial`, `poisson`, `quasipoisson`) |
| 10. Conclusiones | Resumen de resultados y limitaciones. | |

Entradas y salidas: el análisis recibe `data/student-por.csv` (separado por `;`) y produce las salidas dentro del notebook y las tablas de `resultados/`.

## Resultados principales

- **Exploración.** La variable más relacionada con G3 es el número de materias reprobadas (r = −0.39).
- **PCA.** Las variables numéricas son poco redundantes: PC1 explica 17.3 % y se necesitan 9 componentes para llegar al 80 %. PC1 es un eje de estilo de vida y tiene r = 0.40 con G3.
- **Regresión completa.** R² = 0.39 con los datos de ajuste, pero solo 0.18 en prueba. Breusch-Pagan no detecta heterocedasticidad (p = 0.41).
- **Interacción.** Cada materia reprobada resta 1.85 puntos a quien quiere ir a la universidad y 0.56 a quien no (F = 11.62, p = 0.0007).
- **Faltas.** El término cuadrático es significativo, pero mejora el MSE de validación cruzada en menos de 0.06.
- **Selección de variables.** BIC elige 11 variables; CV elige 22, con una curva casi plana desde 12.
- **Comparación en los mismos 317 alumnos de prueba.**

| Modelo | Variables | MSE prueba | RMSE | R² prueba |
|---|---:|---:|---:|---:|
| Lasso (λ 1se) | 18 | 5.37 | 2.32 | 0.248 |
| Selección BIC | 11 | 5.37 | 2.32 | 0.248 |
| Ridge | 39 | 5.40 | 2.32 | 0.244 |
| Regresión completa | 39 | 5.85 | 2.42 | 0.180 |
| Modelo nulo | 0 | 7.14 | 2.67 | 0 |

  Un modelo simple predice mejor que el completo. El de 11 variables empata como el mejor y es el más fácil de interpretar.

- **Regresión logística (aprobar).** En prueba acierta 87.1 %, menos que predecir siempre "aprueba" (88.0 %), porque solo 12 % reprueba. Sirve como alerta: con umbral 0.8 detecta 60 % de los reprobados (23 de 38) marcando a 64 de 317 alumnos. Cada materia reprobada multiplica por 0.29 los momios de aprobar.
- **Regresión de Poisson (faltas).** Hay fuerte sobredispersión (razón 4.9). Con quasi-Poisson quedan 4 coeficientes significativos (escuela, tiempo de estudio, materias reprobadas y apoyo familiar) y ningún modelo predice mejor que la media.

## Datos

Student Performance, UCI Machine Learning Repository, id 320 (licencia CC BY 4.0).
P. Cortez y A. Silva (2008), *Using Data Mining to Predict Secondary School Student Performance*.
