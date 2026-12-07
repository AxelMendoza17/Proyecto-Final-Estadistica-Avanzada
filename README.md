# ¿Qué explica la calificación final? — Student Performance

Proyecto final de **Estadística Avanzada** (grupo 6AM1, ESCOM-IPN).
Profesor: López Gómez Alejandro.

**Integrantes:** Godínez Piña Grisel · Mendoza Cruz Axel Ademar

Analizamos la calificación final de Portugués (G3, de 0 a 20) de 649 alumnos de preparatoria de Portugal.
Usamos solo lo que se conoce al inicio del curso; las calificaciones parciales G1 y G2 quedan fuera.
Todo el análisis está en R y usa únicamente técnicas vistas en clase:

- PCA
- regresión lineal múltiple, con variables dummy e interacción
- regresión polinomial con validación cruzada (LOO y 10-fold)
- selección de variables (`regsubsets`, con CV, BIC, Cp y R² ajustado)
- Ridge, Lasso y Lasso adaptativo (`glmnet`)

## Datos

Student Performance, UCI Machine Learning Repository, id 320 (licencia CC BY 4.0).
P. Cortez y A. Silva (2008), *Using Data Mining to Predict Secondary School Student Performance*.
El archivo `data/student-por.csv` es el original de UCI, separado por `;`.

Limpieza:
- Se quitan los 15 alumnos con G3 = 0. Los 15 tienen 0 faltas y 7 también tienen G2 = 0, lo que indica que dejaron el curso.
- Se quitan las columnas G1 y G2.

Quedan 634 alumnos, 30 variables y 39 predictores con dummies.

## Estructura

```
Proyecto_Student_Performance.ipynb   notebook de R ejecutado (análisis completo)
data/student-por.csv                 datos originales
resultados/*.csv                     tablas de resultados exportadas
scripts/exportar_resultados.R        reproduce y exporta los resultados a resultados/
scripts/figuras_reporte.R            dibuja las figuras del reporte
reporte/reporte_proyecto_final.tex   reporte en LaTeX (y su PDF compilado)
reporte/figuras/                     figuras del reporte en PDF
```

## Cómo reproducir

Requisitos:
- R 4.3 con los paquetes `glmnet`, `leaps`, `boot` e `IRkernel`
- Jupyter
- LaTeX con soporte para español (`texlive-lang-spanish`)

Desde la raíz del repositorio:

```bash
# 1. Ejecutar el notebook
jupyter nbconvert --to notebook --execute --inplace Proyecto_Student_Performance.ipynb

# 2. Exportar las tablas de resultados
Rscript scripts/exportar_resultados.R

# 3. Figuras del reporte (C.UTF-8 para que salgan bien los acentos y la λ)
LC_ALL=C.UTF-8 Rscript scripts/figuras_reporte.R

# 4. Reporte en PDF
cd reporte && latexmk -pdf reporte_proyecto_final.tex
```

Las semillas están fijas en el código:
- `set.seed(1)` para la partición 50/50 en entrenamiento y prueba y para los pliegues de la validación cruzada de los modelos
- `set.seed(17)` para la validación cruzada de las faltas

Con ellas, los resultados se reproducen exactamente.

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
