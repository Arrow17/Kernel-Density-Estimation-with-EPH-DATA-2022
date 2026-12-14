# Estimación de densidad por kernel con la EPH 2022

![R](https://img.shields.io/badge/R-4.x-276DC3?logo=r&logoColor=white)

Estimación no paramétrica de la distribución del ingreso total familiar (`ITF`) con microdatos de la Encuesta Permanente de Hogares (EPH) de Argentina, segundo trimestre de 2022, publicada por el INDEC.

## Pregunta

¿Qué forma tiene la distribución del ingreso de los hogares y cuánto cambia la estimación según el ancho de banda elegido?

## Método

1. Limpieza de valores faltantes y estandarización del ingreso para trabajar con anchos de banda en una escala comparable.
2. Estimación con kernel gaussiano y un ancho de banda inicial de referencia (regla de Silverman, `bw.nrd`).
3. Selección del ancho de banda óptimo por validación cruzada insesgada (`bw.ucv`), que minimiza el error cuadrático integrado.
4. Comparación visual de ambas estimaciones sobre el histograma y zoom en la cola derecha de la distribución.

## Qué demuestra

- Manejo de microdatos de encuestas de hogares.
- Estimación no paramétrica de densidades y el compromiso entre sesgo y varianza.
- Selección de hiperparámetros por validación cruzada.

## Estructura

```
.
├── Codigo.R
└── data/usu_individual_T222.txt   # base individual EPH, separador ";"
```

## Ejecución

```r
source("Codigo.R")
```

## Fuente de datos

INDEC, Encuesta Permanente de Hogares: https://www.indec.gob.ar/indec/web/Institucional-Indec-BasesDeDatos
