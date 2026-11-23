# Analisis Estadistico Estudiantil

Proyecto de estadística descriptiva, probabilidad y análisis bivariado basado en una encuesta aplicada a estudiantes de la Universidad Finis Terrae. El objetivo es estudiar cómo el uso del celular se relaciona con las horas de estudio, las revisiones durante clase y el rendimiento académico.

## Contenido del proyecto

- Limpieza y preparación de datos desde Excel.
- Estadística descriptiva de variables cuantitativas y categóricas.
- Histogramas, gráficos de barras y diagramas de caja.
- Matrices y pruebas de correlación de Pearson.
- Comparaciones por género, facultad, percepción y uso de aplicaciones.
- Análisis bivariado y multivariado.

## Métodos utilizados

| Método | Aplicación |
|---|---|
| Estadística descriptiva | Resúmenes, promedios, medianas, desviaciones y frecuencias |
| Limpieza de datos | Eliminación de valores nulos y registros duplicados |
| Correlación de Pearson | Relación entre horas de celular, estudio, revisiones y promedio |
| Prueba de correlación | Cálculo de coeficiente `r` y valor `p` |
| Visualización de datos | Histogramas, barras, boxplots y gráficos de dispersión |
| Análisis por grupos | Comparación de métricas según género, facultad y respuestas cualitativas |

## Tecnologías

- Lenguaje R
- `tidyverse` y `ggplot2`
- `readxl`
- `corrplot`

## Estructura

```text
.
├── README.md
└── ProyectoEstadisticaProbabilidad-GabrielEspinoza/
    ├── codigopro.R
    ├── Datos Encuesta Celular UFT.xlsx
    └── Proyecto de Estadistica y Probabilidad .pdf
```

## Uso

Desde RStudio o una terminal con R instalado:

```r
install.packages(c("tidyverse", "readxl", "corrplot"))
setwd("ProyectoEstadisticaProbabilidad-GabrielEspinoza")
source("codigopro.R")
```

Las tablas y gráficos se generan a partir de `Datos Encuesta Celular UFT.xlsx`.

## Variables principales

- Restricción percibida del uso del celular.
- Horas de estudio semanal.
- Horas diarias de uso del celular.
- Revisiones del celular durante una clase.
- Uso de aplicaciones para estudiar.
- Promedio académico.
- Percepción del impacto en la atención.
- Género y facultad.

## Entregables

- Código reproducible en R.
- Base de datos de la encuesta.
- Informe final en PDF.

## Autoría

Proyecto desarrollado por Matías Díaz junto con Gabriel Espinoza, Martin Monsalve, Gabriel Garrido y Luis Álvarez.