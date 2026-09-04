# ================================================================
# Proyecto: Estadística Descriptiva y Probabilidad
# Título:   Análisis del uso del celular en sala de clases
# Autores:  Matias Diaz, Gabriel Espinoza, Martin Monsalve,
#           Gabriel Garrido y Luis Álvarez
# ================================================================


# ── 1. INSTALACIÓN Y CARGA DE LIBRERÍAS ─────────────────────────
# Instala los paquetes si aún no los tienes

paquetes_necesarios <- c("tidyverse", "readxl", "corrplot")

for (pkg in paquetes_necesarios) {
  if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}

# Carga explícita de librerías principales
library(tidyverse)   # ggplot2, dplyr, readr, etc.
library(readxl)      # leer archivos .xlsx
library(corrplot)    # visualizar matriz de correlaciones


# ── 2. CARGA DEL DATASET ────────────────────────────────────────
# Opción A: leer desde el archivo Excel (recomendado)
df_raw <- read_excel("Datos Encuesta Celular UFT.xlsx")

# Opción B: si prefieres leer desde CSV, comenta la línea de arriba
# y descomenta la siguiente:
# df_raw <- read_csv("Datos Encuesta Celular UFT.csv")

# Vista previa de la estructura original
cat("Dimensiones originales:", dim(df_raw), "\n")
cat("Columnas originales:\n")
print(names(df_raw))


# ── 3. LIMPIEZA Y PREPARACIÓN DE DATOS ──────────────────────────
# Seleccionamos solo las columnas de respuesta (sin Marca temporal)
# y las renombramos con títulos cortos y manejables

df <- df_raw %>%
  select(-1) %>%            # elimina columna "Marca temporal"
  rename(
    restriccion       = 1,
    hrs_estudio       = 2,
    hrs_celular       = 3,
    revision_clase    = 4,
    apps_estudio      = 5,
    promedio          = 6,
    percepcion        = 7,
    frec_entretencion = 8,
    genero            = 9,
    facultad          = 10
  )
# Mostrar las primeras filas (Equivalente a df.head())
head(df)

# Diagnóstico de calidad
cat("\n--- Valores nulos por columna ---\n")
print(colSums(is.na(df)))
# Diagnóstico de calidad (Equivalente a df.info() y df.isna().sum())
print("Dimensiones originales:")
dim(df)

print("Valores nulos por columna:")
colSums(is.na(df))

# Eliminar filas con nulos y duplicados
df <- df %>% drop_na() %>% distinct()

cat("\nDimensiones después de limpieza:", dim(df), "\n")

# Convertir a factor las variables categóricas con orden lógico
df$frec_entretencion <- factor(df$frec_entretencion,
                               levels = c("Nunca", "A veces",
                                          "Casi siempre", "Siempre"))

df$percepcion <- factor(df$percepcion,
                        levels = c("Positivamente",
                                   "No afecta",
                                   "Afecta negativamente"))

df$restriccion <- factor(df$restriccion,
                         levels = c("Si", "Indiferente", "No"))


# ── 4. ESTADÍSTICA DESCRIPTIVA NUMÉRICA ─────────────────────────
cat("\n--- Resumen estadístico general ---\n")
summary(df)

# Estadísticas completas solo de las variables cuantitativas
summary(df[, c("hrs_estudio", "hrs_celular", "revision_clase", "promedio")])
## ── SECCIÓN 4.2 UNIVARIADO ───────────────────────────────────
## Gráfico nuevo: Distribución por género (variable que faltaba)

# Tabla de frecuencia de género
cat("\n--- Tabla: Distribución por Género ---\n")
tabla_genero <- table(df$genero)
print(tabla_genero)
prop.table(tabla_genero) * 100   # porcentajes

# Gráfico5 de barras - Género
ggplot(df, aes(x = genero, fill = genero)) +
  geom_bar() +
  geom_text(stat = "count", aes(label = after_stat(count)),
            vjust = -0.5, size = 4.5, fontface = "bold") +
  scale_fill_manual(values = c("Masculino" = "blue", "Femenino" = "pink")) +
  labs(title = "Distribución de género de los encuestados",
       subtitle = "Basado en encuesta UFT — n = 81",
       x = "Género", y = "Cantidad de estudiantes") +
  theme_minimal() +
  theme(legend.position = "none")


# 5. Visualizaciones (Gráficos en R)

# Gráfico 1: Distribución del Promedio de Notas (Histograma)
ggplot(df, aes(x = promedio)) +
  geom_histogram(bins = 15, fill = "skyblue", color = "white") +
  geom_vline(aes(xintercept = mean(promedio)), color = "red", linetype = "dashed") +
  labs(title = "Distribución del Promedio de Notas",
       subtitle = "La línea roja indica el promedio general",
       x = "Promedio",
       y = "Frecuencia") +
  theme_light()


# Gráfico 2: Histograma - Horas al día de uso de celular
ggplot(df, aes(x = hrs_celular)) +
  geom_histogram(bins = 10, fill = "#69b3a2", color = "white") +
  labs(title = "Distribución de Horas Diarias de Uso de Celular",
       x = "Horas al día", y = "Frecuencia") +
  theme_minimal()


# Gráfico 3: Histograma - Veces que revisa el celular en clase
ggplot(df, aes(x = revision_clase)) +
  geom_histogram(bins = 15, fill = "#404080", color = "white") +
  labs(title = "Frecuencia de Revisión del Celular en Bloque de Clase",
       x = "Número de revisiones", y = "Frecuencia") +
  theme_minimal()
# Al ser discreta (conteos exactos), se tabula para ver cuántos revisan 0, 1, 2... veces.
cat("\n--- Tabla: Frecuencia de Revisiones en Clase ---\n")
table(df$revision_clase)


# Gráfico 7: Barras - Uso de aplicaciones para estudiar
ggplot(df, aes(x = apps_estudio, fill = apps_estudio)) +
  geom_bar() +
  scale_fill_manual(values = c("Si" = "#2ca02c", "No" = "#d62728")) +
  labs(title = "¿Usa aplicaciones para estudiar?",
       x = "Respuesta", y = "Cantidad de estudiantes") +
  theme_light() +
  theme(legend.position = "none")
#Uso de Apps (Cualitativa)
cat("\n--- Tabla: Uso de Apps para Estudiar ---\n")
table(df$apps_estudio)


# Gráfico 4: Distribución del Promedio de Notas (Histograma)
ggplot(df, aes(x = hrs_estudio)) +
  geom_histogram(bins = 15, fill = "orange", color = "white") +
  geom_vline(aes(xintercept = mean(hrs_estudio)), color = "red", linetype = "dashed") +
  labs(title = "Distribución de las horas de estudio dedicadas por los estudiantes",
       subtitle = "La línea roja indica el promedio general",
       x = "Horas",
       y = "Frecuencia") +
  theme_light()


# Gráfico 8: Barras - Percepción de afectación en la atención
ggplot(df, aes(x = percepcion, fill = percepcion)) +
  geom_bar() +
  coord_flip() + # Volteado para que los textos largos se lean bien
  labs(title = "Percepción: ¿Cómo afecta el celular a la atención?",
       x = "Percepción", y = "Cantidad de estudiantes") +
  theme_minimal() +
  theme(legend.position = "none")
#Percepción de Atención (Cualitativa)
cat("\n--- Tabla: Percepción de Afectación ---\n")
table(df$percepcion)


# Gráfico 9: Barras - Uso del celular como entretencion durante clases
ggplot(df, aes(x = frec_entretencion, fill = frec_entretencion)) +
  geom_bar() +
  coord_flip() + # Volteado para que los textos largos se lean bien
  labs(title = "¿Con qué frecuencia usas el celular principalmente para entretenimiento durante clases?",
       x = "Frecuencia", y = "Cantidad de estudiantes") +
  theme_minimal() +
  theme(legend.position = "none")
# 8. Frecuencia de Entretenimiento (Cualitativa)
cat("\n--- Tabla: Frecuencia de Entretenimiento ---\n")
table(df$frec_entretencion)


## ── SECCIÓN 4.3 ANÁLISIS BIVARIADO Y MULTIVARIADO — RESÚMENES NUMÉRICOS ─────

## ── 1. Correlaciones de Pearson (continua – continua) ────────

# Matriz de correlación entre variables cuantitativas
# Forzar a numéricas las variables de la matriz de correlación
df <- df %>%
  mutate(
    hrs_estudio    = as.numeric(hrs_estudio),
    hrs_celular    = as.numeric(hrs_celular),
    revision_clase = as.numeric(revision_clase),
    promedio       = as.numeric(promedio)
  )
cat("\n--- Correlaciones de Pearson entre variables continuas ---\n")
cor_matrix <- round(cor(df[, c("hrs_estudio", "hrs_celular",
                               "revision_clase", "promedio")],
                        use = "complete.obs"), 4)
print(cor_matrix)

# Tabla de correlaciones con p-valores individuales
library(stats)
pares <- list(
  c("hrs_estudio",    "hrs_celular"),
  c("hrs_estudio",    "revision_clase"),
  c("hrs_estudio",    "promedio"),
  c("hrs_celular",    "revision_clase"),
  c("hrs_celular",    "promedio"),
  c("revision_clase", "promedio")
)

cat("\n--- Correlaciones individuales con p-valor ---\n")
for (par in pares) {
  ct <- cor.test(df[[par[1]]], df[[par[2]]])
  cat(sprintf("%-20s vs %-20s  r = %6.4f   p = %.4f\n",
              par[1], par[2], ct$estimate, ct$p.value))
}


## ── 2. Resúmenes por grupo (cualitativa – continua) ──────────

resumir_grupo <- function(data, grupo, variable) {
  data %>%
    group_by(.data[[grupo]]) %>%
    summarise(
      n      = n(),
      Media  = round(mean(.data[[variable]], na.rm = TRUE), 3),
      Mediana = round(median(.data[[variable]], na.rm = TRUE), 3),
      DE     = round(sd(.data[[variable]], na.rm = TRUE), 3),
      Min    = min(.data[[variable]], na.rm = TRUE),
      Max    = max(.data[[variable]], na.rm = TRUE),
      .groups = "drop"
    )
}

cat("\n--- Restricción vs Revisiones en clase ---\n")
print(resumir_grupo(df, "restriccion", "revision_clase"))

cat("\n--- Percepción vs Revisiones en clase ---\n")
print(resumir_grupo(df, "percepcion", "revision_clase"))

cat("\n--- Frecuencia entretenimiento vs Revisiones en clase ---\n")
print(resumir_grupo(df, "frec_entretencion", "revision_clase"))

cat("\n--- Frecuencia entretenimiento vs Promedio de notas ---\n")
print(resumir_grupo(df, "frec_entretencion", "promedio"))

cat("\n--- Apps de estudio vs Horas de estudio semanal ---\n")
print(resumir_grupo(df, "apps_estudio", "hrs_estudio"))

cat("\n--- Percepción vs Promedio de notas ---\n")
print(resumir_grupo(df, "percepcion", "promedio"))

############multivariado o bibario
# Gráfico20: Horas de Celular vs Promedio (Correlación) Genero
ggplot(df, aes(x = hrs_celular, y = promedio)) +
  geom_point(aes(color = genero), alpha = 0.6, size = 3) +
  geom_smooth(method = "lm", color = "darkgrey") + # Línea de tendencia
  labs(title = "Relación: Horas de Celular vs Promedio Académico",
       x = "Horas de uso diario",
       y = "Promedio de Notas") +
  theme_minimal()

# Grafico11. Horas de estudio vs Horas de celular
ggplot(df, aes(x = hrs_estudio, y = hrs_celular)) +
  geom_point(color = "blue", alpha = 0.5) +
  geom_smooth(method = "lm", color = "red") +
  labs(title = "Relación: Horas de Estudio vs Uso de Celular",
       x = "Horas de estudio semanal", y = "Horas de celular diario") +
  theme_minimal()

# 4. Revisiones en clase vs Opinión sobre restricción
#Grafico12
ggplot(df, aes(x = restriccion, y = revision_clase, fill = restriccion)) +
  geom_boxplot() +
  labs(title = "Revisiones en clase según opinión de restricción",
       x = "¿Restringir celular?", y = "Frecuencia de revisión") +
  theme_light()

# 2. Horas de celular vs Promedio de notas
#grafico 13
ggplot(df, aes(x = hrs_celular, y = promedio)) +
  geom_point(color = "darkgreen", alpha = 0.5) +
  geom_smooth(method = "lm", color = "orange") +
  labs(title = "Relación: Uso de Celular vs Rendimiento Académico",
       x = "Horas de celular diario", y = "Promedio de notas") +
  theme_minimal()

# 5. Revisiones en clase vs Frecuencia de entretenimiento
#Grafico14
ggplot(df, aes(x = frec_entretencion, y = revision_clase, fill = frec_entretencion)) +
  geom_boxplot() +
  labs(title = "Revisiones en clase por nivel de entretenimiento",
       x = "Uso para entretenimiento", y = "Frecuencia de revisión") +
  theme_minimal()

# 6. Horas de estudio vs Uso de apps para estudiar
#Grafico 15
ggplot(df, aes(x = apps_estudio, y = hrs_estudio, fill = apps_estudio)) +
  geom_boxplot() +
  labs(title = "Horas de estudio según uso de aplicaciones",
       x = "¿Usa apps para estudiar?", y = "Horas de estudio semanal") +
  theme_classic()

# 3. Horas de celular vs Frecuencia de revisión en clase
#grafico16
ggplot(df, aes(x = hrs_celular, y = revision_clase)) +
  geom_point(color = "purple", alpha = 0.5) +
  geom_smooth(method = "loess", color = "black") +
  labs(title = "Dependencia: Uso diario vs Revisiones en clase",
       x = "Horas de celular diario", y = "Veces que revisa en clase") +
  theme_minimal()

# 7. Promedio de notas vs Frecuencia de entretenimiento
#grafico17
ggplot(df, aes(x = frec_entretencion, y = promedio, fill = frec_entretencion)) +
  geom_boxplot() +
  labs(title = "Impacto del entretenimiento en las notas",
       x = "Frecuencia de entretenimiento en clase", y = "Promedio de notas") +
  theme_minimal()


cat("\n--- Facultad vs Horas de celular diario (facultades con n >= 4) ---\n")
df %>%
  group_by(facultad) %>%
  summarise(
    n       = n(),
    Media   = round(mean(hrs_celular, na.rm = TRUE), 3),
    Mediana = round(median(hrs_celular, na.rm = TRUE), 3),
    DE      = round(sd(hrs_celular, na.rm = TRUE), 3),
    .groups = "drop"
  ) %>%
  filter(n >= 4) %>%
  print()

# Gráfico 19: Distribución de horas diarias de celular por Facultad (Boxplot)
ggplot(df, aes(x = facultad, y = hrs_celular, fill = facultad)) +
  geom_boxplot() +
  coord_flip() +
  labs(title = "Distribución de Horas Diarias de Celular por Facultad",
       x = "Facultad",
       y = "Horas de uso al día") +
  theme_minimal() +
  theme(legend.position = "none")



# Gráfico 6: Opinión sobre restringir el uso del celular en clases
ggplot(df, aes(x = restriccion, fill = restriccion)) +
  geom_bar() +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "Opinión sobre restringir el uso del celular",
       subtitle = "Basado en encuesta UFT",
       x = "Respuesta",
       y = "Cantidad de Estudiantes") +
  theme_minimal() +
  theme(legend.position = "none")

# Gráfico 10: Postura frente a la Restricción del Celular por Facultad
ggplot(df, aes(x = facultad, fill = restriccion)) +
  geom_bar(position = "dodge") +
  coord_flip() +
  labs(title = "Postura frente a la Restricción del Celular por Facultad",
       x = "Facultad",
       y = "Cantidad de estudiantes",
       fill = "¿Restringir en clases?") +
  theme_minimal()

# Gráfico 18: Revisiones en Clase según Percepción de Afectación en la Atención
ggplot(df, aes(x = percepcion, y = revision_clase, fill = percepcion)) +
  geom_boxplot() +
  labs(title = "Revisiones en Clase según Percepción de Afectación en la Atención",
       x = "Percepción del alumno",
       y = "Número de veces que revisa el celular por bloque") +
  theme_minimal() +
  theme(legend.position = "none")

