# =============================================================================
# Nombre completo : Maria Jose Bandera De La Hoz
# Fecha           : 2026-06-02
# Descripción     : Taller Semana 5 — Datos ordenados con tidyr
#                   Transformación de datos de monitoreo de manglares
#                   del Caribe colombiano
# Curso           : 20953 · Análisis de Datos Biológicos bajo R
# Paquetes usados : readr, dplyr, tidyr  (introducidos en semanas 4–5)
# =============================================================================

library(readr)
library(dplyr)
library(tidyr)

# =============================================================================
# PARTE 1 — Diagnóstico del dataset
# =============================================================================

manglares <- read_csv("muestreo_manglares_desordenado.csv")

glimpse(manglares)
summary(manglares)
names(manglares)
anyNA(manglares)

# R: 1. ¿Cuántas filas y columnas tiene el dataset original?
#       20 filas y 9 columnas.

# R: 2. ¿Qué columnas tienen nombres que no cumplen el estándar snake_case?
#       - "ID"               → mayúscula, nombre no descriptivo
#       - "Grupo_Especie"    → mayúsculas iniciales
#       - "Estado UICN"      → contiene espacio
#       - "Conteo.Mar2024"   → mayúscula y punto como separador
#       - "Conteo.Jun2024"   → ídem
#       - "Conteo.Sep2024"   → ídem
#       - "Conteo.Dic2024"   → ídem
#       - "Latitud_Longitud" → mayúsculas iniciales
#       - "Metodo Muestreo"  → contiene espacio y mayúsculas

# R: 3. ¿Qué variables están escondidas en los nombres de columna?
#       La variable "mes de muestreo" está codificada en las columnas
#       Conteo.Mar2024, Conteo.Jun2024, Conteo.Sep2024, Conteo.Dic2024.
#       Las dos variables implícitas son: "mes" (cuándo) y
#       "n_individuos" (cuántos individuos se contaron).

# R: 4. ¿Qué columnas contienen múltiples variables en una sola celda?
#       - "Grupo_Especie": grupo taxonómico y nombre científico, separados por "_".
#       - "Latitud_Longitud": coordenadas separadas por "|".

# R: 5. ¿Cuántos NA hay en total? ¿En qué columnas se concentran?
sum(is.na(manglares))
colSums(is.na(manglares))
#       Hay 8 NAs en total, todos en las columnas de conteo trimestral
#       (Conteo.Mar2024, Conteo.Jun2024, Conteo.Sep2024, Conteo.Dic2024).

# R: 6. ¿Alguna columna tiene un tipo de dato incorrecto?
#       - "Latitud_Longitud" es <chr>; debe separarse en dos columnas <dbl>.
#       - "Estado UICN" es <chr>; debería ser <fct> con niveles ordenados.
#       - "Grupo_Especie" es <chr>; la columna "grupo" resultante debe ser <fct>.

# Preguntas de reflexión:
# R: 1. Un programa de monitoreo puede diseñar planillas en formato ancho porque
#       facilita la digitación en campo: el observador ve cada especie en una fila
#       y llena las celdas de cada trimestre de izquierda a derecha sin repetir
#       datos de identificación. El formato tidy, aunque mejor para análisis,
#       requeriría repetir la especie y el sitio en cada fila trimestral.

# R: 2. Sin transformar el dataset, graficar la tendencia temporal de una especie
#       es muy difícil porque cada trimestre está en una columna distinta.
#       ggplot2 y las funciones de análisis esperan que "tiempo" esté en una
#       sola columna y los conteos en otra. Habría que extraer y combinar
#       manualmente los cuatro vectores de conteo.

# =============================================================================
# PARTE 2 — Renombrar columnas
# =============================================================================

manglares_2 <- manglares |>
  rename(
    id_registro      = ID,
    grupo_especie    = Grupo_Especie,
    estado_uicn      = `Estado UICN`,
    latitud_longitud = Latitud_Longitud,
    metodo_muestreo  = `Metodo Muestreo`
  )
# Las columnas Conteo.* se limpiarán en la Parte 3 mediante names_prefix.

names(manglares_2)

# Pregunta de reflexión:
# R: 3. Estandarizar los nombres ANTES del pivot es importante porque
#       pivot_longer() usa starts_with() para seleccionar columnas, y esta
#       función distingue mayúsculas de minúsculas. Si existieran mezclas como
#       "Conteo.Mar2024" y "conteo.Jun2024", starts_with("Conteo.") no capturaría
#       las minúsculas, dejando columnas sin pivotar sin ningún mensaje de error.

# =============================================================================
# PARTE 3 — Pivotar de formato ancho a largo
# =============================================================================

manglares_3 <- manglares_2 |>
  pivot_longer(
    cols         = starts_with("Conteo."),
    names_to     = "mes",
    names_prefix = "Conteo\\.",        # elimina el prefijo "Conteo."
    values_to    = "n_individuos"
  )

glimpse(manglares_3)
nrow(manglares_3)   # debe ser 80 (20 registros × 4 meses)

# Preguntas de reflexión:
# R: 4. Después del pivot la columna "mes" es de tipo <chr>. Para ordenar
#       cronológicamente necesitaríamos convertirla a <fct> con niveles
#       explícitos: Mar2024 < Jun2024 < Sep2024 < Dic2024. Con <chr> el orden
#       sería alfabético (Dic, Jun, Mar, Sep), no cronológico.

# R: 5. Los NAs siguen siendo exactamente 8 después del pivot, ahora todos en
#       "n_individuos". pivot_longer() redistribuye los valores pero no los
#       elimina ni los crea.
sum(is.na(manglares_3$n_individuos))

# =============================================================================
# PARTE 4 — Separar columnas mixtas
# =============================================================================

# --- Parte 4a: separar grupo_especie -----------------------------------------

manglares_4 <- manglares_3 |>
  separate(
    col   = grupo_especie,
    into  = c("grupo", "especie"),
    sep   = "_",
    extra = "merge"   # une el resto si la especie tuviera guion bajo adicional
  )

# --- Parte 4b: separar latitud_longitud --------------------------------------
# El orden en el CSV es: longitud | latitud  (ej: -74.9617 | 10.9998)

manglares_4 <- manglares_4 |>
  separate(
    col  = latitud_longitud,
    into = c("longitud", "latitud"),
    sep  = "\\|"           # "|" es especial en regex, se escapa con \\
  ) |>
  mutate(
    longitud = as.numeric(longitud),
    latitud  = as.numeric(latitud)
  )

glimpse(manglares_4)

# Preguntas de reflexión:
# R: 6. Tener latitud y longitud como columnas numéricas separadas permite:
#       graficar mapas con plot() usando las coordenadas directamente,
#       calcular distancias entre sitios, y filtrar registros dentro de un
#       área geográfica con operadores < y >. Con la columna mixta como texto
#       nada de esto es posible sin pasos adicionales.

# R: 7. Si el formato fuera "10.9998 S, 74.9617 O" habría que: (1) separar por
#       ", "; (2) eliminar los sufijos "S" y "O" con gsub(); (3) convertir a
#       numérico; (4) multiplicar la longitud por -1 porque "O" = Oeste.

# =============================================================================
# PARTE 5 — Manejo de valores NA
# =============================================================================

# Verificar distribución de NAs por columna
manglares_4 |>
  summarise(across(everything(), ~ sum(is.na(.x))))

# DECISIÓN: Opción A — drop_na(n_individuos)
#
# R: Justificación biológica: un NA en el conteo trimestral indica que el sitio
# no fue visitado ese periodo (por condiciones climáticas, acceso restringido,
# etc.), no que la especie estuviera ausente. Imputar 0 significaría afirmar
# que la especie fue buscada activamente y no se encontró, lo cual no está
# respaldado por el protocolo de monitoreo. Eliminar esas filas es la opción
# más honesta para no introducir sesgos en análisis de abundancia.
#
# R: 8. Para Crocodylus acutus (VU), un NA en junio (temporada de lluvias) es
# especialmente delicado: los cocodrilos pueden moverse a zonas distintas en
# esa época, por lo que un 0 imputado podría interpretarse como ausencia real
# de una especie amenazada. drop_na() es la opción más conservadora.

dataset_limpio <- manglares_4 |>
  drop_na(n_individuos)

nrow(dataset_limpio)   # entre 60 y 80 filas

# =============================================================================
# PARTE 6 — Verificar tipos de datos y exportar
# =============================================================================

dataset_limpio <- dataset_limpio |>
  mutate(
    estado_uicn = factor(estado_uicn, levels = c("LC", "NT", "VU", "EN", "CR")),
    grupo       = factor(grupo,       levels = c("Aves", "Mamiferos", "Reptiles")),
    mes         = factor(mes,         levels = c("Mar2024", "Jun2024",
                                                 "Sep2024", "Dic2024"))
  )

# Verificación final con glimpse
glimpse(dataset_limpio)

# Confirmar que las columnas son exactamente las requeridas, en ese orden
dataset_limpio <- dataset_limpio |>
  select(id_registro, grupo, especie, estado_uicn,
         mes, n_individuos, latitud, longitud, metodo_muestreo)

# Comprobaciones de la lista de verificación
all(names(dataset_limpio) == c("id_registro", "grupo", "especie", "estado_uicn",
                               "mes", "n_individuos", "latitud", "longitud",
                               "metodo_muestreo"))          # debe ser TRUE

nrow(distinct(dataset_limpio)) == nrow(dataset_limpio)      # sin duplicados → TRUE

sum(is.na(dataset_limpio$n_individuos)) == 0                # sin NAs → TRUE

# Exportar
write_csv(dataset_limpio, "apellido_datos_limpios.csv")

cat("Script finalizado sin errores.\n")
cat("Filas en dataset limpio:", nrow(dataset_limpio), "\n")
cat("Columnas:", ncol(dataset_limpio), "\n")

sessionInfo()