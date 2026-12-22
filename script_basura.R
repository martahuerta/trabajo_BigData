library(tidyverse)
library(janitor)
library(eurostat)
library(dplyr)

# crear carpeta datos   
dir.create("datos", showWarnings = FALSE)




# DATOS INE ------------------------------------------------------------------------------------------------------
# descargar datos INE   <- ENLACES NO ESTAN BIEN

url_1  <- "https://www.ine.es/jaxiT3/Datos.htm?t=9958#_tabs-grafico"
mi_ruta_1 <- "./datos/riesgo_pobreza_edad_sexo.csv"
curl::curl_download(url = url_1, destfile = mi_ruta_1)

url_2 <- "https://www.ine.es/jaxiT3/Tabla.htm?t=9962&L=0"
mi_ruta_2 <- "./datos/riesgo_pobreza_tipo_hogar.csv"
curl::curl_download(url = url_2, destfile = mi_ruta_2)

url_3 <- "https://www.ine.es/jaxiT3/Tabla.htm?t=59970&L=0"
mi_ruta_3 <- "./datos/desigualdad_distrib_ingresos_edad_sexo.csv"
curl::curl_download(url = url_3, destfile = mi_ruta_3)

url_4 <- "https://www.ine.es/jaxiT3/Datos.htm?t=65298"
mi_ruta_4 <- "./datos/activos_nivel_formacion_sexo_CCAA.csv"
curl::curl_download(url = url_4, destfile = mi_ruta_4)


url_5 <- ""
mi_ruta_5 <- "./datos/salario_jornada_sexo_decil.csv"
curl::curl_download(url = url_5, destfile = mi_ruta_5)  

# crear de dfs

# df de riesgo de pobreza por edad y sexo
df_1 <- rio::import(
  file = mi_ruta_1,
  format = "csv",
  sep = ";",
  dec = ",",
  encoding = "UTF-8"
)

# df de riesgo de pobreza por tipo de hogar
df_2 <- rio::import(
  file = mi_ruta_2,
  format = "csv",
  sep = ";",
  dec = ",",
  encoding = "UTF-8"
)

# df de desigualdad de ingresos por edad y sexo
df_3 <- rio::import(
  file = mi_ruta_3,
  format = "csv",
  sep = ";",
  dec = ",",
  encoding = "UTF-8"
)

# df de actividad nivel de formacion por sexo y CCAA
df_4 <- rio::import(
  file = mi_ruta_4,
  format = "csv",
  sep = ";",
  dec = ",",
  encoding = "UTF-8"
)

# df de salario por jornada, sexo y decil
df_5 <- rio::import(
  file = mi_ruta_5,
  format = "csv",
  sep = ";",
  dec = ",",
  encoding = "UTF-8"
)




# DATOS EUROSTAT -------------------------------------------------------------------------------------------------
# importar datos desde paquete eurstat

# TASA DE RIESGO DE POBREZA UE27_2020 Y ESPAÑA
# 1. Descargar la tasa de riesgo de pobreza desglosada por sexo y edad
df_pobreza <- get_eurostat("ilc_li02", time_format = "num")

# 2. Filtrar: España y UE, porcentaje (PC), todas las edades (TOTAL), hombres (M) y mujeres (F)
df_pobreza_sexo_filtrado_UE_ESP <- df_pobreza %>%
  filter(
    geo %in% c("ES", "EU27_2020"),
    unit == "PC",
    age == "TOTAL",
    sex %in% c("M", "F")
  ) %>%
  select(geo, sex, TIME_PERIOD, values) %>%
  arrange(geo, TIME_PERIOD, sex)

# Ver los resultados más recientes
tail(df_pobreza_sexo_filtrado_UE_ESP, 10)

# POBREZA EN PERSONAS EMPLEADAS UE27-2020 Y ESP
# 1. Descargar los datos de pobreza en personas empleadas
df_pobreza_empleo <- get_eurostat("ilc_iw01", time_format = "num")

# 2. Filtrar: España y UE, porcentaje (PC), mayores de 18 años (Y_GE18), hombres (M) y mujeres (F)
df_pobreza_empleo_sexo_filtrado <- df_pobreza_empleo %>%
  filter(
    geo %in% c("ES", "EU27_2020"),
    unit == "PC",
    age == "Y_GE18",
    sex %in% c("M", "F")
  ) %>%
  select(geo, sex, TIME_PERIOD, values) %>%
  arrange(geo, TIME_PERIOD, sex)

# Ver los resultados más recientes
tail(df_pobreza_empleo_sexo_filtrado, 10)


####----------------------------------------------------------------

#CORRECCIÓN ENLACES Y LIMPIEZA DF (creo soy briz xd lol)

# ==============================================================
# 0. PAQUETES
# ==============================================================
library(tidyverse)   # dplyr, tidyr, ggplot2, readr, stringr...
library(janitor)     # clean_names(): nombres de columnas limpios

# ==============================================================
# 1. FUENTES Y RUTAS DE LOS ARCHIVOS
# ==============================================================
# Las tablas del INE se descargaron a mano desde INEbase
# (Descargar -> CSV separado por ;). Estas URLs son solo documentación:
fuentes <- c(
  pobreza_edad  = "https://www.ine.es/jaxiT3/Datos.htm?t=9958",
  pobreza_hogar = "https://www.ine.es/jaxiT3/Tabla.htm?t=9962&L=0",
  ingresos      = "https://www.ine.es/jaxiT3/Tabla.htm?t=59970&L=0",
  activos       = "https://www.ine.es/jaxiT3/Datos.htm?t=65298"
  # empleo y salarios: añade aquí la URL de la tabla del INE de la que salieron
)

# Nombres de los archivos que hay en la carpeta datos/
dir_datos <- "datos"
archivos <- c(
  pobreza_edad  = "riesgo_pobreza_edad_sexo_2.csv",
  pobreza_hogar = "riesgo_pobreza_tipo_hogar_2.csv",
  ingresos      = "desigualdad_distrib_ingresos_edad_sexo_2.csv",
  activos       = "activos_nivel_formacion_sexo_CCAA_2.csv",
  empleo        = "tasa_empleo_sexo_periodo.csv",
  salarios      = "salario_jornada_sexo_decil.csv"
)
rutas <- setNames(file.path(dir_datos, archivos), names(archivos))

# ==============================================================
# 2. COMPROBACIÓN: los archivos existen y NO son páginas web
# ==============================================================
stopifnot("Falta algún archivo en datos/" = all(file.exists(rutas)))

es_html <- function(ruta) {
  primeras <- readLines(ruta, n = 5, warn = FALSE, encoding = "UTF-8")
  any(str_detect(primeras, "<!DOCTYPE|<html|<script"))
}
html <- map_lgl(rutas, es_html)
if (any(html)) {
  stop("Estos archivos son HTML, no CSV: ", paste(names(rutas)[html], collapse = ", "))
}

# ==============================================================
# 3. FUNCIÓN DE LECTURA (común a todas las tablas)
# ==============================================================
# - Lee todo como texto para evitar que R interprete mal los números
# - Convierte "Total" (el dato) a número: coma decimal, punto de miles
# - Los ".." (dato no disponible) pasan a NA
loc <- locale(decimal_mark = ",", grouping_mark = ".", encoding = "UTF-8")

leer <- function(ruta) {
  read_delim(ruta, delim = ";", locale = loc,
             col_types = cols(.default = col_character()),
             show_col_types = FALSE) |>
    clean_names() |>
    mutate(valor = parse_number(total, na = c("", "..", "-"), locale = loc)) |>
    select(-total)
}

# ==============================================================
# 4. TABLAS DE LA ECV (pobreza e ingresos)
# ==============================================================
# 4.1 Riesgo de pobreza por edad y sexo (tabla 9958)
pobreza_edad <- leer(rutas[["pobreza_edad"]]) |>
  rename(indicador = 3) |>                       # la 3ª columna es el indicador
  filter(str_detect(indicador, "^Tasa de riesgo de pobreza \\(renta")) |>  # sin alquiler imputado
  mutate(periodo = as.integer(periodo)) |>
  select(sexo, edad, periodo, valor)

# 4.2 Riesgo de pobreza por tipo de hogar (tabla 9962). No tiene sexo.
pobreza_hogar <- leer(rutas[["pobreza_hogar"]]) |>
  rename(indicador = 2) |>
  filter(str_detect(indicador, "^Tasa de riesgo de pobreza \\(renta")) |>
  mutate(periodo = as.integer(periodo)) |>
  select(tipo_de_hogar, periodo, valor)

# 4.3 Desigualdad de ingresos: Gini y S80/S20 (tabla 59970)
ingresos <- leer(rutas[["ingresos"]]) |>
  rename(indicador = 3) |>
  filter(indicador %in% c("Gini", "Desigualdad (S80/S20)")) |>  # sin alquiler imputado
  mutate(periodo = as.integer(periodo)) |>
  select(sexo, edad, indicador, periodo, valor)

# ==============================================================
# 5. ACTIVOS POR FORMACIÓN, SEXO Y CCAA (tabla 65298, trimestral)
# ==============================================================
activos <- leer(rutas[["activos"]]) |>
  rename(ccaa = 2, formacion = 3) |>
  mutate(anio = as.integer(str_sub(periodo, 1, 4)),   # "2024T3" -> 2024
         ccaa = str_remove(ccaa, "^\\d+ "))            # quita el "01 " del principio

# Agregación trimestres -> año (media de los trimestres con dato)
activos_anual <- activos |>
  group_by(sexo, ccaa, formacion, anio) |>
  summarise(n_trim = sum(!is.na(valor)),               # trimestres con dato (va primero)
            valor  = mean(valor, na.rm = TRUE),
            .groups = "drop") |>
  mutate(valor = if_else(n_trim == 0, NA_real_, valor)) |>   # evita NaN
  filter(anio < 2026)                                  # 2026 está incompleto

# ==============================================================
# 6. EMPLEO Y SALARIOS
# ==============================================================
# 6.1 Tasa de empleo por sexo. Los años con asterisco se conservan marcados
#     (mira en INEbase qué significa el asterisco antes de interpretarlo)
empleo <- leer(rutas[["empleo"]]) |>
  mutate(provisional = str_detect(periodo, "\\*"),     # TRUE si el año lleva *
         periodo     = as.integer(str_remove(periodo, "\\*")),
         sexo        = if_else(sexo == "Total", "Ambos sexos", sexo))

# 6.2 Salario por jornada, sexo y decil
salarios <- leer(rutas[["salarios"]]) |>
  rename(jornada = tipo_de_jornada) |>
  mutate(periodo = as.integer(periodo),
         sexo    = if_else(sexo == "Total", "Ambos sexos", sexo))

# ==============================================================
# 7. TABLAS DERIVADAS: BRECHAS DE GÉNERO
# ==============================================================
# Tramos de edad sin solapes (para no mezclar "Menos de 18", "18 a 64", etc.)
tramos <- c("De 16 a 29 años", "De 30 a 44 años",
            "De 45 a 64 años", "65 y más años")

# 7.1 Brecha de pobreza (mujeres - hombres, en puntos porcentuales) por año
brecha_total <- pobreza_edad |>
  filter(edad == "Total", sexo %in% c("Hombres", "Mujeres")) |>
  select(periodo, sexo, valor) |>
  pivot_wider(names_from = sexo, values_from = valor) |>
  mutate(brecha_pp = Mujeres - Hombres,
         ratio     = Mujeres / Hombres)

# 7.2 Brecha de pobreza por tramo de edad y año
brecha_edad <- pobreza_edad |>
  filter(edad %in% tramos, sexo %in% c("Hombres", "Mujeres")) |>
  select(edad, periodo, sexo, valor) |>
  pivot_wider(names_from = sexo, values_from = valor) |>
  mutate(brecha_pp = Mujeres - Hombres,
         edad = factor(edad, levels = tramos))

# 7.3 Brecha de empleo (hombres - mujeres, en puntos)
brecha_empleo <- empleo |>
  filter(sexo %in% c("Hombres", "Mujeres")) |>
  select(periodo, sexo, valor, provisional) |>
  pivot_wider(names_from = sexo, values_from = valor) |>
  mutate(brecha_pp = Hombres - Mujeres)

# 7.4 Brecha salarial (% que ganan menos las mujeres que los hombres)
brecha_salarial <- salarios |>
  filter(jornada == "Total", decil == "Total",
         sexo %in% c("Hombres", "Mujeres")) |>
  select(periodo, sexo, valor) |>
  pivot_wider(names_from = sexo, values_from = valor) |>
  mutate(brecha_pct = (Hombres - Mujeres) / Hombres * 100)

# ==============================================================
# 8. COMPROBACIONES FINALES
# ==============================================================
glimpse(pobreza_edad)
glimpse(pobreza_hogar)
glimpse(ingresos)
glimpse(activos_anual)
glimpse(empleo)
glimpse(salarios)

print(brecha_total, n = Inf)                 # la brecha de 2025 debe ser 1,7
count(activos_anual, n_trim)                 # años con menos de 4 trimestres
filter(pobreza_hogar, is.na(valor))          # datos ".." en tipo de hogar

# ==============================================================
# 9. GUARDAR DATOS LIMPIOS (opcional, para reutilizarlos en el .qmd)
# ==============================================================
dir.create(file.path(dir_datos, "limpios"), showWarnings = FALSE)
saveRDS(list(pobreza_edad = pobreza_edad, pobreza_hogar = pobreza_hogar,
             ingresos = ingresos, activos_anual = activos_anual,
             empleo = empleo, salarios = salarios),
        file.path(dir_datos, "limpios", "datos_limpios.rds"))



# =================================================================================================================
# SOY MARTA #
# =================================================================================================================


library(readr)
write_csv(activos_anual, "activos_anual.csv")
getwd()

# voy a intentar arreglar el df "activos_anual" pq tiene 5040 obs 

activos_limpio <- activos_anual |>
  mutate(
    # etiquetas de formación más cortas y ordenadas
    formacion = recode(formacion,
                       "Estudios primarios incompletos" = "Primarios incompletos",
                       "Educación primaria" = "Primaria",
                       "Primera etapa de Educación Secundaria y similar" = "ESO",
                       "Segunda etapa de educación secundaria, con orientación general" = "Bachillerato",
                       "Segunda etapa de educación secundaria con orientación profesional (incluye educación postsecundaria no superior)" = "FP / postsecundaria",
                       "Educación superior" = "Superior"),
    formacion = factor(formacion, levels = c("Analfabetos", "Primarios incompletos",
                                             "Primaria", "ESO", "Bachillerato", "FP / postsecundaria", "Superior")),
    
    # nombres de CCAA más limpios
    ccaa = recode(ccaa,
                  "Asturias, Principado de" = "Asturias",
                  "Balears, Illes" = "Baleares",
                  "Madrid, Comunidad de" = "Madrid",
                  "Murcia, Región de" = "Murcia",
                  "Navarra, Comunidad Foral de" = "Navarra",
                  "Rioja, La" = "La Rioja"),
    
    # marca las filas poco fiables en vez de borrarlas
    fiable = n_trim == 4 & !is.na(valor)
  )

# Comprobaciones
glimpse(activos_limpio)
count(activos_limpio, fiable)   # debería dar 4.815 TRUE y 225 FALSE


# Solo datos fiables, separados por unidad de análisis
activos_nacional <- activos_limpio |> filter(fiable, ccaa == "Total Nacional", sexo != "Ambos sexos")
activos_por_ccaa <- activos_limpio |> filter(fiable, ccaa != "Total Nacional", sexo == "Ambos sexos")

# Versión con 4 niveles (se pueden sumar porque son porcentajes del mismo total)
activos_nivel <- activos_limpio |>
  mutate(nivel = fct_collapse(formacion,
                              "Básica o inferior" = c("Analfabetos", "Primarios incompletos", "Primaria", "ESO"),
                              "Media"             = c("Bachillerato", "FP / postsecundaria"),
                              "Superior"          = "Superior")) |>
  group_by(sexo, ccaa, nivel, anio) |>
  summarise(valor = sum(valor, na.rm = TRUE), .groups = "drop")    

# pasar activos_limpio a fromato ancho
activos_limpio_ancho <- activos_limpio |>
  select(-n_trim, -fiable) |>
  pivot_wider(names_from = anio, values_from = valor, names_prefix = "a")


# paso df "df_pobreza_sexo_filtrado" a formato ancho


write_csv(df_pobreza_sexo_filtrado_UE_ESP, "df_pobreza_sexo_filtrado_UE_ESP.csv")
getwd()    


df_pobreza |>
  filter(geo == "ES", sex == "F", TIME_PERIOD == 2025, unit == "PC", age == "TOTAL")        

df_pobreza |>
  filter(geo == "ES", sex == "F", TIME_PERIOD == 2025, unit == "PC", age == "TOTAL") |>
  label_eurostat()

# EXPORTAR DFS PARA CLAUDE 

library(readr)

dfs <- c("activos_limpio", "df_pobreza_empleo_sexo_filtrado",
         "empleo", "ingresos", "salarios", "pobreza_edad", "pobreza_hogar")

dir.create("para_claude", showWarnings = FALSE)

for (n in dfs) {
  write_csv(get(n), file.path("para_claude", paste0(n, ".csv")))
}

getwd()   # la carpeta "para_claude" está dentro de esta ruta




# limpieza "pobreza_hogar" ------------------------------------------------------------------------------------------


# la categoría "No consta" tiene datos sin sentido (ceros, un NA, un 59,6 de 
# golpe). Son hogares tan pocos que la cifra no es fiable. FUERA

pobreza_hogar_limpio <- pobreza_hogar |>
  filter(tipo_de_hogar != "No consta") |>
  rename(anio = periodo)

dim(pobreza_hogar_limpio)   # 126 filas


# limpieza "salarios" ------------------------------------------------------------------------------------------

# todo el año 2025 está vacío (99 NA). Además, decil es texto, así que R lo 
# ordena mal ("1", "10", "2"...). quito 2025 y convierto decil en categoría 
# ordenada (Total, 1, 2... 10). Los NA que quedan (sobre todo del decil 10 a 
# tiempo parcial) los dejo como están, porque rellenarlos con ceros falsearía los datos.

salarios_limpio <- salarios |>
  filter(periodo < 2025) |>
  rename(anio = periodo) |>
  mutate(decil = factor(decil, levels = c("Total", as.character(1:10))))

dim(salarios_limpio)   # 1881 filas


# limpieza "ingresos" ------------------------------------------------------------------------------------------

# a columna valor mezcla dos indicadores distintos: el Gini (entre 28 y 38) y el
# S80/S20 (entre 4 y 9). No se pueden comparar ni promediar juntos. cada 
# indicador a su propia columna con pivot_wider()

ingresos_ancho <- ingresos |>
  rename(anio = periodo) |>
  pivot_wider(names_from = indicador, values_from = valor) |>
  rename(S80_S20 = `Desigualdad (S80/S20)`)

dim(ingresos_ancho)   # 486 filas

# limpieza "pobreza_edad" ------------------------------------------------------------------------------------------

# para cada país, sexo y año hay 7 valores, porque Eurostat calcula la pobreza 
# de 7 formas distintas (media o mediana, y umbrales del 40 %, 50 %, 60 % o 
# 70 %).Qué hago: me quedo con una sola, la oficial: mediana y 60 %. Mantengo 
# España y UE27 para poder compararlos.

df_pobreza |>
  filter(geo == "ES", sex == "F", TIME_PERIOD == 2025, unit == "PC", age == "TOTAL") |>
  select(statinfo, rskpovth, values)

# la fila buena es la de 20.3

df_pobreza_sexo_filtrado_UE_ESP <- df_pobreza |>
  filter(
    geo %in% c("ES", "EU27_2020"),
    unit == "PC",
    age == "TOTAL",
    sex %in% c("M", "F"),
    statinfo == "CODIGO_MEDIANA",   # pon el código de la fila 20,3
    rskpovth == "CODIGO_60"         # pon el código de la fila 20,3
  ) |>
  select(geo, sex, TIME_PERIOD, values)

# Comprobación: debe salir vacío (sin duplicados)
df_pobreza_sexo_filtrado_UE_ESP |>
  summarise(n = n(), .by = c(geo, TIME_PERIOD, sex)) |>
  filter(n > 1)


# limpieza "pobreza_empleo_sexo_filtrado" ------------------------------------------------------------------------------------------

# desde 2009 hay 3 valores por país, sexo y año, es decir, 3 categorías 
# distintas, y se ha perdido la columna que las distingue. primero averiguo 
# cuál es esa columna. El siguiente código solo enseña las columnas que cambian 
# entre esas filas:
df_pobreza_empleo |>
  filter(geo == "ES", sex == "F", TIME_PERIOD == 2025) |>
  select(where(~ n_distinct(.x) > 1)) |>
  label_eurostat()

# Problema: varían la situación laboral y la edad, y se habían perdido
# Solución: crear grupos (ocupados 18-64, parados 18-64, jubilados)

# C1) Diccionarios para traducir códigos a texto
dic_w <- get_eurostat_dic("wstatus") |> rename(wstatus = code_name, wstatus_txt = full_name)
dic_a <- get_eurostat_dic("age")     |> rename(age = code_name, age_txt = full_name)

# C2) España y UE, con el texto de cada categoría
pobreza_empleo_etiq <- df_pobreza_empleo |>
  filter(geo %in% c("ES", "EU27_2020"), sex %in% c("M", "F"), unit == "PC") |>
  left_join(dic_w, by = "wstatus") |>
  left_join(dic_a, by = "age")

# C3) COMPROBACIÓN: qué combinaciones existen (mírala antes de seguir)
pobreza_empleo_etiq |>
  distinct(wstatus, wstatus_txt, age, age_txt) |>
  print(n = Inf)

# C4) Crear los grupos
pobreza_empleo_grupos <- pobreza_empleo_etiq |>
  mutate(grupo = case_when(
    str_detect(wstatus_txt, "^Employed")   & str_detect(age_txt, "18 to 64") ~ "Ocupados 18-64",
    str_detect(wstatus_txt, "^Unemployed") & str_detect(age_txt, "18 to 64") ~ "Parados 18-64",
    str_detect(wstatus_txt, "^Retired")                                      ~ "Jubilados",
    TRUE ~ NA_character_
  )) |>
  filter(!is.na(grupo)) |>
  select(geo, sex, TIME_PERIOD, grupo, values)

# C5) COMPROBACIÓN: deben salir los 3 grupos y ningún duplicado
count(pobreza_empleo_grupos, grupo)
pobreza_empleo_grupos |>
  summarise(n = n(), .by = c(geo, sex, TIME_PERIOD, grupo)) |>
  filter(n > 1)    # debe salir vacío

# C6) Formato ancho: un grupo por columna
pobreza_empleo_ancho <- pobreza_empleo_grupos |>
  rename(anio = TIME_PERIOD) |>
  pivot_wider(names_from = grupo, values_from = values)


# ==============================================================================
# LIMPIEZA DE DATOS: brecha de género (pobreza, empleo, salarios, ingresos)
# Periodo de análisis: 2008-2025
# ==============================================================================
# Objetos que deja este script (los usan los gráficos):
#   INE:       pobreza_edad, pobreza_hogar_limpio, ingresos_ancho, empleo,
#              salarios_limpio
#   Eurostat:  df_pobreza_sexo_filtrado_UE_ESP, pobreza_empleo_ancho
#   Brechas:   brecha_total, brecha_edad, brecha_empleo, brecha_salarial_anio
# ==============================================================================

# ==============================================================
# 0. PAQUETES
# ==============================================================
library(tidyverse)   # dplyr, tidyr, ggplot2, readr, stringr...
library(janitor)     # clean_names()
library(eurostat)    # get_eurostat(), get_eurostat_dic()

# ==============================================================
# 1. PARÁMETROS
# ==============================================================
anio_min <- 2008
anio_max <- 2025
en_rango <- function(x) between(x, anio_min, anio_max)

# Tramos de edad sin solapes (para no mezclar "Menos de 18", "18 a 64", etc.)
tramos <- c("De 16 a 29 años", "De 30 a 44 años",
            "De 45 a 64 años", "65 y más años")
edades_ok <- c("Total", tramos)   # únicas edades que se conservan

# Tablas del INE (descargadas a mano desde INEbase: Descargar -> CSV con ;).
# Estas URLs son solo documentación.
fuentes <- c(
  pobreza_edad  = "https://www.ine.es/jaxiT3/Datos.htm?t=9958",
  pobreza_hogar = "https://www.ine.es/jaxiT3/Tabla.htm?t=9962&L=0",
  ingresos      = "https://www.ine.es/jaxiT3/Tabla.htm?t=59970&L=0"
  # empleo y salarios: añadir aquí la URL de la tabla del INE de la que salieron
)

dir_datos <- "datos"
archivos <- c(
  pobreza_edad  = "riesgo_pobreza_edad_sexo_2.csv",
  pobreza_hogar = "riesgo_pobreza_tipo_hogar_2.csv",
  ingresos      = "desigualdad_distrib_ingresos_edad_sexo_2.csv",
  empleo        = "tasa_empleo_sexo_periodo.csv",
  salarios      = "salario_jornada_sexo_decil.csv"
)
rutas <- setNames(file.path(dir_datos, archivos), names(archivos))

# ==============================================================
# 2. COMPROBACIÓN: los archivos existen y NO son páginas web
# ==============================================================
stopifnot("Falta algún archivo en datos/" = all(file.exists(rutas)))

es_html <- function(ruta) {
  primeras <- readLines(ruta, n = 5, warn = FALSE, encoding = "UTF-8")
  any(str_detect(primeras, "<!DOCTYPE|<html|<script"))
}
html <- map_lgl(rutas, es_html)
if (any(html)) {
  stop("Estos archivos son HTML, no CSV: ", paste(names(rutas)[html], collapse = ", "))
}

# ==============================================================
# 3. FUNCIONES AUXILIARES
# ==============================================================
# Lectura común a todas las tablas del INE:
# - todo como texto, y la columna "Total" (el dato) se convierte a número
#   (coma decimal, punto de miles); ".." = dato no disponible -> NA
loc <- locale(decimal_mark = ",", grouping_mark = ".", encoding = "UTF-8")

leer <- function(ruta) {
  read_delim(ruta, delim = ";", locale = loc,
             col_types = cols(.default = col_character()),
             show_col_types = FALSE) |>
    clean_names() |>
    mutate(valor = parse_number(total, na = c("", "..", "-"), locale = loc)) |>
    select(-total)
}

# Para las comprobaciones: falla si hay filas repetidas en las claves
sin_duplicados <- function(df, ...) {
  n_dup <- df |> count(..., name = ".n") |> filter(.n > 1) |> nrow()
  stopifnot("Hay filas duplicadas" = n_dup == 0)
  invisible(df)
}

# ==============================================================
# 4. TABLAS DE LA ECV (INE): pobreza e ingresos
# ==============================================================
# 4.1 Riesgo de pobreza por edad y sexo (tabla 9958)
pobreza_edad <- leer(rutas[["pobreza_edad"]]) |>
  rename(indicador = 3) |>
  filter(str_detect(indicador, "^Tasa de riesgo de pobreza \\(renta")) |>  # sin alquiler imputado
  mutate(periodo = as.integer(periodo)) |>
  filter(en_rango(periodo), edad %in% edades_ok) |>
  select(sexo, edad, periodo, valor) |>
  drop_na(valor)

# 4.2 Riesgo de pobreza por tipo de hogar (tabla 9962). No tiene sexo.
# "No consta" se elimina: son tan pocos hogares que la cifra no es fiable.
pobreza_hogar_limpio <- leer(rutas[["pobreza_hogar"]]) |>
  rename(indicador = 2) |>
  filter(str_detect(indicador, "^Tasa de riesgo de pobreza \\(renta"),
         tipo_de_hogar != "No consta") |>
  mutate(anio = as.integer(periodo)) |>
  filter(en_rango(anio)) |>
  select(tipo_de_hogar, anio, valor) |>
  drop_na(valor)

# 4.3 Desigualdad de ingresos: Gini y S80/S20 (tabla 59970)
# Cada indicador va a su propia columna (tienen escalas distintas).
ingresos_ancho <- leer(rutas[["ingresos"]]) |>
  rename(indicador = 3) |>
  filter(indicador %in% c("Gini", "Desigualdad (S80/S20)")) |>   # sin alquiler imputado
  mutate(anio = as.integer(periodo)) |>
  filter(en_rango(anio), edad %in% edades_ok) |>
  select(sexo, edad, indicador, anio, valor) |>
  pivot_wider(names_from = indicador, values_from = valor) |>
  rename(S80_S20 = `Desigualdad (S80/S20)`) |>
  drop_na(Gini, S80_S20)

# ==============================================================
# 5. EMPLEO Y SALARIOS (INE)
# ==============================================================
# 5.1 Tasa de empleo por sexo. La serie termina en 2023; los años con
#     asterisco (2021-2023) se conservan marcados como provisionales.
empleo <- leer(rutas[["empleo"]]) |>
  mutate(provisional = str_detect(periodo, "\\*"),
         periodo     = as.integer(str_remove(periodo, "\\*")),
         sexo        = if_else(sexo == "Total", "Ambos sexos", sexo)) |>
  filter(en_rango(periodo)) |>
  select(sexo, periodo, valor, provisional) |>
  drop_na(valor)

# 5.2 Salario por jornada, sexo y decil. El año 2025 viene vacío y algunos
#     deciles (sobre todo el 10 a tiempo parcial) no tienen dato: esas filas
#     se eliminan al quitar los NA, así que la serie acaba en 2024.
#     Decil como factor ordenado (Total, 1, 2... 10).
salarios_limpio <- leer(rutas[["salarios"]]) |>
  rename(jornada = tipo_de_jornada) |>
  mutate(anio  = as.integer(periodo),
         sexo  = if_else(sexo == "Total", "Ambos sexos", sexo),
         decil = factor(decil, levels = c("Total", as.character(1:10)))) |>
  filter(en_rango(anio)) |>
  select(jornada, sexo, decil, anio, valor) |>
  drop_na(valor)

# ==============================================================
# 6. DATOS EUROSTAT
# ==============================================================
# 6.1 Riesgo de pobreza por sexo: España y UE-27 (ilc_li02)
df_pobreza <- get_eurostat("ilc_li02", time_format = "num")

# Eurostat da 7 cifras por país, sexo y año (media o mediana; umbrales 40, 50,
# 60 y 70 %). Nos quedamos con la oficial: mediana y 60 %. Los códigos se buscan
# en el diccionario para no escribirlos a mano.
codigo_eurostat <- function(df, columna, patron) {
  cand <- get_eurostat_dic(columna) |>
    filter(code_name %in% unique(df[[columna]]))
  hit <- cand |> filter(str_detect(full_name, regex(patron, ignore_case = TRUE)))
  if (nrow(hit) != 1) {
    print(cand, n = Inf)
    stop("No se identifica un único código para '", columna,
         "'. Elige el correcto a mano de la tabla de arriba.")
  }
  hit$code_name
}

cod_mediana <- codigo_eurostat(df_pobreza, "statinfo", "median")
cod_umbral <- "B_60"

df_pobreza_sexo_filtrado_UE_ESP <- df_pobreza |>
  filter(geo %in% c("ES", "EU27_2020"),
         unit == "PC",
         age == "TOTAL",
         sex %in% c("M", "F"),
         statinfo == cod_mediana,
         rskpovth == cod_umbral,
         en_rango(TIME_PERIOD)) |>
  select(geo, sex, TIME_PERIOD, values) |>
  drop_na(values) |>
  arrange(geo, TIME_PERIOD, sex)

# 6.2 Pobreza según situación laboral (ilc_iw01)
# Hay varias categorías de situación laboral y edad; se agrupan en 3 grupos.
df_pobreza_empleo <- get_eurostat("ilc_iw01", time_format = "num")

dic_w <- get_eurostat_dic("wstatus") |> rename(wstatus = code_name, wstatus_txt = full_name)
dic_a <- get_eurostat_dic("age")     |> rename(age = code_name, age_txt = full_name)

pobreza_empleo_ancho <- df_pobreza_empleo |>
  filter(geo %in% c("ES", "EU27_2020"), sex %in% c("M", "F"), unit == "PC",
         en_rango(TIME_PERIOD)) |>
  left_join(dic_w, by = "wstatus") |>
  left_join(dic_a, by = "age") |>
  mutate(grupo = case_when(
    str_detect(wstatus_txt, "^Employed")   & str_detect(age_txt, "18 to 64") ~ "Ocupados 18-64",
    str_detect(wstatus_txt, "^Unemployed") & str_detect(age_txt, "18 to 64") ~ "Parados 18-64",
    str_detect(wstatus_txt, "^Retired")                                      ~ "Jubilados",
    TRUE ~ NA_character_
  )) |>
  filter(!is.na(grupo)) |>
  select(geo, sex, anio = TIME_PERIOD, grupo, values) |>
  pivot_wider(names_from = grupo, values_from = values)

# ==============================================================
# 7. TABLAS DERIVADAS: BRECHAS DE GÉNERO
# ==============================================================
# 7.1 Brecha de pobreza (mujeres - hombres, puntos porcentuales) por año
brecha_total <- pobreza_edad |>
  filter(edad == "Total", sexo %in% c("Hombres", "Mujeres")) |>
  select(periodo, sexo, valor) |>
  pivot_wider(names_from = sexo, values_from = valor) |>
  mutate(brecha_pp = Mujeres - Hombres,
         ratio     = Mujeres / Hombres)

# 7.2 Brecha de pobreza por tramo de edad y año
brecha_edad <- pobreza_edad |>
  filter(edad %in% tramos, sexo %in% c("Hombres", "Mujeres")) |>
  select(edad, periodo, sexo, valor) |>
  pivot_wider(names_from = sexo, values_from = valor) |>
  mutate(brecha_pp = Mujeres - Hombres,
         edad = factor(edad, levels = tramos))

# 7.3 Brecha de empleo (hombres - mujeres, puntos)
brecha_empleo <- empleo |>
  filter(sexo %in% c("Hombres", "Mujeres")) |>
  select(periodo, sexo, valor, provisional) |>
  pivot_wider(names_from = sexo, values_from = valor) |>
  mutate(brecha_pp = Hombres - Mujeres)

# 7.4 Brecha salarial (% que ganan menos las mujeres que los hombres)
brecha_salarial_anio <- salarios_limpio |>
  filter(jornada == "Total", decil == "Total", sexo %in% c("Hombres", "Mujeres")) |>
  select(anio, sexo, valor) |>
  pivot_wider(names_from = sexo, values_from = valor) |>
  mutate(brecha_pct = (Hombres - Mujeres) / Hombres * 100)

# ==============================================================
# 8. COMPROBACIONES FINALES
# ==============================================================
# 8.1 Sin filas duplicadas
sin_duplicados(pobreza_edad,                    sexo, edad, periodo)
sin_duplicados(pobreza_hogar_limpio,            tipo_de_hogar, anio)
sin_duplicados(ingresos_ancho,                  sexo, edad, anio)
sin_duplicados(empleo,                          sexo, periodo)
sin_duplicados(salarios_limpio,                 jornada, sexo, decil, anio)
sin_duplicados(df_pobreza_sexo_filtrado_UE_ESP, geo, sex, TIME_PERIOD)
sin_duplicados(pobreza_empleo_ancho,            geo, sex, anio)

# 8.2 Rango de años y nº de filas de cada tabla
rango <- function(df, col) tibble(desde = min(df[[col]]), hasta = max(df[[col]]),
                                  filas = nrow(df))
bind_rows(
  pobreza_edad         = rango(pobreza_edad, "periodo"),
  pobreza_hogar_limpio = rango(pobreza_hogar_limpio, "anio"),
  ingresos_ancho       = rango(ingresos_ancho, "anio"),
  empleo               = rango(empleo, "periodo"),
  salarios_limpio      = rango(salarios_limpio, "anio"),
  pobreza_UE_ESP       = rango(df_pobreza_sexo_filtrado_UE_ESP, "TIME_PERIOD"),
  pobreza_empleo       = rango(pobreza_empleo_ancho, "anio"),
  .id = "tabla"
) |> print()

# Filas esperadas (calculadas sobre los CSV):
#   pobreza_edad 270 | pobreza_hogar_limpio 126 | ingresos_ancho 270 |
#   empleo 48 (2008-2023) | salarios_limpio 1637 (2008-2024)

# 8.3 Valores de referencia
print(brecha_total, n = Inf)             # la brecha de 2025 debe ser 1,7
df_pobreza_sexo_filtrado_UE_ESP |>
  filter(geo == "ES", sex == "F", TIME_PERIOD == 2025)   # debe salir 20,3

# ==============================================================
# 9. GUARDAR DATOS LIMPIOS
# ==============================================================


rm(df_pobreza, df_pobreza_empleo, dic_a, dic_w, loc)



###########################################
#GRAFICOS---------------------------------

col_sexo <- c("Hombres" = "#1F77B4", "Mujeres" = "#C2185B")
theme_set(theme_minimal(base_size = 12) +
            theme(legend.position = "bottom",
                  plot.title = element_text(face = "bold")))

# ---------- 3.1 Evolución pobreza por sexo ----------
g1 <- pobreza_edad |>
  filter(edad == "Total", sexo %in% c("Hombres", "Mujeres")) |>
  ggplot(aes(periodo, valor, color = sexo, group = sexo,
             text = paste0(sexo, " (", periodo, "): ", valor, " %"))) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_color_manual(values = col_sexo) +
  scale_x_continuous(breaks = scales::pretty_breaks()) +
  labs(title = "Tasa de riesgo de pobreza en España por sexo",
       x = NULL, y = "% de la población", color = NULL,
       caption = "Fuente: INE, ECV")

g1

# ---------- 3.1 Brecha en pp ----------
g2 <- brecha_total |>
  ggplot(aes(periodo, brecha_pp,
             text = paste0(periodo, ": ", round(brecha_pp, 1), " pp"))) +
  geom_col(fill = "#C2185B") +
  geom_hline(yintercept = 0) +
  scale_x_continuous(breaks = scales::pretty_breaks()) +
  labs(title = "Brecha de pobreza (mujeres - hombres)",
       x = NULL, y = "Puntos porcentuales", caption = "Fuente: INE, ECV")

g2

# ---------- 3.2 España vs UE ----------

# 3. Gráfico único g3 en una sola fila (años en el eje X, 4 colores)
g3 <- ggplot() +
  # Barras exteriores: España (detrás, una para Hombres y otra para Mujeres)
  geom_col(
    data = df_es,
    aes(x = TIME_PERIOD, y = values, fill = serie, group = sexo),
    position = position_dodge(width = 0.8),
    width = 0.72,
    alpha = 0.75
  ) +
  # Barras interiores: UE-27 (solapadas dentro de cada barra de sexo)
  geom_col(
    data = df_ue,
    aes(x = TIME_PERIOD, y = values, fill = serie, group = sexo),
    position = position_dodge(width = 0.8),
    width = 0.42
  ) +
  # Valor de España (encima de cada barra)
  geom_text(
    data = df_es,
    aes(x = TIME_PERIOD, y = values, label = sprintf("%.1f", values), group = sexo),
    position = position_dodge(width = 0.8),
    vjust = -0.35,
    size = 2.4,
    fontface = "bold",
    color = "#222222"
  ) +
  # Valor de la UE-27 (dentro de cada barra interior)
  geom_text(
    data = df_ue,
    aes(x = TIME_PERIOD, y = values, label = sprintf("%.1f", values), group = sexo),
    position = position_dodge(width = 0.8),
    vjust = 1.45,
    size = 2.2,
    fontface = "bold",
    color = "white"
  ) +
  scale_fill_manual(
    values = c(
      "España - Hombres" = "#5DADE2", # Azul claro
      "UE-27 - Hombres"  = "#1B4F72", # Azul oscuro
      "España - Mujeres" = "#F1948A", # Rojo/rosa claro
      "UE-27 - Mujeres"  = "#922B21"  # Rojo oscuro
    )
  ) +
  scale_x_continuous(breaks = sort(anios_ue)) +
  scale_y_continuous(
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Riesgo de pobreza en personas empleadas por sexo: España y UE-27",
    x = NULL,
    y = "% de la población",
    fill = NULL,
    caption = "Fuente: Eurostat (ilc_li02)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    axis.text.x = element_text(size = 9, face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )

g3

# --- 
g3 <- df_pobreza_empleo_sexo_filtrado |>
  mutate(sexo = recode(sex, "M" = "Hombres", "F" = "Mujeres"),
         territorio = recode(geo, "ES" = "España", "EU27_2020" = "UE-27")) |>
  ggplot(aes(TIME_PERIOD, values, color = sexo,
             text = paste0(sexo, " (", TIME_PERIOD, "): ", values, " %"))) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.5) +
  facet_wrap(~territorio) +
  scale_color_manual(values = col_sexo) +
  labs(title = "Riesgo de pobreza por sexo: España y UE-27",
       x = NULL, y = "% de la población", color = NULL,
       caption = "Fuente: Eurostat (ilc_li02)")

g3

# ---------- 4.1 Brecha por edad (líneas) ----------
g4 <- brecha_edad |>
  ggplot(aes(periodo, brecha_pp, color = edad, group = edad,
             text = paste0(edad, " (", periodo, "): ", round(brecha_pp, 1), " pp"))) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_color_brewer(palette = "Dark2") +
  scale_x_continuous(breaks = scales::pretty_breaks()) +
  labs(title = "Brecha de pobreza (mujeres - hombres) por edad",
       x = NULL, y = "Puntos porcentuales", color = NULL,
       caption = "Fuente: INE, ECV")

g4

# ---------- 4.1 Brecha por edad (mapa de calor, alternativa) ----------
g5 <- brecha_edad |>
  ggplot(aes(factor(periodo), edad, fill = brecha_pp)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(brecha_pp, 1)), size = 3) +
  scale_fill_gradient2(low = "#1F77B4", mid = "white", high = "#C2185B",
                       midpoint = 0, name = "Brecha (pp)") +
  labs(title = "Brecha de pobreza por edad y año", x = NULL, y = NULL,
       caption = "Fuente: INE, ECV")

g5

# ---------- 4.2 Hogares: ranking último año ----------
last_year <- max(pobreza_hogar_limpio$anio[!is.na(pobreza_hogar_limpio$valor)])

g6 <- pobreza_hogar_limpio |>
  filter(anio == last_year, tipo_de_hogar != "Total") |>
  drop_na(valor) |>
  ggplot(aes(x = reorder(tipo_de_hogar, valor), y = valor,
             text = paste0(tipo_de_hogar, ": ", valor, " %"))) +
  geom_col(fill = "#6A1B9A") +
  coord_flip() +
  labs(title = paste("Riesgo de pobreza por tipo de hogar,", last_year),
       x = NULL, y = "% de la población", caption = "Fuente: INE, ECV")


g6


# ----
library(ggplot2)
library(dplyr)
library(tidyr)

g6 <- pobreza_hogar_limpio |>
  filter(tipo_de_hogar != "Total") |>
  drop_na(valor) |>
  ggplot(aes(
    x = anio,
    y = valor,
    color = tipo_de_hogar,
    group = tipo_de_hogar,
    text = paste0(tipo_de_hogar, " (", anio, "): ", valor, " %")
  )) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2) +
  # Muestra todos los años de 2008 a 2025
  scale_x_continuous(breaks = seq(2008, 2025, by = 1)) +
  # Paleta de colores armoniosa y fácil de distinguir
  scale_color_brewer(palette = "Dark2") +
  labs(
    title = "Evolución del riesgo de pobreza por tipo de hogar (2008–2025)",
    subtitle = "Porcentaje de la población en riesgo de pobreza según la composición del hogar",
    x = NULL,
    y = "% de la población",
    color = NULL,
    caption = "Fuente: INE, ECV"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 13, margin = margin(b = 4)),
    plot.subtitle = element_text(color = "gray35", size = 10, margin = margin(b = 12)),
    plot.caption = element_text(color = "gray50", size = 8, margin = margin(t = 10)),
    legend.position = "bottom",
    legend.text = element_text(size = 8.5),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(linetype = "dashed", color = "gray88")
  ) +
  guides(color = guide_legend(nrow = 2, byrow = TRUE))

g6


# ---------- 4.2 Hogares: evolución de los 4 más vulnerables ----------
top4 <- pobreza_hogar_limpio |>
  filter(anio == last_year, tipo_de_hogar != "Total") |>
  slice_max(valor, n = 4) |>
  pull(tipo_de_hogar)

g7 <- pobreza_hogar_limpio |>
  filter(tipo_de_hogar %in% top4) |>
  ggplot(aes(anio, valor, color = tipo_de_hogar, group = tipo_de_hogar,
             text = paste0(tipo_de_hogar, " (", anio, "): ", valor, " %"))) +
  geom_line(linewidth = 1) +
  geom_point() +
  scale_color_brewer(palette = "Set1") +
  scale_x_continuous(breaks = scales::pretty_breaks()) +
  labs(title = "Evolución del riesgo de pobreza en los hogares más vulnerables",
       x = NULL, y = "% de la población", color = NULL,
       caption = "Fuente: INE, ECV")

g7

# ---------- 5.1 Tasa de empleo por sexo ----------
g8 <- empleo |>
  filter(sexo %in% c("Hombres", "Mujeres")) |>
  ggplot(aes(periodo, valor, color = sexo, group = sexo,
             text = paste0(sexo, " (", periodo, "): ", valor, " %"))) +
  geom_line(linewidth = 1) +
  geom_point(aes(shape = provisional), size = 2) +
  scale_color_manual(values = col_sexo) +
  scale_shape_manual(values = c("FALSE" = 16, "TRUE" = 1),
                     labels = c("Definitivo", "Provisional (*)"), name = NULL) +
  scale_x_continuous(breaks = scales::pretty_breaks()) +
  labs(title = "Tasa de empleo por sexo", x = NULL, y = "%", color = NULL,
       caption = "Fuente: INE")

g8


# ----
datos_g8 <- empleo |>
  filter(sexo %in% c("Hombres", "Mujeres"))

brecha_df <- datos_g8 |>
  select(periodo, sexo, valor) |>
  pivot_wider(names_from = sexo, values_from = valor) |>
  mutate(brecha = Hombres - Mujeres)

# Puntos clave donde sí queremos mostrar el número (inicio, mínimo 2013 y final)
puntos_clave <- datos_g8 |>
  filter(periodo %in% c(2006, 2013, 2023))

# Etiquetas directas al final (2023)
etiquetas_fin <- datos_g8 |>
  filter(periodo == 2023)

g8 <- ggplot() +
  # 1. Área sombreada que representa la brecha de género
  geom_ribbon(
    data = brecha_df,
    aes(x = periodo, ymin = Mujeres, ymax = Hombres),
    fill = "gray75", alpha = 0.25
  ) +
  # 2. Hitos históricos (Crisis 2008 y COVID-19 2020)
  geom_vline(xintercept = c(2008, 2020), linetype = "dashed", color = "gray60", linewidth = 0.5) +
  annotate("text", x = 2008.2, y = 66.5, label = "Crisis\n2008", hjust = 0, vjust = 1,
           size = 3, color = "gray40", lineheight = 0.9) +
  annotate("text", x = 2020.2, y = 66.5, label = "COVID-19", hjust = 0, vjust = 1,
           size = 3, color = "gray40") +
  # 3. Líneas y puntos principales
  geom_line(data = datos_g8, aes(x = periodo, y = valor, color = sexo, group = sexo),
            linewidth = 1.2) +
  geom_point(data = datos_g8, aes(x = periodo, y = valor, color = sexo),
             size = 2.2) +
  # 4. Números solo en 2006, 2013 y 2023
  geom_text(
    data = puntos_clave,
    aes(x = periodo, y = valor, label = paste0(valor, "%"), color = sexo,
        vjust = ifelse(sexo == "Hombres", -1.1, 1.8)),
    size = 3.2, fontface = "bold", show.legend = FALSE
  ) +
  # 5. Etiquetas directas al final de cada línea (sustituyen a la leyenda)
  geom_text(
    data = etiquetas_fin,
    aes(x = 2023.3, y = valor, label = sexo, color = sexo),
    hjust = 0, size = 3.8, fontface = "bold", show.legend = FALSE
  ) +
  # 6. Etiqueta en el centro del área para resaltar cuánto se redujo la brecha
  annotate(
    "text", x = 2013, y = 44.5,
    label = paste0("Brecha:\n", round(brecha_df$brecha[brecha_df$periodo == 2013], 1), " pp"),
    size = 3, color = "gray35", fontface = "italic", lineheight = 0.9
  ) +
  # Escalas y margen derecho extra para que quepan "Hombres" y "Mujeres"
  scale_x_continuous(breaks = seq(2006, 2023, by = 1), limits = c(2005.7, 2025.2)) +
  scale_y_continuous(limits = c(37, 68), labels = function(x) paste0(x, "%")) +
  scale_color_manual(values = col_sexo) +
  labs(
    title = "Evolución de la tasa de empleo por sexo en España (2006–2023)",
    subtitle = "El área sombreada muestra la brecha de género en puntos porcentuales (pp)",
    x = NULL,
    y = NULL,
    caption = "Fuente: INE"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 13.5, margin = margin(b = 4)),
    plot.subtitle = element_text(color = "gray35", size = 10, margin = margin(b = 14)),
    plot.caption = element_text(color = "gray50", size = 8.5, margin = margin(t = 10)),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )

g8

# ---------- 5.1 Brecha de empleo ----------
g9 <- brecha_empleo |>
  ggplot(aes(periodo, brecha_pp,
             text = paste0(periodo, ": ", round(brecha_pp, 1), " pp"))) +
  geom_col(fill = "#1F77B4") +
  scale_x_continuous(breaks = scales::pretty_breaks()) +
  labs(title = "Brecha de empleo (hombres - mujeres)",
       x = NULL, y = "Puntos porcentuales", caption = "Fuente: INE")

g9

# ---------- 5.1 Activos por formación y sexo ----------
year_act <- max(activos_nacional$anio)

activos_nacional |>
  filter(anio == year_act) |>
  ggplot(aes(sexo, valor, fill = formacion)) +
  geom_col(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_brewer(palette = "Purples") +
  labs(title = paste("Población activa por nivel de formación,", year_act),
       x = NULL, y = NULL, fill = NULL, caption = "Fuente: INE, EPA")

# ---------- 5.2 Pobreza según situación laboral ----------
datos_sit <- pobreza_empleo_ancho |>
  pivot_longer(c("Ocupados 18-64", "Parados 18-64", "Jubilados"),
               names_to = "grupo", values_to = "valor") |>
  drop_na(valor) |>
  mutate(sexo = recode(sex, "M" = "Hombres", "F" = "Mujeres"),
         territorio = recode(geo, "ES" = "España", "EU27_2020" = "UE-27"),
         grupo = factor(grupo, levels = c("Ocupados 18-64", "Parados 18-64",
                                          "Jubilados")))
anio_sit <- max(datos_sit$anio)

datos_sit |>
  filter(anio == anio_sit) |>
  ggplot(aes(grupo, valor, fill = sexo)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = round(valor, 1)),
            position = position_dodge(width = 0.9), vjust = -0.4, size = 3) +
  facet_wrap(~territorio) +
  scale_fill_manual(values = col_sexo) +
  labs(title = paste("Riesgo de pobreza según situación laboral,", anio_sit),
       x = NULL, y = "%", fill = NULL, caption = "Fuente: Eurostat (ilc_iw01)")

# ---------- 5.3 Brecha salarial por decil ----------
year_sal <- max(salarios_limpio$anio[!is.na(salarios_limpio$valor)])

brecha_decil <- salarios_limpio |>
  filter(jornada == "Total", decil != "Total", anio == year_sal,
         sexo %in% c("Hombres", "Mujeres")) |>
  select(decil, sexo, valor) |>
  pivot_wider(names_from = sexo, values_from = valor) |>
  mutate(brecha_pct = (Hombres - Mujeres) / Hombres * 100)

g10 <- brecha_decil |>
  ggplot(aes(decil, brecha_pct,
             text = paste0("Decil ", decil, ": ", round(brecha_pct, 1), " %"))) +
  geom_col(fill = "#C2185B") +
  geom_hline(yintercept = 0) +
  labs(title = paste("Brecha salarial por decil,", year_sal),
       x = "Decil salarial", y = "% que ganan menos las mujeres",
       caption = "Fuente: INE")

g10

# ---------- 5.3 Brecha salarial total ----------
brecha_salarial_anio <- salarios_limpio |>
  filter(jornada == "Total", decil == "Total",
         sexo %in% c("Hombres", "Mujeres")) |>
  select(anio, sexo, valor) |>
  pivot_wider(names_from = sexo, values_from = valor) |>
  mutate(brecha_pct = (Hombres - Mujeres) / Hombres * 100)

g11 <- brecha_salarial_anio |>
  ggplot(aes(anio, brecha_pct,
             text = paste0(anio, ": ", round(brecha_pct, 1), " %"))) +
  geom_line(linewidth = 1, color = "#C2185B") +
  geom_point(size = 2, color = "#C2185B") +
  scale_x_continuous(breaks = scales::pretty_breaks()) +
  labs(title = "Brecha salarial de género", x = NULL,
       y = "% que ganan menos las mujeres", caption = "Fuente: INE")

g11

# ---------- 5.4 Gini y S80/S20 por sexo ----------
g12 <- ingresos_ancho |>
  filter(edad == "Total", sexo %in% c("Hombres", "Mujeres")) |>
  pivot_longer(c(Gini, S80_S20), names_to = "indicador", values_to = "valor") |>
  ggplot(aes(anio, valor, color = sexo, group = sexo,
             text = paste0(sexo, " (", anio, "): ", valor))) +
  geom_line(linewidth = 1) +
  geom_point() +
  facet_wrap(~indicador, scales = "free_y") +
  scale_color_manual(values = col_sexo) +
  scale_x_continuous(breaks = scales::pretty_breaks()) +
  labs(title = "Desigualdad de ingresos por sexo", x = NULL, y = NULL,
       color = NULL, caption = "Fuente: INE, ECV")

g12

# ---------- 6. Mapa CCAA ----------
library(sf)
library(giscoR)

ccaa_geo <- gisco_get_nuts(country = "ES", nuts_level = 2, year = "2021",
                           resolution = "20") |>
  select(NUTS_ID, geometry)

codigos <- tribble(
  ~patron,                 ~NUTS_ID,
  "^Galicia",              "ES11",
  "^Asturias",             "ES12",
  "^Cantabria",            "ES13",
  "^Pais Vasco",           "ES21",
  "^Navarra",              "ES22",
  "^La Rioja",             "ES23",
  "^Aragon",               "ES24",
  "^Madrid",               "ES30",
  "^Castilla y Leon",      "ES41",
  "^Castilla La Mancha",   "ES42",
  "^Extremadura",          "ES43",
  "^Catalunya",            "ES51",
  "^Pais Valencia",        "ES52",
  "^Baleares",             "ES53",
  "^Andalucia",            "ES61",
  "^Murcia",               "ES62",
  "^Ceuta",                "ES63",
  "^Melilla",              "ES64",
  "^Canarias",             "ES70"
)

asigna_nuts <- function(x) {
  map_chr(x, \(n) {
    hit <- codigos$NUTS_ID[str_detect(n, regex(codigos$patron, ignore_case = TRUE))]
    if (length(hit) == 0) NA_character_ else hit[1]
  })
}

year_mapa <- max(activos_por_ccaa$anio)

datos_mapa <- activos_por_ccaa |>
  filter(anio == year_mapa, formacion == "Superior") |>
  mutate(NUTS_ID = asigna_nuts(ccaa))

filter(datos_mapa, is.na(NUTS_ID))   # debe salir vacío

mapa <- ccaa_geo |> left_join(datos_mapa, by = "NUTS_ID")

ggplot(mapa) +
  geom_sf(aes(fill = valor), color = "white", linewidth = 0.2) +
  scale_fill_viridis_c(option = "magma", direction = -1, name = NULL) +
  coord_sf(xlim = c(-10, 4.5), ylim = c(35.5, 44)) +
  labs(title = paste("Activos con formación superior por CCAA,", year_mapa),
       caption = "Fuente: INE, EPA. Canarias no aparece en el recuadro.") +
  theme_void() +
  theme(legend.position = "right", plot.title = element_text(face = "bold"))

# ---------- 7. Síntesis: brechas conjuntas ----------
sintesis <- brecha_total |>
  select(periodo, pobreza = brecha_pp) |>
  inner_join(brecha_empleo |> select(periodo, empleo = brecha_pp), by = "periodo") |>
  inner_join(brecha_salarial_anio |> select(periodo = anio, salarial = brecha_pct),
             by = "periodo")

g13 <- sintesis |>
  ggplot(aes(empleo, pobreza, label = periodo,
             text = paste0(periodo, "\nBrecha empleo: ", round(empleo, 1),
                           " pp\nBrecha pobreza: ", round(pobreza, 1), " pp"))) +
  geom_smooth(aes(group = 1), method = "lm", se = FALSE,
              color = "grey50", linetype = "dashed") +
  geom_point(size = 3, color = "#6A1B9A") +
  labs(title = "Brecha de empleo y brecha de pobreza",
       x = "Brecha de empleo (hombres - mujeres, pp)",
       y = "Brecha de pobreza (mujeres - hombres, pp)",
       caption = "Cada punto es un año. Fuente: INE")


g13

# ----

sintesis <- brecha_total |>
  select(periodo, pobreza = brecha_pp) |>
  inner_join(brecha_empleo |> select(periodo, empleo = brecha_pp), by = "periodo") |>
  inner_join(brecha_salarial_anio |> select(periodo = anio, salarial = brecha_pct),
             by = "periodo")

# 1. Preparamos el resumen comparativo: 2008, 2015 y 2023
comparativa_g13 <- sintesis |>
  filter(periodo %in% c(2008, 2015, 2023)) |>
  pivot_longer(
    cols = c(salarial, empleo, pobreza),
    names_to = "indicador",
    values_to = "valor"
  ) |>
  mutate(
    anio = factor(periodo, levels = c(2008, 2015, 2023)),
    indicador = factor(
      indicador,
      levels = c("salarial", "empleo", "pobreza"),
      labels = c(
        "Brecha salarial\n(%)",
        "Brecha de empleo\n(Hombres − Mujeres, pp)",
        "Brecha de pobreza\n(Mujeres − Hombres, pp)"
      )
    )
  )

# Calculamos el cambio total (2008 -> 2023) para la etiqueta superior
cambio_df <- comparativa_g13 |>
  filter(anio %in% c("2008", "2023")) |>
  select(indicador, anio, valor) |>
  pivot_wider(names_from = anio, values_from = valor) |>
  mutate(
    diff = `2023` - `2008`,
    etiqueta_cambio = paste0(
      ifelse(diff > 0, "+", ""), round(diff, 1),
      ifelse(grepl("salarial", indicador), " pts", " pp")
    )
  )

# Altura de la etiqueta superior considerando el máximo de los 3 años
alturas_df <- comparativa_g13 |>
  group_by(indicador) |>
  summarise(y_pos = max(valor) + 3.2, .groups = "drop")

cambio_df <- cambio_df |>
  left_join(alturas_df, by = "indicador")

# 2. Gráfico g13 con 3 años (2008, 2015 y 2023)
g13 <- ggplot(comparativa_g13, aes(x = indicador, y = valor, fill = anio)) +
  geom_col(position = position_dodge(width = 0.78), width = 0.7, alpha = 0.95) +
  # Línea de referencia en 0 para destacar visualmente el valor negativo de 2015 en pobreza
  geom_hline(yintercept = 0, color = "gray35", linewidth = 0.6) +
  # Valor exacto encima de las barras positivas y debajo de las negativas
  geom_text(
    aes(
      label = paste0(round(valor, 1), ifelse(grepl("salarial", indicador), "%", " pp")),
      vjust = ifelse(valor >= 0, -0.5, 1.4)
    ),
    position = position_dodge(width = 0.78),
    size = 3.4, fontface = "bold", color = "gray20"
  ) +
  # Etiqueta con el cambio global entre 2008 y 2023
  geom_label(
    data = cambio_df,
    aes(x = indicador, y = y_pos, label = paste0("2008→2023: ", etiqueta_cambio)),
    inherit.aes = FALSE,
    fill = "#F3E5F5", color = "#4A148C", fontface = "bold", size = 3.1,
    label.padding = unit(0.25, "lines")
  ) +
  # Paleta de 3 tonos: gris (2008), azul/verde intermedio (2015) y morado protagonista (2023)
  scale_fill_manual(
    values = c("2008" = "#B0BEC5", "2015" = "#26A69A", "2023" = "#6A1B9A"),
    name = "Año"
  ) +
  scale_y_continuous(limits = c(-2.5, 29), expand = expansion(mult = c(0.02, 0.05))) +
  labs(
    title = "¿Cuánto se han reducido las brechas de género en España?",
    subtitle = "Evolución en tres momentos clave: 2008 (inicio), 2015 (punto medio) y 2023 (actual)",
    x = NULL,
    y = NULL,
    caption = "Fuente: INE. En pobreza, el valor negativo de 2015 (-0,7 pp) indica mayor riesgo en hombres."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14.5, margin = margin(b = 4)),
    plot.subtitle = element_text(color = "gray35", size = 10.5, margin = margin(b = 14)),
    plot.caption = element_text(color = "gray50", size = 8.5, margin = margin(t = 12)),
    legend.position = "top",
    legend.justification = "left",
    axis.text.x = element_text(face = "bold", size = 10.5, color = "gray20"),
    axis.text.y = element_blank(),
    panel.grid.major.y = element_line(color = "gray90", linetype = "dashed"),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )

g13


# ==============================================================
# 4.4 POBREZA POR CCAA (ECV, tabla 9963)
# ==============================================================

# Descarga manual:
# https://www.ine.es/jaxiT3/Tabla.htm?t=9963
# Descargar como CSV separado por ; y guardar en datos/

library(tidyverse)
library(janitor)

loc <- locale(decimal_mark = ",", grouping_mark = ".", encoding = "UTF-8")

leer <- function(ruta) {
  read_delim(ruta, delim = ";", locale = loc,
             col_types = cols(.default = col_character()),
             show_col_types = FALSE) |>
    clean_names() |>
    mutate(valor = parse_number(total, na = c("", "..", "-"), locale = loc)) |>
    select(-total)
}

ruta_ccaa <- file.path("datos", "riesgo_pobreza_CCAA.csv")

stopifnot(
  "Falta datos/riesgo_pobreza_ccaa.csv" = file.exists(ruta_ccaa)
)


raw_ccaa <- leer(ruta_ccaa)

glimpse(raw_ccaa)


# ---------- LIMPIEZA DE DATOS ----------

# Identificamos las columnas por su contenido
col_ccaa <- names(raw_ccaa)[
  map_lgl(raw_ccaa, ~ any(str_detect(as.character(.x), "Andaluc"), na.rm = TRUE))
][1]

col_ind <- names(raw_ccaa)[
  map_lgl(raw_ccaa, ~ any(str_detect(as.character(.x),
                                     "^Tasa de riesgo de pobreza"), na.rm = TRUE))
][1]

stopifnot(
  "No encuentro la columna de CCAA" = !is.na(col_ccaa),
  "No encuentro la columna del indicador" = !is.na(col_ind)
)

df_pobreza_CCAA <- raw_ccaa |>
  rename(ccaa = all_of(col_ccaa), indicador = all_of(col_ind)) |>
  filter(str_detect(indicador, "^Tasa de riesgo de pobreza \\(renta")) |>
  mutate(periodo = as.integer(periodo),
         ccaa = str_remove(ccaa, "^\\d+ "),
         ccaa = recode(ccaa,
                       "Asturias, Principado de"     = "Asturias",
                       "Balears, Illes"              = "Baleares",
                       "Madrid, Comunidad de"        = "Madrid",
                       "Murcia, Región de"           = "Murcia",
                       "Navarra, Comunidad Foral de" = "Navarra",
                       "Rioja, La"                   = "La Rioja")) |>
  filter(ccaa != "Total Nacional") |>
  select(ccaa, indicador, periodo, valor)

distinct(df_pobreza_CCAA, indicador)   # debe salir UN solo indicador


# 2) Nombres y códigos de las CCAA
fs::dir_create("./cache_mapas")
mapSpain::esp_set_cache_dir("./cache_mapas", verbose = FALSE)

nombres_ccaa <- mapSpain::esp_codelist |>
  distinct(codauto, ccaa = ine.ccaa.name) |>
  mutate(ccaa = recode(ccaa,
                       "Asturias, Principado de"     = "Asturias",
                       "Balears, Illes"              = "Baleares",
                       "Madrid, Comunidad de"        = "Madrid",
                       "Murcia, Región de"           = "Murcia",
                       "Navarra, Comunidad Foral de" = "Navarra",
                       "Rioja, La"                   = "La Rioja"))

# 3) Último año, datos y geometrías
year_pob <- df_pobreza_CCAA |> drop_na(valor) |> pull(periodo) |> max()

datos_pob <- df_pobreza_CCAA |>
  filter(periodo == year_pob) |>
  left_join(nombres_ccaa, by = "ccaa")

filter(datos_pob, is.na(codauto))      # debe salir vacío

geo_pob <- mapSpain::esp_get_ccaa(moveCAN = TRUE, epsg = 4326) |>
  select(codauto) |>
  left_join(datos_pob |> select(codauto, ccaa, valor), by = "codauto")


# ===========================================================================================================================
## MAPAS ====================================================================================================================
# ===========================================================================================================================

# OPCION 1

library(tmap)
tmap_mode("view")

mapa_pobreza_i <- tm_shape(geo_pob) +
  tm_polygons(fill = "valor",
              fill.scale = tm_scale_continuous(values = "brewer.pu_rd"),
              fill.legend = tm_legend(title = "% de población"),
              col = "white", lwd = 0.5,
              id = "ccaa",                                    # lo que sale al pasar el ratón
              popup = tm_popup(vars = c("Riesgo de pobreza" = "valor"),
                               format = tm_label_format(digits = 1, suffix = " %"))) +
  tm_title(paste("Tasa de riesgo de pobreza por CCAA,", year_pob)) +
  tm_credits("INE, ECV") 

mapa_pobreza_i

tmap_mode("plot")   # vuelve a los mapas estáticos




# OPCION 2

library(leaflet)

geo_pob_real <- mapSpain::esp_get_ccaa(moveCAN = FALSE, epsg = 4326) |>
  select(codauto) |>
  left_join(datos_pob |> select(codauto, ccaa, valor), by = "codauto")

paleta <- colorNumeric("Purples", domain = geo_pob_real$valor)

lf_pobreza <- leaflet(data = geo_pob_real) |>
  addProviderTiles("Esri.WorldStreetMap") |>
  setView(lng = -3.7, lat = 40, zoom = 5) |>
  addPolygons(fillColor = ~ paleta(valor), fillOpacity = 0.8,
              color = "white", weight = 1,
              label = ~ paste0(ccaa, ": ", round(valor, 1), " %")) |>   # al pasar el ratón
  addLegend(pal = paleta, values = ~ valor, title = "% de población",
            position = "bottomright")

lf_pobreza


# OPCION 3
g_mapa_pobreza_valores <- ggplot(geo_pob) +
  geom_sf(aes(fill = valor), color = "white", linewidth = 0.2) +
  geom_sf(data = mapSpain::esp_get_can_box(epsg = 4326), color = "grey50") +
  geom_sf_text(aes(label = round(valor, 1),
                   color = valor > median(valor, na.rm = TRUE)),
               size = 2.8, fontface = "bold") +
  scale_color_manual(values = c("TRUE" = "white", "FALSE" = "black"), guide = "none") +
  scale_fill_viridis_c(option = "rocket", direction = -1, name = "% de población") +
  labs(title = paste("Tasa de riesgo de pobreza por CCAA,", year_pob),
       subtitle = "Canarias desplazada para encajar en el mapa",
       caption = "Fuente: INE, ECV") +
  theme_void() +
  theme(legend.position = "right", plot.title = element_text(face = "bold"))

g_mapa_pobreza_valores

