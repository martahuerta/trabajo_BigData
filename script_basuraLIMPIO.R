# ==============================================================================
# LIMPIEZA DE DATOS: brecha de género (pobreza, empleo, salarios, ingresos)
# Periodo de análisis: 2008-2025
# ==============================================================================
# Objetos que deja este script (los usan los gráficos):
#   INE:       pobreza_edad, pobreza_hogar_limpio, ingresos_ancho, empleo,
#              salarios_limpio
#   Eurostat:  df_pobreza_sexo_filtrado_UE_ESP, pobreza_empleo_ancho
#   Brechas:   brecha_total, brecha_edad, brecha_empleo, brecha_salarial_year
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
year_min <- 2008
year_max <- 2025
en_rango <- function(x) between(x, year_min, year_max)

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
  mutate(year = as.integer(periodo)) |>
  filter(en_rango(year)) |>
  select(tipo_de_hogar, year, valor) |>
  drop_na(valor)

# 4.3 Desigualdad de ingresos: Gini y S80/S20 (tabla 59970)
# Cada indicador va a su propia columna (tienen escalas distintas).
ingresos_ancho <- leer(rutas[["ingresos"]]) |>
  rename(indicador = 3) |>
  filter(indicador %in% c("Gini", "Desigualdad (S80/S20)")) |>   # sin alquiler imputado
  mutate(year = as.integer(periodo)) |>
  filter(en_rango(year), edad %in% edades_ok) |>
  select(sexo, edad, indicador, year, valor) |>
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
  mutate(year  = as.integer(periodo),
         sexo  = if_else(sexo == "Total", "Ambos sexos", sexo),
         decil = factor(decil, levels = c("Total", as.character(1:10)))) |>
  filter(en_rango(year)) |>
  select(jornada, sexo, decil, year, valor) |>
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
  select(geo, sex, year = TIME_PERIOD, grupo, values) |>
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
brecha_salarial_year <- salarios_limpio |>
  filter(jornada == "Total", decil == "Total", sexo %in% c("Hombres", "Mujeres")) |>
  select(year, sexo, valor) |>
  pivot_wider(names_from = sexo, values_from = valor) |>
  mutate(brecha_pct = (Hombres - Mujeres) / Hombres * 100)

# ==============================================================
# 8. COMPROBACIONES FINALES
# ==============================================================
# 8.1 Sin filas duplicadas
sin_duplicados(pobreza_edad,                    sexo, edad, periodo)
sin_duplicados(pobreza_hogar_limpio,            tipo_de_hogar, year)
sin_duplicados(ingresos_ancho,                  sexo, edad, year)
sin_duplicados(empleo,                          sexo, periodo)
sin_duplicados(salarios_limpio,                 jornada, sexo, decil, year)
sin_duplicados(df_pobreza_sexo_filtrado_UE_ESP, geo, sex, TIME_PERIOD)
sin_duplicados(pobreza_empleo_ancho,            geo, sex, year)

# 8.2 Rango de años y nº de filas de cada tabla
rango <- function(df, col) tibble(desde = min(df[[col]]), hasta = max(df[[col]]),
                                  filas = nrow(df))
bind_rows(
  pobreza_edad         = rango(pobreza_edad, "periodo"),
  pobreza_hogar_limpio = rango(pobreza_hogar_limpio, "year"),
  ingresos_ancho       = rango(ingresos_ancho, "year"),
  empleo               = rango(empleo, "periodo"),
  salarios_limpio      = rango(salarios_limpio, "year"),
  pobreza_UE_ESP       = rango(df_pobreza_sexo_filtrado_UE_ESP, "TIME_PERIOD"),
  pobreza_empleo       = rango(pobreza_empleo_ancho, "year"),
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



# ==============================================================

# ==============================================================



#GRAFICOS!!!!: 

# ==============================================================================
# GRÁFICOS g3, g6, g8 y g13: brecha de género 2008-2025
# ==============================================================================
# Ejecutar DESPUÉS del script de limpieza (apartados 0 a 9), en la misma sesión.
# Se puede pegar justo debajo de rm(df_pobreza, ...), sustituyendo todo lo que
# había desde "GRAFICOS!!!!" hasta el final.
# ==============================================================================

library(tidyverse)

# ------------------------------------------------------------------------------
# Comprobación: la limpieza se ha ejecutado
# ------------------------------------------------------------------------------
objetos_necesarios <- c("pobreza_hogar_limpio", "empleo",
                        "df_pobreza_sexo_filtrado_UE_ESP",
                        "brecha_total", "brecha_empleo", "brecha_salarial_year")
faltan <- objetos_necesarios[!map_lgl(objetos_necesarios, ~ exists(.x))]
if (length(faltan) > 0) {
  stop("Faltan objetos de la limpieza: ", paste(faltan, collapse = ", "),
       ". Ejecuta antes el script de limpieza completo.")
}

# ------------------------------------------------------------------------------
# Configuración común (una sola vez)
# ------------------------------------------------------------------------------
col_sexo <- c("Hombres" = "#1F77B4", "Mujeres" = "#C2185B")

theme_set(theme_minimal(base_size = 12) +
            theme(legend.position = "bottom",
                  plot.title = element_text(face = "bold")))

# ==============================================================================
# g3. Riesgo de pobreza por sexo: España y UE-27 (barras superpuestas)
# ==============================================================================
# Datos: pobreza general por sexo (Eurostat ilc_li02), no solo personas ocupadas.
df_g3 <- df_pobreza_sexo_filtrado_UE_ESP |>
  transmute(
    geo,
    TIME_PERIOD,
    values,
    sexo  = if_else(sex == "M", "Hombres", "Mujeres"),
    pais  = if_else(geo == "ES", "España", "UE-27"),
    serie = paste(pais, "-", sexo)
  )

df_es    <- df_g3 |> filter(geo == "ES")
df_ue    <- df_g3 |> filter(geo == "EU27_2020")
years_ue <- sort(unique(df_g3$TIME_PERIOD))

g3 <- ggplot() +
  # Barras exteriores: España
  geom_col(
    data = df_es,
    aes(x = TIME_PERIOD, y = values, fill = serie, group = sexo),
    position = position_dodge(width = 0.8),
    width = 0.72, alpha = 0.75
  ) +
  # Barras interiores: UE-27
  geom_col(
    data = df_ue,
    aes(x = TIME_PERIOD, y = values, fill = serie, group = sexo),
    position = position_dodge(width = 0.8),
    width = 0.42
  ) +
  # Valor de España (encima de la barra)
  geom_text(
    data = df_es,
    aes(x = TIME_PERIOD, y = values, label = sprintf("%.1f", values), group = sexo),
    position = position_dodge(width = 0.8),
    vjust = -0.35, size = 2.4, fontface = "bold", color = "#222222"
  ) +
  # Valor de la UE-27 (dentro de la barra interior)
  geom_text(
    data = df_ue,
    aes(x = TIME_PERIOD, y = values, label = sprintf("%.1f", values), group = sexo),
    position = position_dodge(width = 0.8),
    vjust = 1.45, size = 2.2, fontface = "bold", color = "white"
  ) +
  scale_fill_manual(
    values = c(
      "España - Hombres" = "#5DADE2",
      "UE-27 - Hombres"  = "#1B4F72",
      "España - Mujeres" = "#F1948A",
      "UE-27 - Mujeres"  = "#922B21"
    )
  ) +
  scale_x_continuous(breaks = years_ue) +
  scale_y_continuous(
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Riesgo de pobreza en personas empleadas por sexo: España y UE-27",
    x = NULL, y = "% de la población", fill = NULL,
    caption = "Fuente: Eurostat (ilc_li02). Umbral: 60 % de la mediana."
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

# ==============================================================================
# g6. Evolución del riesgo de pobreza por tipo de hogar
# ==============================================================================
g6 <- pobreza_hogar_limpio |>
  filter(tipo_de_hogar != "Total") |>
  drop_na(valor) |>
  ggplot(aes(x = year, y = valor, color = tipo_de_hogar, group = tipo_de_hogar)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = seq(2008, 2025, by = 1)) +
  scale_color_brewer(palette = "Dark2") +
  labs(
    title = "Evolución del riesgo de pobreza por tipo de hogar (2008–2025)",
    subtitle = "Porcentaje de la población en riesgo de pobreza según la composición del hogar",
    x = NULL, y = "% de la población", color = NULL,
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

# ==============================================================================
# g8. Tasa de empleo por sexo, con la brecha sombreada
# ==============================================================================
datos_g8 <- empleo |>
  filter(sexo %in% c("Hombres", "Mujeres"))

brecha_df <- brecha_empleo |>
  select(periodo, Hombres, Mujeres, brecha = brecha_pp)

year_ini <- min(datos_g8$periodo)     # 2008
year_fin <- max(datos_g8$periodo)     # 2023 (la serie del INE acaba ahí)

puntos_clave  <- datos_g8 |> filter(periodo %in% c(year_ini, 2013, year_fin))
etiquetas_fin <- datos_g8 |> filter(periodo == year_fin)

y_min <- floor(min(datos_g8$valor)) - 3
y_max <- ceiling(max(datos_g8$valor)) + 3

fila_2013 <- brecha_df |> filter(periodo == 2013)

g8 <- ggplot() +
  # 1. Área sombreada = brecha
  geom_ribbon(data = brecha_df,
              aes(x = periodo, ymin = Mujeres, ymax = Hombres),
              fill = "gray75", alpha = 0.25) +
  # 2. Hitos: crisis 2008 y COVID-19 2020
  geom_vline(xintercept = c(2008, 2020), linetype = "dashed",
             color = "gray60", linewidth = 0.5) +
  annotate("text", x = 2008.2, y = y_max - 0.5, label = "Crisis\n2008",
           hjust = 0, vjust = 1, size = 3, color = "gray40", lineheight = 0.9) +
  annotate("text", x = 2020.2, y = y_max - 0.5, label = "COVID-19",
           hjust = 0, vjust = 1, size = 3, color = "gray40") +
  # 3. Líneas y puntos
  geom_line(data = datos_g8,
            aes(x = periodo, y = valor, color = sexo, group = sexo),
            linewidth = 1.2) +
  geom_point(data = datos_g8,
             aes(x = periodo, y = valor, color = sexo),
             size = 2.2) +
  # 4. Números solo en años clave
  geom_text(data = puntos_clave,
            aes(x = periodo, y = valor, label = paste0(valor, "%"), color = sexo,
                vjust = ifelse(sexo == "Hombres", -1.1, 1.8)),
            size = 3.2, fontface = "bold", show.legend = FALSE) +
  # 5. Etiquetas directas al final (sustituyen la leyenda)
  geom_text(data = etiquetas_fin,
            aes(x = year_fin + 0.3, y = valor, label = sexo, color = sexo),
            hjust = 0, size = 3.8, fontface = "bold", show.legend = FALSE) +
  # 6. Brecha en el centro del área (2013)
  annotate("text", x = 2013, y = (fila_2013$Hombres + fila_2013$Mujeres) / 2,
           label = paste0("Brecha:\n", round(fila_2013$brecha, 1), " pp"),
           size = 3, color = "gray25", fontface = "italic", lineheight = 0.9) +
  scale_x_continuous(breaks = seq(year_ini, year_fin, by = 1),
                     limits = c(year_ini - 0.3, year_fin + 2)) +
  scale_y_continuous(limits = c(y_min, y_max),
                     labels = function(x) paste0(x, "%")) +
  scale_color_manual(values = col_sexo) +
  labs(
    title = paste0("Evolución de la tasa de empleo por sexo en España (",
                   year_ini, "–", year_fin, ")"),
    subtitle = "El área sombreada muestra la brecha de género en puntos porcentuales (pp)",
    x = NULL, y = NULL,
    caption = "Fuente: INE. Los datos de 2021-2023 son provisionales."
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

# ==============================================================================
# g13. Síntesis: ¿cuánto se han reducido las brechas de género?
# ==============================================================================
years_g13 <- c(2008, 2015, 2023)

sintesis <- brecha_total |>
  select(periodo, pobreza = brecha_pp) |>
  inner_join(brecha_empleo |> select(periodo, empleo = brecha_pp), by = "periodo") |>
  inner_join(brecha_salarial_year |> select(periodo = year, salarial = brecha_pct),
             by = "periodo")

stopifnot("Faltan años en 'sintesis' para g13" =
            all(years_g13 %in% sintesis$periodo))

comparativa_g13 <- sintesis |>
  filter(periodo %in% years_g13) |>
  pivot_longer(cols = c(salarial, empleo, pobreza),
               names_to = "indicador", values_to = "valor") |>
  mutate(
    year = factor(periodo, levels = years_g13),
    indicador = factor(
      indicador,
      levels = c("salarial", "empleo", "pobreza"),
      labels = c("Brecha salarial\n(%)",
                 "Brecha de empleo\n(Hombres − Mujeres, pp)",
                 "Brecha de pobreza\n(Mujeres − Hombres, pp)")
    )
  )

# Cambio total 2008 -> 2023. OJO: las columnas se llaman `2008` y `2023`;
# hay que usar comillas invertidas, si no R resta los números 2023 - 2008.
cambio_df <- comparativa_g13 |>
  filter(year %in% c("2008", "2023")) |>
  select(indicador, year, valor) |>
  pivot_wider(names_from = year, values_from = valor) |>
  mutate(
    diff = `2023` - `2008`,
    etiqueta_cambio = paste0(
      ifelse(diff > 0, "+", ""), round(diff, 1),
      ifelse(grepl("salarial", indicador), " pts", " pp")
    )
  )

alturas_df <- comparativa_g13 |>
  group_by(indicador) |>
  summarise(y_pos = max(valor) + 3.2, .groups = "drop")

cambio_df <- cambio_df |> left_join(alturas_df, by = "indicador")

# Escala Y calculada con los datos (antes estaba fija en -2,5 a 29)
y_lim_g13 <- c(min(0, min(comparativa_g13$valor)) - 2.5,
               max(cambio_df$y_pos) + 2)

# Nota al pie: solo menciona valores negativos de pobreza si existen
neg <- comparativa_g13 |>
  filter(grepl("pobreza", indicador), valor < 0)
nota_g13 <- if (nrow(neg) > 0) {
  paste0("Fuente: INE. En pobreza, el valor negativo de ",
         paste0(neg$periodo, " (", format(round(neg$valor, 1), decimal.mark = ","), " pp)",
                collapse = ", "),
         " indica mayor riesgo en hombres.")
} else {
  "Fuente: INE."
}

g13 <- ggplot(comparativa_g13, aes(x = indicador, y = valor, fill = year)) +
  geom_col(position = position_dodge(width = 0.78), width = 0.7, alpha = 0.95) +
  geom_hline(yintercept = 0, color = "gray35", linewidth = 0.6) +
  geom_text(
    aes(label = paste0(round(valor, 1), ifelse(grepl("salarial", indicador), "%", " pp")),
        vjust = ifelse(valor >= 0, -0.5, 1.4)),
    position = position_dodge(width = 0.78),
    size = 3.4, fontface = "bold", color = "gray20"
  ) +
  geom_label(
    data = cambio_df,
    aes(x = indicador, y = y_pos, label = paste0("2008→2023: ", etiqueta_cambio)),
    inherit.aes = FALSE,
    fill = "#F3E5F5", color = "#4A148C", fontface = "bold", size = 3.1,
    label.padding = unit(0.25, "lines")
  ) +
  scale_fill_manual(
    values = c("2008" = "#B0BEC5", "2015" = "#26A69A", "2023" = "#6A1B9A"),
    name = "Año"
  ) +
  scale_y_continuous(limits = y_lim_g13, expand = expansion(mult = c(0.02, 0.05))) +
  labs(
    title = "¿Cuánto se han reducido las brechas de género en España?",
    subtitle = "Evolución en tres momentos clave: 2008 (inicio), 2015 (punto medio) y 2023 (actual)",
    x = NULL, y = NULL,
    caption = nota_g13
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
# TODO LO DE LOS MAPAS AHORA SI!!!
# ==============================================================

# POBREZA POR CCAA (ECV, tabla 9963)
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


## MAPAS ====================================================================================================================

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


