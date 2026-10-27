
# libraries ---------------------------------------------------------------


library(tidyverse)   # Conjunto de librerías para manipulación y visualización de datos
library(plotly)      # Gráficos interactivos
library(lubridate)   # Manipular fechas y horas fácilmente
library(showtext)    # Usar fuentes externas (Google Fonts, TTF) en gráficos  
library(readxl)
library(leaflet)


# Ruta donde se encuentran los archivos a leer
origin_folder <- "data/csv/raw/"

# Ruta completa de cada archivo dentro de la carpeta 
csv_paths <- list.files(path = origin_folder,
                        pattern = ".csv",
                        full.names = TRUE) 


# import_data -------------------------------------------------------------



importar_rg <- function(path) {
  
  raw <- read.csv(path, skip = 1)
  
  # Detectar columnas importantes
  col_fecha <- names(raw)[grepl("Date", 
                                names(raw), 
                                ignore.case = TRUE)]
  col_temp  <- names(raw)[grepl("Temp", 
                                names(raw), 
                                ignore.case = TRUE)]
  col_event <- names(raw)[grepl("Event", 
                                names(raw), 
                                ignore.case = TRUE)]
  col_host  <- names(raw)[grepl("Host", 
                                names(raw), 
                                ignore.case = TRUE)]
  
  # Eliminar filas innecesarias
  host_clean <- raw[[col_host]] %>%
    as.character() %>%
    trimws() %>%
    tolower()
  
  corte <- which(host_clean == "registered")
  
  if (length(corte) > 0) {
    raw <- raw[1:(corte[1] - 1), ]
  }
  
  df <- raw %>%
    select(
      Fecha_Hora = !!sym(col_fecha),
      Temperatura_Celcius = !!sym(col_temp),
      Evento = !!sym(col_event)
    ) %>%
    mutate(
      Fecha_Hora = mdy_hms(
        Fecha_Hora,
        tz = "America/Guayaquil"
      ),
      Lluvia = case_when(
        Evento == 0 ~ 0,
        Evento > 0  ~ 0.254,
        TRUE ~ NA_real_
      ),
      Fecha = as_date(Fecha_Hora),
      Hora = hms::as_hms(Fecha_Hora)
    ) %>%
    mutate(
      Origen = tools::file_path_sans_ext(basename(path)),
      Sitio = str_split(Origen, "_") %>% map_chr(3)
    )
  
  return(df)
}

comarca <- map_dfr(csv_paths, importar_rg, .id = "archivo") 


estaciones <- read_excel("data/metadata_estaciones.xlsx",
                         sheet = "estaciones")

# rename_variables --------------------------------------------------------


comarca <- comarca |> 
  mutate(
    Sitio = recode(
      Sitio,
      "LLANO" = "Llano Bonito",
      "PIRO" = "El Piro 2",
      "CABUYA" = "Cabuya",
      "CABIMO" = "El Cabimo",
      "PIEDRA" = "Piedra Grande"
    ),
    Origen = as.factor(Origen),
    Sitio = factor(
      Sitio,
      levels = c(
        "El Piro 2",
        "El Cabimo",
        "Cabuya",
        "Llano Bonito",
        "Piedra Grande"
      )
    )
  )


# export_data -------------------------------------------------------------


write_csv(
  comarca,
  "data/csv/Rainfall_Comarca_Merge.csv"
)



# precipitation_daily -----------------------------------------------------


precipitacion <- comarca |>  
  select(Fecha_Hora, Fecha, Hora, Sitio, Lluvia)


precipitacion_diaria <- precipitacion %>%
  group_by(Fecha, Sitio) %>% 
  summarise(Lluvia_diaria = sum(Lluvia, na.rm = TRUE), .groups = "drop")

# precipitation_accumulated -----------------------------------------------


precipitacion_acumulada <- precipitacion_diaria %>%
  arrange(Sitio, Fecha) %>%
  group_by(Sitio) %>%
  mutate(
    Precipitacion_Acumulada = cumsum(Lluvia_diaria)
  ) %>%
  ungroup()



# save_rds ----------------------------------------------------------------

saveRDS(
  list(
    comarca = comarca,
    estaciones = estaciones,
    precipitacion_diaria = precipitacion_diaria,
    precipitacion_acumulada = precipitacion_acumulada
  ),
  "data/rds/procesamiento_reporte.rds"
)
