
# libraries ---------------------------------------------------------------

if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  tidyverse)


# import data -------------------------------------------------------------


# Ruta donde se encuentran los archivos a leer
origin_folder <- "data/csv/raw/"

# Ruta completa de cada archivo dentro de la carpeta 
csv_paths <- list.files(path = origin_folder,
                        pattern = ".csv",
                        full.names = TRUE) 


# Crear funcion para importar los datos 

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



# Import_massive_data -----------------------------------------------------

comarca <- map_dfr(csv_paths, importar_rg, .id = "archivo") 


# save import data  -------------------------------------------------------

saveRDS(
  list(
    comarca <- comarca
  ),
  "data/rds/01_import.rds"
)
