
# libraries ---------------------------------------------------------------

if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  tidyverse)


# import_data -------------------------------------------------------------

data <- readRDS(
  "data/rds/01_import.rds"
)

comarca  <- data[[1]]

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


# daily_precipitation -----------------------------------------------------

precipitacion_diaria <- comarca |> 
  group_by(Fecha, Sitio)|> 
  summarise(Lluvia_diaria = sum(Lluvia, na.rm = TRUE), .groups = "drop")


# cummulative_precipitation -----------------------------------------------

precipitacion_acumulada <- comarca|>
  arrange(Sitio, Fecha_Hora)|> 
  group_by(Sitio)|>
  mutate(
    Precipitacion_Acumulada =
      cumsum(replace_na(Lluvia, 0))
  )|>
  ungroup()

View(precipitacion_acumulada)

# monthly_precipitation ---------------------------------------------------

precipitacion_mensual <- comarca|>
  mutate(
    Año = year(Fecha_Hora),
    Mes = month(
      Fecha_Hora,
      label = TRUE,
      abbr = TRUE
    )
  )|>
  group_by(Sitio, Año, Mes)|>
  summarise(
    Lluvia_Mensual = sum(Lluvia, na.rm = TRUE),
    .groups = "drop"
  )

# Mean monthly precipitation ---------------------------------------------

precipitacion_promedio_mensual <- precipitacion_mensual |>
  group_by(Sitio, Mes) |>
  summarise(
    Lluvia_Promedio = mean(Lluvia_Mensual, na.rm = TRUE),
    .groups = "drop"
  )

# Annual precipitation ----------------------------------------------------

# El registro es por año, es decir toma 2025, no todo el registro como en acumulada
precipitacion_anual <- precipitacion_mensual |>
  group_by(Sitio, Año) |>
  summarise(
    Lluvia_Anual = sum(Lluvia_Mensual, na.rm = TRUE),
    .groups = "drop"
  )


# export_data -------------------------------------------------------------

saveRDS(
  list(
    precipitacion_acumulada = precipitacion_acumulada,
    precipitacion_mensual = precipitacion_mensual,
    precipitacion_promedio_mensual = precipitacion_promedio_mensual, 
    precipitacion_anual = precipitacion_anual
  ),
  "data/rds/02_data_wrangling.rds"
)
