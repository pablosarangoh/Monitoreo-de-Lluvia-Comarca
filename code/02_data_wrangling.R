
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
  ) |> 
  filter(
    Sitio != "Piedra Grande"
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
  ) |> 
  mutate(
    Estacionalidad = case_when(
      Lluvia_Mensual < 100 ~ "Dry", 
      TRUE ~ "Rainy"
    )
  )


# Seasonal_precipitation --------------------------------------------------

precipitacion_temporada <- precipitacion_mensual |> 
  group_by(Sitio, Estacionalidad) |> 
  summarise(
    Lluvia = sum(Lluvia_Mensual, na.rm = TRUE),
    .groups = "drop"
  )

precipitacion_mensual |> 
  group_by(Mes, Estacionalidad) |>  
  summarise(
    Lluvia = sum(Lluvia_Mensual, na.rm = TRUE),
    .groups = "drop"
  )
# mean_seasonal_precipitation ---------------------------------------------

precipitacion_temporada_promedio <- precipitacion_temporada |> 
  group_by(Estacionalidad) |>  
  summarise(
    Lluvia_promedio = mean(Lluvia, na.rm = TRUE),
    .groups = "drop"
  )


# Annual precipitation ----------------------------------------------------

# El registro es por año, es decir toma 2025, no todo el registro como en acumulada
precipitacion_anual <- precipitacion_mensual |>
  group_by(Sitio) |>
  summarise(
    Lluvia_Anual = sum(Lluvia_Mensual, na.rm = TRUE),
    .groups = "drop"
  )

precipitacion_promedio_anual <- mean(precipitacion_anual$Lluvia_Anual)

# export_data -------------------------------------------------------------

saveRDS(
  list(
    precipitacion_acumulada = precipitacion_acumulada,
    precipitacion_mensual = precipitacion_mensual,
    precipitacion_anual = precipitacion_anual
  ),
  "data/rds/02_data_wrangling.rds"
)

