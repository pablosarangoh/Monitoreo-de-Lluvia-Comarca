
# libraries ---------------------------------------------------------------

if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  tidyverse,
  patchwork
  )

# import_data -------------------------------------------------------------

data <- readRDS(
  "data/rds/02_data_wrangling.rds"
)

precipitacion_acumulada  <- data[[1]]
precipitacion_mensual <- data[[2]]
precipitacion_anual <- data[[3]]
 

# theme -------------------------------------------------------------------


theme_science <- function(base_size = 20,
                          base_family = "body_font") {
  
  theme_minimal(
    base_size = base_size,
    base_family = base_family
  ) %+replace%
    
    theme(
      
      # 🧠 Texto general
      text = element_text(
        color = "#1a1a1a",
        family = base_family
      ),
      
      # 📊 Título del gráfico
      plot.title.position = "plot",
      plot.title = element_text(
        size = 80,
        face = "bold",
        color = "#1a1a1a",
        margin = margin(b = 20)
      ),
      
      plot.subtitle = element_text(
        size = 24,
        color = "#4d4d4d",
        margin = margin(b = 12)
      ),
      
      plot.caption = element_text(
        size = 20,
        color = "#7a7a7a",
        hjust = 0
      ),
      
      # 📐 Fondo
      panel.background = element_rect(
        fill = "#ffffff",
        color = NA
      ),
      
      plot.background = element_rect(
        fill = "#ffffff",
        color = NA
      ),
      
      # 📏 Grillas
      panel.grid.major = element_line(
        color = "#e6e6e6",
        linewidth = 0.5
      ),
      
      panel.grid.minor = element_blank(),
      
      # 📊 Ejes
      axis.title = element_text(
        size = 48,
        face = "bold",
        color = "#1a1a1a",
        vjust  = 8
      ),
      
      axis.text = element_text(
        size = 40,
        face = "bold",
        color = "#4d4d4d"
      ),
      
      axis.line = element_line(
        color = "#d9d9d9",
        linewidth = 0.6
      ),
      
      # Leyenda encima, alineada a la derecha
      legend.position      = "top",
      legend.justification = "right",
      legend.text          = element_text(
        family = "body_font",
        face   = "bold",
        size   = 46,
        color = "#4d4d4d"
      ),
      legend.title         = element_blank(),
      
      
      legend.background = element_rect(
        fill = "#ffffff",
        color = NA
      ),
      
      legend.key = element_rect(
        fill = "#ffffff",
        color = NA
      ),
      
      # 📐 Espaciado
      plot.margin = margin(60, 60, 40, 60)
      
    )
}


# cummulative_precipitation -----------------------------------------------

# Gráfica base


p_acumulada <- precipitacion_acumulada |> 
  filter(Sitio != "Piedra Grande") |> 
  
  ggplot(aes(
    x     = Fecha_Hora,
    y     = Precipitacion_Acumulada,
    color = Sitio
  )) +
  
  # Background: date range
  annotate(
    "rect",
    xmin = as.POSIXct("2025-12-16", tz = "America/Panama"),
    xmax = as.POSIXct("2026-04-01", tz = "America/Panama"),
    ymin = -Inf,
    ymax = Inf,
    fill = "#457b9d",
    alpha = 0.2
  ) +
  
  geom_line(linewidth = 1.5) +
  
  scale_color_manual(values = colores) +
  
  scale_x_datetime(
    date_breaks = "1 month",
    labels = scales::label_date(
      format = "%b",
      locale = "en"
    )
  ) +
  
  labs(
    title = NULL,
    subtitle = NULL,
    x = NULL,
    y = "Precipitation (mm)"
  ) +
  
  theme_minimal() +
  
  theme(
    legend.position = "top",
    legend.justification = "right",
    legend.title = element_blank(),
    
    panel.border = element_rect(
      color = "grey70",
      fill = NA,
      linewidth = 0.5
    ),
    
    panel.spacing = unit(2, "lines")
  )
    

# plot --------------------------------------------------------------------

colores <- c(
  "#1f77b4",  # azul
  "#ff7f0e",  # naranja
  "#2ca02c",  # verde
  "#d62728",  # rojo
  "#9467bd"   # morado
)

p_mensual <- precipitacion_mensual |> 
  ggplot(aes(x = Mes, y = Lluvia_Mensual, fill = Sitio)) +
  
  geom_col(width = 0.7) +
  
  facet_wrap(
    ~ Sitio,
    ncol =1,
    axes = "all_x"
  ) +
  
  scale_fill_manual(values = colores) +
  
  labs(
    x = "",
    y = "Precipitation (mm)"
  ) +
  
  theme_minimal() +
  
  theme(
    legend.position = "top",
    legend.justification = "right",
    legend.title = element_blank(),
    
    strip.text = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1), 
    
    panel.border = element_rect(
      color = "grey70",
      fill = NA,
      linewidth = 0.5
    )
  )

patchwork <- p_acumulada | p_mensual 

patchwork + 
  plot_annotation(
    tag_levels = "A",
    tag_suffix = ")"
  )

# annual_precipitation ----------------------------------------------------

p_anual <- precipitacion_anual |> 
  ggplot(aes(
    x = factor(Año),
    y = Lluvia_Anual,
    fill = Sitio
  )) +
  
  geom_col(width = 0.7) +
  
  facet_wrap(
    ~ Sitio,
    ncol = 2,
    axes = "all_x"
  ) +
  
  scale_fill_manual(
    values = setNames(colores, unique(precipitacion_anual$Sitio))
  ) +
  
  labs(
    x = "",
    y = "Annual precipitation (mm)"
  ) +
  
  theme_minimal() +
  
  theme(
    legend.position = "none",
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

p_anual

# export ------------------------------------------------------------------

ggsave(
  filename = "img/patchwork.png",  # nombre del archivo
  plot     = patchwork,                             # objeto ggplot
  width    = 16,                            # ancho en pulgadas
  height   = 9,                             # alto en pulgadas
  dpi      = 300                             # resolución (alta para publicaciones)
)

ggsave(
  filename = "img/annual_precipitation.png",  # nombre del archivo
  plot     = p_anual,                             # objeto ggplot
  width    = 16,                            # ancho en pulgadas
  height   = 9,                             # alto en pulgadas
  dpi      = 300                             # resolución (alta para publicaciones)
)
