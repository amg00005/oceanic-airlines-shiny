library(shiny)
library(dplyr)
library(ggplot2)
library(plotly)
library(DT)
library(lubridate)
library(readxl)
library(tidyr)    # Para pivot_longer
library(scales)   # Para formatear valores

# Cargar datos y preprocesarlos
df <- read_excel('data/rutas_aerolinea.xlsx', sheet = "flights")
colnames(df) <- gsub(" ", "_", colnames(df))
df <- df %>%
  mutate(
    Ocupacion = ifelse(Seats > 0, Passengers / Seats, 0),
    Ingreso = Passengers * 200,
    Costo = `Distance_km` * 5 * Flights,
    Rentabilidad = Ingreso - Costo
  )

# Fecha real del vuelo (columna "Fly Date" del Excel)
df <- df %>% mutate(FlyDate = as.Date(Fly_Date))

# Interfaz de usuario
ui <- fluidPage(
  titlePanel("Análisis de Rutas Aéreas Oceanic"),
  sidebarLayout(
    sidebarPanel(
      selectInput("origin", "Seleccione Origen:",
                  choices = unique(df$Origin),
                  selected = unique(df$Origin)[1]),
      selectInput("destination", "Seleccione Destino:",
                  choices = unique(df[df$Origin == unique(df$Origin)[1], "Destination"]),
                  selected = unique(df[df$Origin == unique(df$Origin)[1], "Destination"])[1]),
      sliderInput("flightRange", "Número de Vuelos:",
                  min = min(df$Flights), max = max(df$Flights),
                  value = c(min(df$Flights), max(df$Flights))),
      sliderInput("occupancy", "Rango de Ocupación:",
                  min = 0, max = 1, value = c(0, 1), step = 0.05)
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Gráfico 3D",
                 plotlyOutput("interactive3D", height = "500px")
        ),
        tabPanel("Total de Pasajeros",
                 plotlyOutput("interactiveBar", height = "400px")
        ),
        tabPanel("Evolución Mensual",
                 plotlyOutput("trendPlot", height = "400px")
        ),
        tabPanel("Rentabilidad",
                 plotlyOutput("profitTrendPlot", height = "400px")
        ),
        tabPanel("Segmentación Rentabilidad",
                 plotlyOutput("segmentationPlot", height = "400px")
        ),
        tabPanel("Datos Filtrados",
                 DTOutput("dataTable")
        ),
        tabPanel("Comparación Ingresos vs Costo",
                 plotlyOutput("incomeCostPlot", height = "400px")
        )
      )
    )
  )
)

# Servidor
server <- function(input, output, session) {
  
  # Actualizar las opciones de destino según el origen
  observeEvent(input$origin, {
    dest_choices <- unique(df %>% filter(Origin == input$origin) %>% pull(Destination))
    if(length(dest_choices) == 0) {
      updateSelectInput(session, "destination", choices = "", selected = "")
    } else {
      updateSelectInput(session, "destination", choices = dest_choices, selected = dest_choices[1])
    }
  })
  
  # Filtrar datos según inputs
  filteredData <- reactive({
    df %>%
      filter(
        Origin == input$origin,
        Destination == input$destination,
        Flights >= input$flightRange[1],
        Flights <= input$flightRange[2],
        Ocupacion >= input$occupancy[1],
        Ocupacion <= input$occupancy[2]
      )
  })
  
  # Resumen para comparar Ingresos vs Costo (con Rentabilidad)
  incomeCostSummary <- reactive({
    filteredData() %>%
      group_by(Origin, Destination) %>%
      summarise(
        Ingreso_Total = sum(Ingreso, na.rm = TRUE),
        Costo_Total = sum(Costo, na.rm = TRUE),
        Rentabilidad = sum(Rentabilidad, na.rm = TRUE),
        .groups = "drop"
      )
  })
  
  # Gráfico 3D interactivo: Distancia, Ocupación y Rentabilidad
  output$interactive3D <- renderPlotly({
    data_scatter <- filteredData()
    plot_ly(
      data_scatter,
      x = ~Distance_km,
      y = ~Ocupacion,
      z = ~Rentabilidad,
      type = 'scatter3d',
      mode = 'markers',
      marker = list(
        size = 5,
        color = ~Rentabilidad,
        colorscale = 'Viridis',
        showscale = TRUE
      ),
      text = ~paste(
        "Origen:", Origin,
        "<br>Destino:", Destination,
        "<br>Vuelos:", Flights,
        "<br>Rentabilidad:", dollar(Rentabilidad, prefix = "$", big.mark = ",", accuracy = 1),
        "<br>Distancia:", round(Distance_km, 2),
        "<br>Ocupación:", round(Ocupacion, 2)
      ),
      hoverinfo = 'text'
    ) %>%
      layout(
        title = "Relación 3D: Distancia, Ocupación y Rentabilidad",
        scene = list(
          xaxis = list(title = "Distancia (km)"),
          yaxis = list(title = "Ocupación"),
          zaxis = list(title = "Rentabilidad")
        )
      )
  })
  
  # Gráfico interactivo: Total de Pasajeros por Ruta
  output$interactiveBar <- renderPlotly({
    data_bar <- filteredData() %>%
      group_by(Origin, Destination) %>%
      summarise(Total_Pasajeros = sum(Passengers, na.rm = TRUE)) %>%
      ungroup()
    
    p <- ggplot(data_bar, aes(
      x = reorder(paste(Origin, Destination, sep = " → "), Total_Pasajeros), 
      y = Total_Pasajeros,
      text = paste("Pasajeros:", Total_Pasajeros))
    ) +
      geom_bar(stat = "identity", fill = "steelblue") +
      coord_flip() +
      labs(title = "Total de Pasajeros por Ruta", x = "Ruta", y = "Pasajeros") +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5))
    
    ggplotly(p, tooltip = "text")
  })
  
  # Evolución Mensual de la Ocupación
  timeData <- reactive({
    filteredData() %>%
      group_by(Month = floor_date(FlyDate, "month")) %>%
      summarise(Ocupacion_Media = mean(Ocupacion, na.rm = TRUE), .groups = "drop")
  })
  
  output$trendPlot <- renderPlotly({
    data_month <- timeData()
    p <- ggplot(data_month, aes(x = Month, y = Ocupacion_Media)) +
      geom_line(color = "blue") +
      geom_point(color = "red") +
      labs(
        title = "Evolución Mensual de la Ocupación",
        x = "Mes",
        y = "Ocupación Media"
      ) +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5))
    ggplotly(p)
  })
  
  # Datos filtrados
  output$dataTable <- renderDT({
    datatable(filteredData())
  })
  
  # Gráfico Comparativo: Ingresos vs Costo con formateo en los valores
  output$incomeCostPlot <- renderPlotly({
    plot_data <- incomeCostSummary() %>%
      mutate(Ruta = paste(Origin, Destination, sep = " → ")) %>%
      pivot_longer(cols = c(Ingreso_Total, Costo_Total), 
                   names_to = "Tipo", values_to = "Valor")
    
    p <- ggplot(plot_data, aes(x = Ruta, y = Valor, fill = Tipo, 
                               text = paste(Tipo, ":", dollar(Valor, prefix = "$", big.mark = ",", accuracy = 1)))) +
      geom_bar(stat = "identity", position = "dodge") +
      labs(title = "Comparación de Ingresos vs Costo por Ruta", 
           x = "Ruta", y = "Valor") +
      scale_y_continuous(labels = dollar_format(prefix = "$", big.mark = ",", accuracy = 1)) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            plot.title = element_text(hjust = 0.5))
    
    ggplotly(p, tooltip = "text")
  })
  
  # --- Análisis de Rentabilidad ---
  
  # 1. Tendencia de Rentabilidad Promedio a lo largo del tiempo
  profitTrendData <- reactive({
    filteredData() %>%
      group_by(Month = floor_date(FlyDate, "month")) %>%
      summarise(Avg_Rentabilidad = mean(Rentabilidad, na.rm = TRUE), .groups = "drop")
  })
  
  output$profitTrendPlot <- renderPlotly({
    p <- ggplot(profitTrendData(), aes(x = Month, y = Avg_Rentabilidad)) +
      geom_line(color = "darkgreen") +
      geom_point(color = "darkgreen") +
      labs(
        title = "Tendencia de Rentabilidad Promedio",
        x = "Mes",
        y = "Rentabilidad Promedio"
      ) +
      scale_y_continuous(labels = dollar_format(prefix = "$", big.mark = ",", accuracy = 1)) +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5))
    
    ggplotly(p)
  })
  
  # 2. Segmentación por Rentabilidad: Clasificar vuelos en segmentos
  segmentedData <- reactive({
    data <- filteredData()
    if(nrow(data) == 0) return(data)  # evitar error en caso de dataset vacío
    quantiles <- quantile(data$Rentabilidad, probs = c(0.33, 0.66), na.rm = TRUE)
    data <- data %>%
      mutate(Segmento = case_when(
        Rentabilidad <= quantiles[1] ~ "Baja Rentabilidad",
        Rentabilidad <= quantiles[2] ~ "Media Rentabilidad",
        TRUE ~ "Alta Rentabilidad"
      ))
    data
  })
  
  output$segmentationPlot <- renderPlotly({
    seg_summary <- segmentedData() %>%
      group_by(Segmento) %>%
      summarise(Count = n(), Avg_Rentabilidad = mean(Rentabilidad, na.rm = TRUE), .groups = "drop")
    
    p <- ggplot(seg_summary, aes(x = Segmento, y = Count, fill = Segmento,
                                 text = paste("Segmento:", Segmento,
                                              "<br>Conteo:", Count,
                                              "<br>Rentabilidad Promedio:", dollar(Avg_Rentabilidad, prefix = "$", big.mark = ",", accuracy = 1)))) +
      geom_bar(stat = "identity") +
      labs(title = "Segmentación por Rentabilidad",
           x = "Segmento",
           y = "Número de Vuelos") +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5))
    
    ggplotly(p, tooltip = "text")
  })
}

shinyApp(ui = ui, server = server)

