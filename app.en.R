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
  titlePanel("Oceanic Route Analysis"),
  sidebarLayout(
    sidebarPanel(
      selectInput("origin", "Select origin:",
                  choices = unique(df$Origin),
                  selected = unique(df$Origin)[1]),
      selectInput("destination", "Select destination:",
                  choices = unique(df[df$Origin == unique(df$Origin)[1], "Destination"]),
                  selected = unique(df[df$Origin == unique(df$Origin)[1], "Destination"])[1]),
      sliderInput("flightRange", "Number of flights:",
                  min = min(df$Flights), max = max(df$Flights),
                  value = c(min(df$Flights), max(df$Flights))),
      sliderInput("occupancy", "Occupancy range:",
                  min = 0, max = 1, value = c(0, 1), step = 0.05)
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("3D chart",
                 plotlyOutput("interactive3D", height = "500px")
        ),
        tabPanel("Total passengers",
                 plotlyOutput("interactiveBar", height = "400px")
        ),
        tabPanel("Monthly trend",
                 plotlyOutput("trendPlot", height = "400px")
        ),
        tabPanel("Profit",
                 plotlyOutput("profitTrendPlot", height = "400px")
        ),
        tabPanel("Profit segments",
                 plotlyOutput("segmentationPlot", height = "400px")
        ),
        tabPanel("Filtered data",
                 DTOutput("dataTable")
        ),
        tabPanel("Revenue vs cost",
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
        "Origin:", Origin,
        "<br>Destination:", Destination,
        "<br>Flights:", Flights,
        "<br>Profit:", dollar(Rentabilidad, prefix = "$", big.mark = ",", accuracy = 1),
        "<br>Distance:", round(Distance_km, 2),
        "<br>Occupancy:", round(Ocupacion, 2)
      ),
      hoverinfo = 'text'
    ) %>%
      layout(
        title = "3D view: distance, occupancy and profit",
        scene = list(
          xaxis = list(title = "Distance (km)"),
          yaxis = list(title = "Occupancy"),
          zaxis = list(title = "Profit")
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
      text = paste("Passengers:", Total_Pasajeros))
    ) +
      geom_bar(stat = "identity", fill = "steelblue") +
      coord_flip() +
      labs(title = "Total passengers by route", x = "Route", y = "Passengers") +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5))
    
    ggplotly(p, tooltip = "text")
  })
  
  # Monthly occupancy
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
        title = "Monthly occupancy",
        x = "Month",
        y = "Average occupancy"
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
                   names_to = "Tipo", values_to = "Valor") %>%
      mutate(Tipo = ifelse(Tipo == "Ingreso_Total", "Revenue", "Cost"))
    
    p <- ggplot(plot_data, aes(x = Ruta, y = Valor, fill = Tipo, 
                               text = paste(Tipo, ":", dollar(Valor, prefix = "$", big.mark = ",", accuracy = 1)))) +
      geom_bar(stat = "identity", position = "dodge") +
      labs(title = "Revenue vs cost by route", 
           x = "Route", y = "Amount", fill = "Type") +
      scale_y_continuous(labels = dollar_format(prefix = "$", big.mark = ",", accuracy = 1)) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            plot.title = element_text(hjust = 0.5))
    
    ggplotly(p, tooltip = "text")
  })
  
  # --- Análisis de Rentabilidad ---
  
  # 1. Average profit trend a lo largo del tiempo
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
        title = "Average profit trend",
        x = "Month",
        y = "Average profit"
      ) +
      scale_y_continuous(labels = dollar_format(prefix = "$", big.mark = ",", accuracy = 1)) +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5))
    
    ggplotly(p)
  })
  
  # 2. Profit segments: Clasificar vuelos en segmentos
  segmentedData <- reactive({
    data <- filteredData()
    if(nrow(data) == 0) return(data)  # evitar error en caso de dataset vacío
    quantiles <- quantile(data$Rentabilidad, probs = c(0.33, 0.66), na.rm = TRUE)
    data <- data %>%
      mutate(Segmento = case_when(
        Rentabilidad <= quantiles[1] ~ "Low profit",
        Rentabilidad <= quantiles[2] ~ "Medium profit",
        TRUE ~ "High profit"
      ))
    data
  })
  
  output$segmentationPlot <- renderPlotly({
    seg_summary <- segmentedData() %>%
      group_by(Segmento) %>%
      summarise(Count = n(), Avg_Rentabilidad = mean(Rentabilidad, na.rm = TRUE), .groups = "drop")
    
    p <- ggplot(seg_summary, aes(x = Segmento, y = Count, fill = Segmento,
                                 text = paste("Segment:", Segmento,
                                              "<br>Count:", Count,
                                              "<br>Average profit:", dollar(Avg_Rentabilidad, prefix = "$", big.mark = ",", accuracy = 1)))) +
      geom_bar(stat = "identity") +
      labs(title = "Profit segments",
           x = "Segment",
           y = "Number of flights") +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5))
    
    ggplotly(p, tooltip = "text")
  })
}

shinyApp(ui = ui, server = server)

