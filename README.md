[English](README.en.md) · **Español**

<p align="center"><img src="assets/cabecera.svg" alt="Aviones recorriendo rutas" width="100%"></p>

# Oceanic Airlines: análisis de rutas con Shiny

Aplicación en R para explorar la ocupación y la rentabilidad de las rutas de una aerolínea ficticia. Trabajo de clase (UAX).

**Autora:** Amaia Martín Grande

## Qué incluye

Filtros por origen, destino, número de vuelos y ocupación, con siete vistas: gráfico 3D, pasajeros por ruta, evolución mensual de la ocupación, rentabilidad, segmentación, ingresos frente a costes y tabla de datos.

La rentabilidad es una estimación: supone 200 $ de ingreso por pasajero y 5 $ de coste por kilómetro y vuelo.

## Cómo ejecutarla

1. Instala los paquetes:
   ```r
   install.packages(c("shiny", "dplyr", "ggplot2", "plotly", "DT", "lubridate", "readxl", "tidyr", "scales"))
   ```
2. Guarda el Excel en `data/rutas_aerolinea.xlsx`, con una hoja `flights` y las columnas `Origin`, `Destination`, `Flights`, `Passengers`, `Seats`, `Distance km` y `Fly Date`. No se incluye porque es material del aula virtual.
3. Ejecuta `shiny::runApp()`.
