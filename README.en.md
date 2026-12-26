**English** · [Español](README.md)

<p align="center"><img src="assets/header.svg" alt="Planes flying between airports" width="100%"></p>

# Oceanic Airlines: route analysis with Shiny

An R app to explore how full and how profitable the routes of a fictional airline are. University coursework (UAX).

**Author:** Amaia Martín Grande

## What it includes

Filters by origin, destination, number of flights and occupancy, with seven views: 3D chart, passengers by route, monthly occupancy, profitability, segments, revenue against cost, and a data table.

Profitability is an estimate: it assumes $200 of revenue per passenger and $5 of cost per kilometre and flight.

## How to run it

1. Install the packages:
   ```r
   install.packages(c("shiny", "dplyr", "ggplot2", "plotly", "DT", "lubridate", "readxl", "tidyr", "scales"))
   ```
2. Save the Excel file as `data/rutas_aerolinea.xlsx`, with a `flights` sheet and the columns `Origin`, `Destination`, `Flights`, `Passengers`, `Seats`, `Distance km` and `Fly Date`. It is not included.
3. Run `shiny::runApp("app.en.R")` for the app in English, or `shiny::runApp()` for Spanish.
