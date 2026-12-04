# ==============================================================================
# PROYECTO FINAL: APLICACIÓN WEB INTERACTIVA (PF-0953 PROGRAMACIÓN EN R)
# Autor: Dennier Chávez Garro
# Tema: Monitoreo Hidroclimático Espacio-Temporal en la Cuenca del Río Liberia
# Fuentes: CHIRPS v3 (UCSB/CHC) y Delimitación SIG Cuenca Río Liberia
# ==============================================================================

# 1. Carga de paquetes
library(shiny)
library(bslib)
library(tidyverse)
library(sf)
library(leaflet)
library(plotly)
library(DT)
library(scales)
library(lubridate)

# Aumentar tiempo límite de descarga para entornos en la nube (shinyapps.io)
options(timeout = 180)

# ------------------------------------------------------------------------------
# 2. PREPARACIÓN DE DATOS (Ejecución única fuera del servidor)
# ------------------------------------------------------------------------------

# 2.1. Carga remota de la delimitación de la subcuenca (GeoJSON en WGS84)
url_subcuenca <- "https://raw.githubusercontent.com/dennierchavez/Tarea_3/refs/heads/main/Subcuenca_Liberia.geojson"
subcuenca_sf <- st_read(url_subcuenca, quiet = TRUE) |> 
  st_make_valid() |> 
  st_transform(4326)

# 2.2. Carga remota de registros diarios CHIRPS (CSV)
url_csv_chirps <- "https://raw.githubusercontent.com/dennierchavez/Tarea_3/refs/heads/main/BD_CHIRPS_Diaria_Liberia.csv"
datos_crudos <- read_csv(url_csv_chirps, show_col_types = FALSE)

# Homogeneización de campos y limpieza
datos_chirps <- datos_crudos |> 
  rename_with(~ "fecha", any_of(c("fecha", "date", "Fecha"))) |> 
  rename_with(~ "precip_mm", any_of(c("chirps", "precip", "precipitation", "precipitacion_mm"))) |> 
  mutate(
    fecha     = as.Date(fecha),
    id        = as.character(id),
    lon       = as.numeric(lon),
    lat       = as.numeric(lat),
    precip_mm = round(coalesce(as.numeric(precip_mm), 0), 2)
  )

# Resumen de ubicaciones geográficas de cada estación
coordenadas_puntos <- datos_chirps |> 
  group_by(id) |> 
  summarise(
    lon = first(lon),
    lat = first(lat),
    .groups = "drop"
  )

# 2.3. Parámetros para inicializar controles de la UI
rango_fechas_disp  <- range(datos_chirps$fecha, na.rm = TRUE)
puntos_disponibles <- c("Todos los puntos", sort(unique(datos_chirps$id)))

# ------------------------------------------------------------------------------
# 3. INTERFAZ DE USUARIO (UI con bslib)
# ------------------------------------------------------------------------------

ui <- page_sidebar(
  title = "Cuenca del Río Liberia: Explorador Hidroclimático CHIRPS",
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#0284c7",
    base_font = font_google("Inter")
  ),
  
  # Barra lateral con controles
  sidebar = sidebar(
    title = "Controles de Filtrado",
    width = 330,
    
    # Selector de puntos de monitoreo
    selectInput(
      inputId = "filtro_punto",
      label = "Punto de monitoreo (ID):",
      choices = puntos_disponibles,
      selected = "Todos los puntos"
    ),
    
    # Rango de fechas
    dateRangeInput(
      inputId = "filtro_fechas",
      label = "Período temporal de análisis:",
      start = rango_fechas_disp,
      end = rango_fechas_disp,
      min = rango_fechas_disp,
      max = rango_fechas_disp,
      format = "dd/mm/yyyy",
      separator = " al ",
      language = "es"
    ),
    
    # Umbral mínimo de lluvia diaria
    sliderInput(
      inputId = "filtro_umbral_lluvia",
      label = "Lluvia diaria mínima (mm):",
      min = 0,
      max = 60,
      value = 0,
      step = 1,
      post = " mm"
    ),
    
    hr(),
    # Botón para restablecer el filtro espacial
    actionButton(
      inputId = "btn_reset_filtro",
      label = "Ver todos los puntos",
      icon = icon("rotate-left"),
      class = "btn-outline-secondary btn-sm w-100"
    ),
    
    hr(),
    # Fuentes y créditos institucionales
    div(
      style = "font-size: 0.85rem; color: #64748b;",
      p(strong("Fuentes de los datos:")),
      tags$ul(
        tags$li("Precipitación: CHIRPS v3 (UCSB/CHC)."),
        tags$li("Delimitación: Subcuenca del Río Liberia (SIG).")
      ),
      p(em("Tip: Puedes hacer clic sobre un punto en el mapa para seleccionarlo.")),
      p("PF-0953 Programación en R (2026-II)")
    )
  ),
  
  # Fila superior: Cajas de valor (Value Boxes)
  layout_columns(
    fill = FALSE,
    value_box(
      title = "Precipitación Acumulada Filtrada",
      value = textOutput("vb_lluvia_total"),
      showcase = icon("cloud-showers-heavy"),
      theme = "primary"
    ),
    value_box(
      title = "Máximo Diario Registrado",
      value = textOutput("vb_lluvia_max"),
      showcase = icon("chart-line"),
      theme = "info"
    ),
    value_box(
      title = "Puntos Activos / Observaciones",
      value = textOutput("vb_conteo_registros"),
      showcase = icon("location-dot"),
      theme = "secondary"
    )
  ),
  
  # Fila intermedia: Mapa espacial y Serie temporal
  layout_columns(
    card(
      full_screen = TRUE,
      card_header("Distribución Espacial de la Precipitación en la Subcuenca"),
      leafletOutput("mapa_espacial", height = "420px")
    ),
    card(
      full_screen = TRUE,
      card_header("Serie Temporal Diaria y Tendencia Pluviométrica"),
      plotlyOutput("grafico_temporal", height = "420px")
    )
  ),
  
  # Fila inferior: Tabla interactiva DT
  card(
    full_screen = TRUE,
    card_header("Registros Diarios y Coordenadas Geográficas"),
    DTOutput("tabla_datos")
  )
)

# ------------------------------------------------------------------------------
# 4. LÓGICA DEL SERVIDOR (SERVER)
# ------------------------------------------------------------------------------

server <- function(input, output, session) {
  
  # 4.1. Evento de interacción: Clic en marcador del mapa actualiza el selectInput
  observeEvent(input$mapa_espacial_marker_click, {
    click_id <- input$mapa_espacial_marker_click$id
    if (!is.null(click_id) && click_id %in% puntos_disponibles) {
      updateSelectInput(session, "filtro_punto", selected = click_id)
    }
  })
  
  # Botón para restablecer el selector a "Todos los puntos"
  observeEvent(input$btn_reset_filtro, {
    updateSelectInput(session, "filtro_punto", selected = "Todos los puntos")
  })
  
  # 4.2. Expresión reactiva compartida para filtrar los datos tabulares
  datos_filtrados <- reactive({
    req(input$filtro_fechas)
    
    validate(
      need(input$filtro_fechas[1] <= input$filtro_fechas[2],
           "La fecha de inicio debe ser anterior o igual a la fecha de corte.")
    )
    
    df <- datos_chirps |> 
      filter(
        fecha >= input$filtro_fechas[1],
        fecha <= input$filtro_fechas[2],
        precip_mm >= input$filtro_umbral_lluvia
      )
    
    if (input$filtro_punto != "Todos los puntos") {
      df <- df |> filter(id == input$filtro_punto)
    }
    
    validate(
      need(nrow(df) > 0, "No existen registros para los filtros seleccionados. Intente ajustar el umbral o el rango temporal.")
    )
    
    df
  })
  
  # 4.3. Expresión reactiva espacial: agregación por punto para el mapa Leaflet
  resumen_espacial <- reactive({
    df <- datos_filtrados()
    
    resumen <- df |> 
      group_by(id, lon, lat) |> 
      summarise(
        dias_con_registro = n(),
        lluvia_total = sum(precip_mm, na.rm = TRUE),
        lluvia_media = mean(precip_mm, na.rm = TRUE),
        lluvia_max   = max(precip_mm, na.rm = TRUE),
        .groups = "drop"
      )
    
    # remove = FALSE garantiza la persistencia de las columnas 'lon' y 'lat'
    st_as_sf(resumen, coords = c("lon", "lat"), crs = 4326, remove = FALSE)
  })
  
  # ----------------------------------------------------------------------------
  # 4.4. Cajas de Valor (Value Boxes)
  # ----------------------------------------------------------------------------
  output$vb_lluvia_total <- renderText({
    total <- sum(datos_filtrados()$precip_mm, na.rm = TRUE)
    paste0(scales::number(total, accuracy = 0.1, decimal.mark = ",", big.mark = "."), " mm")
  })
  
  output$vb_lluvia_max <- renderText({
    maximo <- max(datos_filtrados()$precip_mm, na.rm = TRUE)
    paste0(scales::number(maximo, accuracy = 0.1, decimal.mark = ",", big.mark = "."), " mm")
  })
  
  output$vb_conteo_registros <- renderText({
    n_puntos <- n_distinct(datos_filtrados()$id)
    n_filas  <- nrow(datos_filtrados())
    paste0(n_puntos, " puntos (", scales::comma(n_filas), " reg.)")
  })
  
  # ----------------------------------------------------------------------------
  # 4.5. Mapa Espacial Interactivo con Leaflet
  # ----------------------------------------------------------------------------
  output$mapa_espacial <- renderLeaflet({
    pts_sf <- resumen_espacial()
    
    validate(
      need(nrow(pts_sf) > 0, "No hay geometrías para desplegar en el mapa.")
    )
    
    paleta_precip <- colorNumeric(
      palette = "YlGnBu",
      domain = pts_sf$lluvia_total
    )
    
    # Cálculo robusto de radios para evitar errores si no hay dispersión
    rango_lluvia <- range(pts_sf$lluvia_total, na.rm = TRUE)
    radios <- if (nrow(pts_sf) > 1 && diff(rango_lluvia) > 0) {
      scales::rescale(pts_sf$lluvia_total, to = c(6, 14), from = rango_lluvia)
    } else {
      rep(8, nrow(pts_sf))
    }
    
    leaflet() |> 
      addProviderTiles(providers$OpenStreetMap, group = "Mapa Claro") |> 
      addProviderTiles(providers$Esri.WorldImagery, group = "Satélite (Esri)") |> 
      
      # Polígono de la subcuenca del río Liberia
      addPolygons(
        data = subcuenca_sf,
        color = "#03045e",
        weight = 2,
        fillColor = "#0077b6",
        fillOpacity = 0.15,
        group = "Subcuenca Río Liberia",
        label = "Subcuenca del río Liberia"
      ) |> 
      
      # Puntos de monitoreo con layerId = id para capturar clics
      addCircleMarkers(
        data = pts_sf,
        layerId = ~id,
        radius = radios,
        color = "#0f172a",
        weight = 1.2,
        fillColor = ~paleta_precip(lluvia_total),
        fillOpacity = 0.9,
        group = "Puntos de Monitoreo",
        popup = ~paste0(
          "<div style='font-family: sans-serif; font-size:12px;'>",
          "<h5 style='margin:0 0 4px 0; color:#0369a1;'>Punto ID: ", id, "</h5>",
          "<b>Lluvia Acumulada:</b> <span style='color:#b91c1c;'>", round(lluvia_total, 1), " mm</span><br>",
          "<b>Promedio Diario:</b> ", round(lluvia_media, 2), " mm<br>",
          "<b>Máximo en 24h:</b> ", round(lluvia_max, 1), " mm<br>",
          "<b>Coordenadas:</b> (", round(lat, 4), ", ", round(lon, 4), ")",
          "</div>"
        ),
        label = ~paste0("Punto ", id, ": ", round(lluvia_total, 1), " mm (clic para filtrar)")
      ) |> 
      
      addLegend(
        pal = paleta_precip,
        values = pts_sf$lluvia_total,
        title = "Lluvia Total (mm)",
        position = "bottomright",
        opacity = 0.9
      ) |> 
      
      addScaleBar(position = "bottomleft", options = scaleBarOptions(imperial = FALSE)) |> 
      
      addLayersControl(
        baseGroups = c("Mapa Claro", "Satélite (Esri)"),
        overlayGroups = c("Subcuenca Río Liberia", "Puntos de Monitoreo"),
        options = layersControlOptions(collapsed = FALSE)
      )
  })
  
  # ----------------------------------------------------------------------------
  # 4.6. Gráfico Interactivo de Serie Temporal con Plotly
  # ----------------------------------------------------------------------------
  output$grafico_temporal <- renderPlotly({
    df <- datos_filtrados()
    
    df_grafico <- df |> 
      mutate(
        texto_tooltip = paste0(
          "<b>Punto ID:</b> ", id, "<br>",
          "<b>Fecha:</b> ", format(fecha, "%d/%m/%Y"), "<br>",
          "<b>Precipitación:</b> ", scales::number(precip_mm, accuracy = 0.01, decimal.mark = ","), " mm"
        )
      )
    
    p <- ggplot(df_grafico, aes(x = fecha, y = precip_mm, color = id)) +
      geom_line(alpha = 0.35, linewidth = 0.4) +
      geom_point(aes(text = texto_tooltip), size = 1.2, alpha = 0.75) +
      geom_smooth(method = "loess", span = 0.15, se = FALSE, linetype = "dashed", linewidth = 0.7) +
      scale_color_viridis_d(option = "mako", begin = 0.15, end = 0.85, name = "Punto") +
      scale_x_date(date_labels = "%b %Y", date_breaks = "2 months") +
      scale_y_continuous(labels = scales::label_number(suffix = " mm", decimal.mark = ",")) +
      labs(
        title = NULL,
        x = "Fecha",
        y = "Precipitación Diaria (mm)"
      ) +
      theme_minimal() +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom"
      )
    
    ggplotly(p, tooltip = "text") |> 
      layout(
        hoverlabel = list(bgcolor = "white", font = list(size = 11)),
        margin = list(b = 75),
        annotations = list(
          list(
            text = "Línea punteada: tendencia local LOESS | Fuente: CHIRPS v3",
            xref = "paper", yref = "paper",
            x = 0, y = -0.28,
            showarrow = FALSE,
            font = list(size = 10, color = "#64748b")
          )
        )
      ) |> 
      config(locale = "es", displaylogo = FALSE)
  })
  
  # ----------------------------------------------------------------------------
  # 4.7. Tabla Interactiva de Datos con DT
  # ----------------------------------------------------------------------------
  output$tabla_datos <- renderDT({
    df <- datos_filtrados() |> 
      select(
        `ID Punto` = id,
        Fecha = fecha,
        `Precipitación (mm)` = precip_mm,
        Longitud = lon,
        Latitud = lat
      )
    
    datatable(
      df,
      rownames = FALSE,
      options = list(
        pageLength = 8,
        autoWidth = TRUE,
        language = list(
          search = "Buscar:",
          lengthMenu = "Mostrar _MENU_ filas",
          info = "Mostrando _START_ a _END_ de _TOTAL_ registros",
          infoEmpty = "Mostrando 0 a 0 de 0 registros",
          infoFiltered = "(filtrado de _MAX_ registros en total)",
          paginate = list(previous = "Anterior", `next` = "Siguiente")
        )
      )
    ) |> 
      formatRound(columns = "Precipitación (mm)", digits = 2) |> 
      formatRound(columns = c("Longitud", "Latitud"), digits = 5)
  })
}

# 5. Ejecutar la aplicación
shinyApp(ui = ui, server = server)