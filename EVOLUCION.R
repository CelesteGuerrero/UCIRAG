#porcentaje de requerimiento de UTIP en IRAG e IRAGE

# 1. Resumir los datos SIN NA y SIN "invalidado por epidemiología"
data_utip_plot <- notti %>% 
  filter(!is.na(CUIDADO_INTENSIVO),
         !is.na(CLASIFICACION_MANUAL),
         CLASIFICACION_MANUAL != "invalidado por epidemiología") %>% 
  group_by(CLASIFICACION_MANUAL, CUIDADO_INTENSIVO) %>% 
  summarise(casos = n(), .groups = "drop")

# Asegurar que tenemos ambas categorías (SI y NO) en cada grupo
data_utip_plot <- tidyr::complete(data_utip_plot, 
                                  CLASIFICACION_MANUAL, 
                                  CUIDADO_INTENSIVO, 
                                  fill = list(casos = 0))

# 2. Definir el orden de las categorías en el eje X
categorias <- c("Infección respiratoria aguda grave (IRAG)", 
                "IRAG extendida")

# 3. Gráfico con dos columnas (IRAG e IRAGE), apiladas SI/NO
categorias <- c("Infección respiratoria aguda grave (IRAG)", 
                "IRAG extendida")

# 3. Gráfico con dos columnas (IRAG e IRAGE), apiladas SI/NO
Grafico_UTIP <- highchart() %>%
  hc_chart(type = "column") %>%
  hc_xAxis(
    categories = categorias,
    title = list(text = "Clasificación")
  ) %>%
  hc_yAxis(
    title = list(text = "Cantidad de casos")
  ) %>%
  hc_plotOptions(
    column = list(
      stacking = "percent",  # Hace que las columnas sean proporciones
      dataLabels = list(
        enabled = TRUE,
        formatter = JS(
          "function() { 
             return this.y + ' casos<br>' + Highcharts.numberFormat(this.percentage, 1) + '%'; 
           }"
        )
      )
    )
  ) |> 
  hc_add_series(
    name = "SI",
    data = data_utip_plot %>% 
      filter(CUIDADO_INTENSIVO == "SI",
             CLASIFICACION_MANUAL %in% categorias) %>% 
      arrange(match(CLASIFICACION_MANUAL, categorias)) %>% 
      pull(casos),
    color = "#feb24c"
  ) %>%
  hc_add_series(
    name = "NO",
    data = data_utip_plot %>% 
      filter(CUIDADO_INTENSIVO == "NO",
             CLASIFICACION_MANUAL %in% categorias) %>% 
      arrange(match(CLASIFICACION_MANUAL, categorias)) %>% 
      pull(casos),
    color = "#3182bd"
  ) %>%
  hc_tooltip(pointFormat = "{series.name}: <b>{point.y}</b> casos<br/>Proporción: <b>{point.percentage:.1f}%</b>") %>%
  hc_title(text = "Requerimiento de UTIP (Sí/No) en IRAG e IRAGE.
          Hospital Dr. Humberto J. Notti, Mendoza")

Grafico_UTIP

