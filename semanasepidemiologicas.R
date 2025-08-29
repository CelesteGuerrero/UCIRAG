#DATOS DE IRAG E IRAGE POR SEMANA EPIDEMIOLOGICA

library(highcharter)


#CASOS DE IRAG E IRAGE POR SE

data_filtrada2 <- notti %>% 
  select(CLASIFICACION_MANUAL,SEPI_MIN_INTERNACION,ANIO_MIN_INTERNACION)
  


#CASOS POR SE DE IRAG E IRAGE
data_filtrada2 <- data_filtrada2 %>% 
  group_by(CLASIFICACION_MANUAL,SEPI_MIN_INTERNACION, ANIO_MIN_INTERNACION) %>%
  summarise(casos_semana = n(),.groups = "drop") %>% 
  arrange(ANIO_MIN_INTERNACION)%>% drop_na() %>%
  pivot_wider(names_from = CLASIFICACION_MANUAL,values_from = casos_semana)


#GRAFICO INTERCATIVO POR SE
casos_sepi_graf2 <- data_filtrada2 %>% 
  arrange(ANIO_MIN_INTERNACION, SEPI_MIN_INTERNACION) %>% 
  mutate(sepi_label = paste0(ANIO_MIN_INTERNACION, " - SE ", SEPI_MIN_INTERNACION))
#GRAFICO INTERACTIVO POR SE POR IRAG E IRAGE
Gráfico_interactivo_2 <- highchart()  %>% 
  hc_chart(type = "column")  %>% 
  hc_xAxis(categories = casos_sepi_graf2$sepi_label,
           title = list(text = "Semana Epidemiológica")) %>%
  hc_yAxis(
    title = list(text = "Número de casos"))  %>% 
  hc_plotOptions(column = list(stacking = "normal"))  %>% 
  hc_add_series(name = "IRAG extendida", data = casos_sepi_graf2$"IRAG extendida", color = "orange")  %>% 
  hc_add_series(name = "Infección respiratoria aguda grave (IRAG)", data = casos_sepi_graf2$"Infección respiratoria aguda grave (IRAG)", color = "#1f77b4") %>% 
  hc_title(text = "Casos de IRAG e IRAGe por Semana Epidemiológica .\n Desde SE23 2024-SE34 2025 .\n Hospital Dr.H.Notti, Mendoza")

Gráfico_interactivo_2








 


