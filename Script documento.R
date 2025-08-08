library(dplyr)
library(ggplot2)

#Carga de datos
datos <- read.csv("BASES/Produccion_de_frutales_en_el_Valle_del_Cauca_20250409.csv")
# Agrupar producción total por municipio
prod_por_mpio <- aggregate(Produccion_toneladas ~ Municipio, data = datos, sum)
#Ordenar de mayor a menor
prod_por_mpio <- prod_por_mpio[order(prod_por_mpio$Produccion_toneladas, decreasing = TRUE), ]
#Escalar los datos dividiéndolos por 100
valores_escalados <- prod_por_mpio$Produccion_toneladas / 1000

#Gráfico de barras
barplot(valores_escalados,
        names.arg = prod_por_mpio$Municipio,
        las = 2, col = "forestgreen",
        main = "Producción total de frutales por municipio de 2000 a 2022",
        ylab = "Toneladas (Miles de toneladas)",
        cex.names = 0.7,
        cex.lab = 0.8)


# Promedio de producción por cultivo
prod_por_cultivo <- aggregate(Produccion_toneladas ~ Cultivo, data = datos, mean)

# Ordenar
prod_por_cultivo <- prod_por_cultivo[order(prod_por_cultivo$Produccion_toneladas, decreasing = TRUE), ]

# Gráfico de barras
barplot(prod_por_cultivo$Produccion_toneladas,
        names.arg = prod_por_cultivo$Cultivo,
        las = 2, col = "darkorange",
        main = "Producción promedio por tipo de frutal",
        ylab = "Toneladas promedio",
        cex.names = 0.7)

#Top 5 cultivos con mayor producción
top_5_cultivos <- datos %>%
  group_by(Cultivo) %>%
  summarise(produccion_total = sum(Produccion_toneladas, na.rm = TRUE)) %>%
  arrange(desc(produccion_total)) %>%
  slice_head(n = 5) %>%
  pull(Cultivo) #Extrae los nombres como un vector de texto

#Agrupar los cultivos por debajo del top 5 en otros
#Sumar la producción anual para cada cultivo agrupado
datos_grafica <- datos %>%
  mutate(Cultivo_agrupado = ifelse(Cultivo %in% top_5_cultivos, as.character(Cultivo), "Otros")) %>%
  group_by(año, Cultivo_agrupado) %>%
  summarise(Produccion_anual_total = sum(Produccion_toneladas, na.rm = TRUE), .groups = 'drop')

#Conversión a factor, ayuda a controlar el orden de la leyenda
datos_grafica$Cultivo_agrupado <- factor(datos_grafica$Cultivo_agrupado, levels = c(top_5_cultivos, "Otros"))

#Gráfico área
ggplot(datos_grafica, aes(x = año, y = Produccion_anual_total / 1000, fill = Cultivo_agrupado)) +
  geom_area(alpha = 0.9, color = "white", linewidth = 0.2) + 
  scale_fill_brewer(palette = "Set2") + 
  labs(
    title = "Evolución de la Producción de Frutales por Cultivo Principal",
    subtitle = "Valle del Cauca (2000-2022)",
    x = "Año",
    y = "Producción (Miles de toneladas)",
    fill = "Cultivo" 
  ) +
  scale_y_continuous(labels = scales::comma) + 
  theme_minimal() +
  theme(
    legend.position = "top",
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 12)
  )