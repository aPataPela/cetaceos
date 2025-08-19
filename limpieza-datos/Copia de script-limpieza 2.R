library(dplyr)
library(lubridate)
library(tidyr)

biodiversidad$Región <- as.numeric(biodiversidad$Región)
biodiversidad_regiones <- merge(biodiversidad, regiones_chile, by.x = "Región", by.y = "Número", all.x = TRUE)

# head(biodiversidad_regiones)
str(biodiversidad_regiones)C

# Reemplazar coma por punto y pasar a numérico base de datos 1
biodiversidad_regiones$`Cantidad de Ejemplares` <- as.numeric(gsub(",", ".", biodiversidad_regiones$`Cantidad de Ejemplares`))
biodiversidad_regiones$`Largo Aprox en metros` <- as.numeric(gsub(",", ".", biodiversidad_regiones$`Largo Aprox en metros`))
biodiversidad_regiones$`Peso Aprox en kilos` <- as.numeric(gsub(",", ".", biodiversidad_regiones$`Peso Aprox en kilos`))
biodiversidad_regiones$latMinutos <- as.numeric(gsub(",", ".", biodiversidad_regiones$latMinutos))
biodiversidad_regiones$latSegundos <- as.numeric(gsub(",", ".", biodiversidad_regiones$latSegundos))
biodiversidad_regiones$lonMinutos <- as.numeric(gsub(",", ".", biodiversidad_regiones$lonMinutos))
biodiversidad_regiones$lonSegundos <- as.numeric(gsub(",", ".", biodiversidad_regiones$lonSegundos))
biodiversidad_regiones$`Fecha de Inicio` <- as.Date(biodiversidad_regiones$`Fecha de Inicio`, format="%Y-%m-%d")
biodiversidad_regiones$`Fecha de Término` <- as.Date(biodiversidad_regiones$`Fecha de Término`, format="%Y-%m-%d")
biodiversidad_regiones <- biodiversidad_regiones[!is.na(biodiversidad_regiones$`Región`) & !is.na(biodiversidad_regiones$`Fecha del Varamiento`), ]
biodiversidad_regiones <- biodiversidad_regiones %>%rename(`fecha_evento` = `Fecha del Varamiento`)
biodiversidad_regiones <- biodiversidad_regiones %>%rename(`Cantidad de individuos` = `Cantidad de Ejemplares`)

## conversion de latitud y longitud a partir de sus detalles

biodiversidad_regiones$Latitud <- 
  biodiversidad_regiones$latGrados + 
  biodiversidad_regiones$latMinutos/60 + 
  biodiversidad_regiones$latSegundos/3600

biodiversidad_regiones$Longitud <- 
  biodiversidad_regiones$lonGrados + 
  biodiversidad_regiones$lonMinutos/60 + 
  biodiversidad_regiones$lonSegundos/3600

## normalizar nombres cientificos y filtrar por especie

biodiversidad_regiones <- biodiversidad_regiones %>%
  filter(grepl("^ce\\s*-", `Tipo de Especie`, ignore.case = TRUE)) %>%
  separate(
    col = `Tipo de Especie`,
    into = c("codigo", "nombre_comun", "N Cientifico"),
    sep = " - ",
    remove = FALSE,  
    extra = "merge"
  )

## Recategorizar estado vivo o muerto base de datos 1
biodiversidad_regiones <- biodiversidad_regiones %>% mutate(
    estado_vital = case_when(
      `Condición Vital` == "Vivo" ~ 1,
      `Condición Vital` == "Muerto" ~ 0
    ))

#saber cuantos na tengo

colSums(is.na(biodiversidad_regiones))
colSums(is.na(varamientos_data))

## traerme todo a una tabla base de datos 1
varamientos_data<- biodiversidad_regiones %>% select( `N Cientifico` ,fecha_evento, `Cantidad de individuos`, Latitud, Longitud, estado_vital, Region)
colSums(is.na(varamientos_data))


################### base de datos 2
str(biodiversidad_2)
colSums(is.na(biodiversidad_2))

biodiversidad_2$vivo <- as.numeric(biodiversidad_2$vivo)
biodiversidad_2$Muerto <- as.numeric(biodiversidad_2$Muerto)
biodiversidad_2$`Fecha Varamiento` <- as.Date(biodiversidad_2$`Fecha Varamiento`, format="%Y-%m-%d")

biodiversidad_2 <- biodiversidad_2 %>% mutate(
  estado_vital = case_when(
    `vivo` == 1 ~ 1,
    `Muerto` == 1 ~ 0
  ))

biodiversidad_2$`Fecha Varamiento` <- dmy(biodiversidad_2$`Fecha Varamiento`)
format(biodiversidad_2$`Fecha Varamiento`, "%Y-%m-%d")

## limpieza de base de datos 2
biodiversidad_2 <- biodiversidad_2[!is.na(biodiversidad_2$estado_vital), ]
biodiversidad_2 <- biodiversidad_2[biodiversidad_2$Grupos == "CETÁCEOS", ]
#biodiversidad_2 <- biodiversidad_2 %>%rename(`Cantidad de individuos` = `Cantidad de ejemplares`)

    ## unir añ y mes de la fecha
biodiversidad_2 <- biodiversidad_2 %>%
  mutate(fecha_evento = paste(Año, sprintf("%02d", Mes), sep="-"))

colSums(is.na(biodiversidad_2))
##traerme todo a una tabla
varamientos_data_2 <- biodiversidad_2 %>% select(`N Cientifico`, fecha_evento, `Cantidad de individuos`, Latitud, Longitud, estado_vital, Region)
colSums(is.na(varamientos_data_2))

#### Graficos BD 1 antes

