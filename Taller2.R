################################# TALLER 2 ####################################

#Carga de paquetes necesarios para desarrollar el taller.

library(pacman)
p_load(ggplot2,
       Hmisc,
       dplyr,
       lubridate,
       tidyr,
       stargazer,
       ggrepel,
       reshape2,
       classInt,
       RColorBrewer)

# Primer Punto ------------------------------------------------------------


#1.1 Establezcan un código que les permita cargar en el programa R las bases de 
#datos de los diferentes precios de combustibles.


setwd("/home/jey/Documents/Uniandes/Economía/2024-10/Taller Programación R/Talleres/Taller 2/Datos_taller_2")

precios_carbon <- read.csv("precios_carbon.csv")
precios_gas_natural <- read.csv("precios_gas_natural.csv")
precios_gasolina <- read.csv("precios_gasolina.csv")
precios_petroleo <- read.csv("precios_petroleo.csv")


#1.2. Realicen una exploración inicial de la base de datos. Para esto, para cada
#una de las bases de datos describan la misma. Es decir, redacten un breve 
#párrafo comentando qué variables contiene la base de datos, el número de 
#observaciones, el periodo de tiempo que comprende, el tipo de las variables, 
#entre otros aspectos relevantes.


#Utilizamos describe() para ver un resumen general de los datos 

describe(precios_carbon)
str(precios_carbon)
describe(precios_gas_natural)
str(precios_gas_natural)
describe(precios_gasolina)
str(precios_gasolina)
describe(precios_petroleo)
str(precios_petroleo)


#1.3. Creen una función que tenga como parámetros un dataframe, una columna de 
#fecha y una columna de precio, posteriormente, la función tiene que agregar las
#fechas faltantes en la columna de fecha y añadir un missing value en su valor 
#correspondiente en el precio para esta fecha explicitada. Finalmente, tiene que
#retornar el dataframe con las fechas completas.


completar_fecha_precio <- function(dataframe, fecha, precio){
  
  dataframe <- dataframe %>%
    mutate(fecha = as.Date(fecha)) %>%
    complete(fecha = seq.Date(min(fecha), max(fecha), by="day"))
  
  return(dataframe)
  
}


#1.4. Apliquen la función anterior a cada uno de los precios en la base de datos.


precios_carbon <- completar_fecha_precio(precios_carbon, fecha, 
                                         precios_carbon$precio_carbon)
precios_gas_natural <- completar_fecha_precio(precios_gas_natural, fecha, 
                                              precios_gas_natural$precio_gas_natural)
precios_gasolina <- completar_fecha_precio(precios_gasolina, fecha, 
                                           precios_gasolina$precio_gasolina)
precios_petroleo <- completar_fecha_precio(precios_petroleo, fecha,
                                           precios_petroleo$precio_petroleo)


#1.5. Realicen una unión de cada una de los datasets cargados que les permita 
#juntar los precios y fechas en una misma base de datos.


precios_carbon_gas_natural <- left_join(precios_carbon, 
                                        precios_gas_natural, by = c("fecha"))

precios_gasolina_petroleo <- left_join(precios_gasolina, precios_petroleo,
                                       by = c("fecha"))

precios_hidrocarburos <- left_join(precios_carbon_gas_natural, 
                                   precios_gasolina_petroleo, by = c("fecha"))


#1.6. Realice las siguientes transformaciones de los datos: para la fecha 
#transfórmenla de formato mm/dd/aa a un formato dd/mm/aa, revisen que las 
#variables numéricas sean identificadas de tal forma y asegúrense de que tengan 
#un formato de dos decimales.


precios_hidrocarburos$fecha <- format(precios_hidrocarburos$fecha, "%d/%m/%Y")

str(precios_hidrocarburos)

  #tibble [8,767 × 5] (S3: tbl_df/tbl/data.frame)
  #$ fecha             : chr [1:8767] "01/01/2000" "02/01/2000" "03/01/2000" "04/01/2000" ...
  #$ precio_carbon     : num [1:8767] 56.8 84.1 70.7 NA 79.7 ...
  #$ precio_gas_natural: num [1:8767] 134.1 102.8 72.7 101.5 133.8 ...
  #$ precio_gasolina   : num [1:8767] 85.2 58.8 62.4 48.6 43.8 ...
  #$ precio_petroleo   : num [1:8767] 77.7 108.4 118.8 105.7 115.3 ...

precios_hidrocarburos <- precios_hidrocarburos %>%
  mutate_if(is.numeric, round, digits = 2)


#1.7. Utilizando los operadores y funciones de la librería dplyr, creen 
#respectivamente columnas que correspondan al mes y año de las observaciones. 
#Filtren la base de datos para preservar únicamente las observaciones 
#posteriores a enero del 2005 utilizando las columnas mes y año creadas 
#anteriormente. Finalmente, eliminen de la base de datos las columnas asociadas 
#a los precios de los combustibles promedio en el mundo.


precios_hidrocarburos <- separate(precios_hidrocarburos, col = fecha, sep = "/", 
                                  into = (c("dia", "mes", "año")))

precios_hidrocarburos <- precios_hidrocarburos %>%
  filter(as.numeric(año > 2005) | (as.numeric(año == 2005) & as.numeric(mes) > 1))

#Las bases de datos no contienen los precios de los combustibles promedio en
#el mundo.


#1.8. Revisen ¿Qué porcentaje de la base de datos cuenta con valores faltantes 
#en el precio de algún bien? Sustituyan estos valores faltantes con el precio 
#promedio de ese bien.

valores_faltantes <- colSums(is.na(precios_hidrocarburos))

write.csv(valores_faltantes <- colSums(is.na(precios_hidrocarburos)), 
          "valores_faltantes.csv")

promedio_precio_carbon <- round(mean(precios_hidrocarburos$precio_carbon,
                                na.rm = TRUE), digits = 2) #101.51
promedio_precio_gas_natural <- round(mean(precios_hidrocarburos$precio_gas_natural,
                                      na.rm = TRUE), digits = 2) #121.12
promedio_precio_gasolina <- round(mean(precios_hidrocarburos$precio_gasolina,
                                      na.rm = TRUE), digits = 2) #118.23
promedio_precio_petroleo <- round(mean(precios_hidrocarburos$precio_petroleo,
                                      na.rm = TRUE), digits = 2) #110.86

precios_hidrocarburos <- precios_hidrocarburos %>%
  mutate(precio_carbon = replace_na(precio_carbon, promedio_precio_carbon),
         precio_gas_natural = replace_na(precio_gas_natural, promedio_precio_gas_natural),
         precio_gasolina = replace_na(precio_gasolina, promedio_precio_gasolina),
         precio_petroleo = replace_na(precio_petroleo, promedio_precio_petroleo),)


#1.9. Agrupen la información de los precios a los valores promedios por mes y año.

detach(package:Hmisc) #Para evitar conflicto con la función summarize de Hmisc.

precios_hidrocarburos_mes_año <- precios_hidrocarburos %>% 
  group_by(año, mes) %>%
  summarize(
    precio_carbon = round(mean(precio_carbon), digits = 2),
    precio_gas_natural = round(mean(precio_gas_natural), digits = 2),
    precio_gasolina = round(mean(precio_gasolina), digits = 2),
    precio_petroleo = round(mean(precio_petroleo), digits = 2)
    )


#Por otra parte, para poder realizar comparaciones correctas entre precios es 
#importante convertir los precios nominales en precios reales (constantes de un 
#año base), pues permite controlar por el efecto inflacionario. Para 
#transformarlo, se normaliza por la diferencia entre los Índices de Precios
#al Consumidor de la forma:

#Donde IPCbase hace referencia al IPC de un año-mes específico. IPCt al IPC del
#año-mes t sobre el cual se quiere convertir el precio nominal del año-mes t 
#(Pnominal,t ).

#1.10. Creen una función que tenga como parámetros: una columna de una serie de 
#un precio de la base de datos, un año, un mes y la columna del IPC de Colombia.
#Posteriormente, la función debe crear una nueva columna cuyo nombre sea: el 
#“nombre del bien” + “año base” + “mes base” + el sufijo “_transformada”. Esta 
#columna debe ser la transformación de valores nominales de la serie a valores 
#reales con base en el año que toma como parámetro la función. Es decir, 
#utilizando la ecuación (1) tendrán que consolidar una función que transforme 
#los valores nominales en precios constantes con base en cualquier mes-año.

#Tratamiento base IPC

ipc_2000_2024_col <- read.csv("1.2.5.IPC_Serie_variaciones.csv")

#Reemplazamos comas por puntos en cada columnta tipo str

ipc_2000_2024_col$Indice <- gsub(",", ".", ipc_2000_2024_col$Indice)
ipc_2000_2024_col$Variación.anual.. <- gsub(",", ".", 
                                            ipc_2000_2024_col$Variación.anual..)
ipc_2000_2024_col$Variación.mensual.. <- gsub(",", ".", 
                                              ipc_2000_2024_col$Variación.mensual..)
ipc_2000_2024_col$Variación.año.corrido.. <- gsub(",", ".", 
                                                  ipc_2000_2024_col$Variación.año.corrido..)

#Convertimos chr a num

ipc_2000_2024_col <- ipc_2000_2024_col %>%
  mutate_if(is.character, as.numeric)


#Adjuntamos la columna IPC a la base de datos creada en el punto anterior.

  #Para ello, primero seleccionamos las columnas de interés: la fecha y el 
  #índice.
ipc_modificada <- select(ipc_2000_2024_col, c(Mes.Año, Indice))

  #Luego filtramos la base para el período que nos interesa: luego de enero de
  #2005.
ipc_modificada <- ipc_modificada %>% filter(Mes.Año > 200501)

  #Luego separamos la columna de fecha en año y mes.
ipc_modificada <- separate(ipc_modificada, into = (c("año", "mes")), 
                           col = Mes.Año, sep = 4)
  
  #Convertimos a caracter los elementos de las columnas de año y mes para que
  #haya compatibilidad con la base de precios a la que queremos añadir el IPC.
ipc_modificada$año <- as.character(ipc_modificada$año)
ipc_modificada$mes <- as.character(ipc_modificada$mes)

  #Juntamos las bases.
precios_hidrocarburos_mes_año_ipc <- merge(precios_hidrocarburos_mes_año, 
                                           ipc_modificada, by=c("año","mes"))

#Creamos la función solicitada.

precios_constantes_hidrocarburos <- function(dataframe, columna_precio, año_base, 
                                             mes_base, columna_IPC) {

  #Esta función calcula los precios reales de un vector de precios nominales de
  #un bien a través del tiempo, tomando como base el IPC de un mes y un año 
  #específicos.
  
  #Parámetros:
    #dataframe: base de datos que contiene todos los valores.
    #columna_precio: vector de precios nominales del bien.
    #año_base: año para tomar el IPC base.
    #mes_base: mes del año base para tomar el IPC base.
    #columna_IPC: vector con el IPC para cada período de tiempo de la base de
      #datos.
  
  
  #Como queremos extraer el nombre del bien para nombrar la nueva columna,
  #empezamos por extraer dicho nombre del parámetro "columna_precio".
  if (is.character(columna_precio)) {
    nombre_del_bien <- gsub("precio_", "", columna_precio)
  } else {
    nombre_del_bien <- deparse(substitute(columna_precio))
  }
  
  #Calculamos el ipc base, necesario para efectuar el cálculo.
  ipc_base <- subset(dataframe, año == año_base & mes == mes_base)$Indice
  
  #Realizamos el cálculo, asignándolo a una nueva columna con un nombre de la
  #forma (según enunciado): el “nombre del bien” + “año base” + “mes base” + 
  #el sufijo “_transformada”.
  dataframe[[paste(nombre_del_bien, año_base, mes_base, "transformada", sep = "_")]] <- 
    round((dataframe[[columna_precio]]*ipc_base)/dataframe[[columna_IPC]], digits = 2)
  
  #Retornamos la base de datos, que ya debe contener la siguiente columna.
  return(dataframe)
  
}


#1.11. Apliquen la función que desarrolló en el literal anterior para todos los 
#bienes que definió en la base de datos, pueden usar cualquier año-mes base, lo 
#importante es que sean explícitos.


#Tomaremos el mes de Diciembre de 2018 como base.

precios_finales <- precios_constantes_hidrocarburos(precios_hidrocarburos_mes_año_ipc, 
                                 "precio_carbon", "2018", "12", "Indice")
precios_finales2 <- precios_constantes_hidrocarburos(precios_finales, 
                                 "precio_gas_natural", "2018", "12", "Indice")
precios_finales3 <- precios_constantes_hidrocarburos(precios_finales2, 
                                 "precio_gasolina", "2018", "12", "Indice")
precios_finales4 <- precios_constantes_hidrocarburos(precios_finales3, 
                                 "precio_petroleo", "2018", "12", "Indice")


#1.12. Exporte la base de datos consolidada en un archivo .csv

write.csv(precios_finales4, "precios_nominales_reales_hidrocarburos.csv")


# Segundo Punto -----------------------------------------------------------

#A partir de la base de datos consolidada en el punto anterior, este punto busca
#explorar y analizar los datos consolidados. Para esto, realicen lo siguiente:

#2.1. Presenten una tabla de estadísticas descriptivas donde evidencien el 
#número de observaciones, promedio, min, max, desviación estándar de los precios
#nominales y reales de los combustibles. Expliquen e interpreten en el documento
#los valores más importantes de la tabla.

estadisticas_descriptivas <- stargazer(precios_finales4, type = "html", 
                                       omit = c("año", "mes", "Indice"),
                                       title = "Estadisticas descriptivas",
          covariate.labels = c("Precio Nominal Carbón", 
                               "Precio Nominal Gas Natural",
                               "Precio Nominal Gasolina",
                               "Precio Nominal Petróleo",
                               "Precio Real Carbón",
                               "Precio Real Gas Natural",
                               "Precio Real Gasolina",
                               "Precio Real Petróleo"),
          out = "EstadisticasDescriptivas.html")


#2.2. Presenten una gráfica de dispersión de puntos (scatter) donde en el eje X 
#esté el precio del carbón y en el eje Y el precio de la gasolina, ambos reales 
#sobre un año determinado, añadan una línea de ajuste lineal, título, labels y 
#demás elementos que permitan una gráfica autocontenida. Expliquen e interpreten 
#en el documento los elementos más importantes de la base de datos.

meses <- c("Ene", "Feb", "Mar", "Abr", "May", "Jun", "Jul", "Ago", "Sep", "Oct",
           "Nov", "Dic")

grafica_2_2 <- precios_finales4 %>%
  filter(año == 2023) %>%
  ggplot(aes(x= carbon_2018_12_transformada,y = gasolina_2018_12_transformada)) + 
  labs(
    title = "Precios Carbón y Gasolina para el año 2023", subtitle = 
    "Ajustados a inflación (base Dibiembre 2018)") +
  xlab("Precio Carbón") +
  ylab("Precio Gasolina") +
  geom_point() + 
  geom_text_repel(aes(label = meses)) +
  geom_smooth(method = "lm", formula = y ~ x)

print(grafica_2_2)

#2.3. Presenten una gráfica de serie de tiempo con el precio real del Carbón, 
#Gas Natural, Petróleo y Gasolina Corriente para un mismo año, asegúrense de que 
#tenga el título, labels, colores y demás elementos que permitan una gráfica 
#autocontenida. Expliquen e interpreten en el documento los elementos más 
#importantes de la base de datos.

#Cambiamos los precios de formato wide a formato long

melt_precios <- melt(precios_finales4, id.vars = c("año","mes"))

grafica_2_3 <- ggplot(data = melt_precios %>% 
        subset(año == "2020" & as.numeric(variable) %in% c(6,7,8,9)), 
        aes(x = mes, y=value, group = variable, colour = variable)) +
        theme_bw() +  labs(y = "Precio ajustado a Inflación (b. Dic. 2018)",
                           x = "Mes",
                           title = "Precios Hidrocarburos para el año 2020") +
        scale_color_discrete(name = " ", labels=c('Carbón', 'Gas Natural', 
                                                  'Gasolina','Petróleo')) + 
        geom_line()
  
print(grafica_2_3)
  
#2.4. Realicen una visualización de tipo “heatmap” donde puedan identificar el 
#cambio mensual del precio del Carbón, Petróleo y Gas Natural para cada uno de 
#los años.

#Renombramos las variables para mejorar la visualización final.

levels(melt_precios$variable) <-c("Nominal Carbón",
                                  "Nominal Gas Natural",
                                  "Nominal Gasolina",
                                  "Nominal Petróleo",
                                  "Índice",
                                  "Carbón",
                                  "Gas Natural",
                                  "Gasolina",
                                  "Petróleo")

#Calculamos los cortes de los intervalos de la variable values, que contiene
#los precios de los hidrocarburos.

breaks <- classIntervals(melt_precios$value, n = 10, style = "jenks")$brks

#Creamos las etiquetas de cada intervalo.

etiquetas <- c()

for (i in 1:(length(breaks) -1)) {
  etiquetas[i] <- paste("(", breaks[i], "-", breaks[i+1], "]")
}

#Establecemos la paleta de colores a utilizar.

colores <- brewer.pal((length(breaks) -1), "RdYlBu")

#Creamos la variable Intervalo, que va a otorgarle un nivel a cada precio.

melt_precios$Intervalo <- cut(melt_precios$value, breaks = breaks)

#Graficamos.

grafica_2_4 <- ggplot(melt_precios %>%
       subset(as.numeric(variable) %in% c(6,7,8,9)),
       aes(x = mes, y = año, fill = Intervalo)) + geom_tile() +
       labs(y = "Año", x = "Mes", title = "Histórico de Cambio en Precios Hidrocarburos") +
       scale_fill_manual(values = colores, labels = etiquetas, name =
                           "Intervalo de Precio") +
       facet_wrap(vars(variable))

print(grafica_2_4)