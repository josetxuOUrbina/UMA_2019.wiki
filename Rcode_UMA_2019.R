####################################################
### Rcode_UMA_2019.R
####################################################

# Paquetes
library(ggplot2)

# Mantenimiento directorio de trabajo
getwd()       #¿cuál es el directorio de trabajo
?setwd()      #¿cómo cambiar directorio de trabajo
objects()     #objetos en directorio de trabajo
rm(list=ls()) #limpiar directorio de trabajo
objects()     #objetos directorio de trabajo

# Datos
datos <- read.csv('/media/josetxu/Seagate Expansion Drive/Segurtasun_2016_20160516/2019/UMA_2019/UMA_2019_20190124/input/datos_uma_2019.csv')

# Explorar datos
#dim(datos)
#str(datos)
#head(datos)
#tail(datos)
#unique(datos$age)

# Gráfico curva de captura observada
ggplot(datos,aes(x=age,y=log(number)))+
  geom_point(colour='red',size=4)+
  scale_x_continuous(name='edad',
                     breaks=seq(1,15,1))

# Gráfico curva de captura observada
# Tamaño puntos proporcional al número de individuos
#ggplot(datos,aes(x=age,y=log(number)))+
#  geom_point(aes(size=log(number)))+
#  scale_x_continuous(name='edad',
#                     breaks=seq(1,15,1))


# Estimar Z. Edades [5-12]
# Valor de la pendiente de la regresión
# Cambiar de signo y ajustar el resultado a 2 decimales
round(
  -coef(
    lm(log(number)~ age,data=
                 datos[datos$age > 4 & datos$age < 13,  , ]))[2],
  digits=2)

# Gráfico correspondiente
ggplot(datos,aes(x=age,y=log(number))) +
  geom_point(shape = 21, colour = "black", fill = "white",
             size = 4, stroke = 0.5) +
  scale_x_continuous(breaks = seq(0,15,1)) + 
  scale_y_continuous(breaks = seq(4.0,7.0,0.5)) + 
  labs(y = expression(paste("log"[e],"(numbers)")))+  
  geom_point(data = datos[datos$age > 4 & datos$age < 13, ],
             shape = 21, colour = "black", fill = "red",
             size = 4, stroke = 0.5) +
  geom_smooth(data = datos[datos$age > 4 & datos$age < 13 , ],
              method = 'lm', se = FALSE, colour='red') + 
  annotate("text", label = "Z = 0.21 [5-12]",
           x = 11, y = 6.0, size = 4, colour = "red",fontface='bold')

# Estimar tasa de supervivencia anual (S) y tasa de mortalidad anual (H)
# S = e^(-Z)
exp(round(coef(lm(log(number)~ age,
                  data= datos[datos$age > 4 & datos$age < 13,  , ]))[2], digits=2))

# H = 1 - e^(-Z)
round(
1-(exp(round(coef(lm(log(number)~ age,
                  data= datos[datos$age > 4 & datos$age < 13,  , ]))[2], digits=2))),
digits=2)


