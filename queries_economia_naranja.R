
# Check data structure
str(orangeec)

#Set variables and print function
note_corte1 <- 0.3
note_corte2 <- 0.3
note_corte3 <- 0.3

note_1 <- 4.0
note_2 <- 4.0
note_3 <- 3.0

note_c_1 <- note_corte1 * note_1
note_c_2 <- note_corte2 * note_2
note_c_3 <- note_corte3 * note_3

nota_final <- note_c_1 + note_c_2 + note_c_3
nota_final

#Validate the data type of each variable(after the $)
class(orangeec$Country)

summary(orangeec)

#Vectores
#Declaracion y suma de vectores numericos
tiempo_internet <- c(25, 5, 10, 15, 10)
tiempo_lectura <- c(30, 10, 5, 10, 15)
tiempo_aprendizaje <- tiempo_internet + tiempo_lectura
tiempo_aprendizaje

#Declaración vectores string
dias_aprendizaje <- c("Lunes","Martes", "Miercoles", "Jueves", "Viernes")
dias_aprendizaje

#Declración vectores booleanos
dias_mas_20min <- c(TRUE, FALSE, FALSE, TRUE, TRUE)
dias_mas_20min

#Suma de vectores
total_tiempo_aprendizaje <- sum(tiempo_internet)
total_tiempo_aprendizaje
total_tiempo_lectura <- sum(tiempo_lectura)
total_tiempo_lectura
total_tiempo_adicional <- total_tiempo_aprendizaje + total_tiempo_lectura
total_tiempo_adicional


# matrices
tiempo_matrix <- matrix(c(tiempo_internet,tiempo_lectura),
                        nrow = 2, byrow = TRUE)

dias <- dias_aprendizaje
tiempo <- c("Tiempo internet", "Tiempo lectura")

colnames(tiempo_matrix) <- dias
rownames(tiempo_matrix) <- tiempo

tiempo_matrix

colSums(tiempo_matrix)

#agregar filas
final_matrix <- rbind(tiempo_matrix, "tiempo adicional" = c(10,15,30,5,0))
final_matrix

colSums(final_matrix)

#agregando columnas
final_matrix <- cbind(final_matrix, sabado = c(10, 12, 20))
final_matrix

#EDA scaterplot
plot(orangeec$Unemployment ~ orangeec$Education.invest...GDP, 
     xlab="Inversión en educación", 
     ylab = "Desempleo", 
     main="Relación inversión en educación y desempleo")

plot(orangeec$GDP.PC ~ orangeec$Creat.Ind...GDP, 
     xlab="Aporte economia naranja al PIB", 
     ylab = "PIB per capita", 
     main="Relación economia naranja y PIB per capita")


ggplot()+geom_histogram(data=orangeec, 
                        aes (x=Internet.penetration...population), fill="purple", color="orange", 
                        binwidth= 5 )+
  scale_x_continuous(breaks = seq(40, max(100), 5))+
  labs(x="Penetración internet (%) de la población", y="Cantidad de paises",
       tittle="Penetración de internet en paises LATAM")+
  theme(legend.position = "none")+
  theme(panel.background = element_blank(),panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())


economy <- mean(orangeec$GDP.PC)
economy

orangeec<-orangeec%>%
  mutate(Strong_economy=ifelse(`GDP.PC`<economy,
                               "Por debajo de promedio pib per cápica",
                               "sobre arriba promedio pib per capita"))

ggplot(orangeec, aes(x=Strong_economy, y=`Creat Ind % GDP`,
                     fill=Strong_economy))+
  geom_boxplot(alpha=0.4)+
  labs(x="Tipo de pais", y="Aporte economia naranja al pib",
       title = "Aporte economia naranja en pib paises latamcon alto y bajo pib per capita")+
  
  theme(legend.position = "none")+
  theme(panel.background = element_blank(),panel.grid.major=element_blank(),
        panel.grid.minor=element_blank())

##
ggplot(orangeec, aes(x=Strong_economy, y=`Internet penetration % population`,
                     fill=Strong_economy))+
  geom_boxplot(alpha=0.4)+
  labs(x="Tipo de pais", y="Penetracion de internet(%)",
       title = "Penetracion de internet en paises Latam con 
         alto y bajo pib per capita")+
  
  theme(legend.position = "none")+
  theme(panel.background = element_blank(),panel.grid.major=element_blank(),
        panel.grid.minor=element_blank())



library(plotly)
my_graph <- ggplot(orangeec, aes(Internet.penetration...population,
                                 Creat.Ind...GDP, label=orangeec$Country))+
  geom_point()+
  labs(x="Penetración Internet", y="Aporte economia naranja",
       title = "Penetración Internet y aporte economia naranja")
my_graph
p = ggplotly(my_graph)
p


ggplot(orangeec, aes(x= GDP.PC, y= Median.age, colour="blue", label=Country))+
  geom_point() +geom_text(aes(label=Country),hjust=0, vjust=0)+
  theme(legend.position = "none")+
  theme(panel.background = element_blank(),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())

ggplot(orangeec, aes(x= orangeec$`GDP PC`, y= orangeec$`Median age`, label=Country))+
  geom_point() +
  geom_smooth()+
  geom_text()+
  labs(x='PIB Per Cápita', y='Edad media',
       title='Relación entre PIB per cápita y edad media por países')

theme(legend.position = "none")