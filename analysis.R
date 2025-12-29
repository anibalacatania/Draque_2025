library(SensoMineR)
library(readxl)
library(missMDA)
library(lmerTest)
library(predictmeans)
library(tidyverse)
library(readxl)
data <- read_excel("data_rata.xlsx")
# wrangling data

data<- datos#import data
data$sesion<-as.factor (data$sesion)
data$producto<-as.factor(data$producto)
data$panelista<-as.factor(data$panelista)


data<-as.data.frame(data)



data2 <- data %>% 
  mutate(across(4:ncol(.), ~ replace(., is.na(.), 0)))

str(data2)


cod_sesion1 <- c(
  "1" = "Cordero con piel de lobo",
  "2" = "Portillo",
  "3" = "Killka",
  "4" = "Santa Julia",
  "5" = "Luigi Bosca",
  "6" = "Rutini",
  "7" = "Escorihuela Gascón",
  "8" = "Trumpeter",
  "9" = "Angelica Zapata",
  "10" = "Pequeñas Producciones",
  "11" = "El Enemigo",
  "12" = "DV Catena Nicasia"
)

cod_sesion2 <- c(
  "1" = "El Enemigo",
  "2" = "Escorihuela Gascón",
  "3" = "Santa Julia",
  "4" = "DV Catena Nicasia",
  "5" = "Pequeñas Producciones",
  "6" = "Cordero con piel de lobo",
  "7" = "Killka",
  "8" = "Luigi Bosca",
  "9" = "Rutini",
  "10" = "Angelica Zapata",
  "11" = "Portillo",
  "12" = "Trumpeter"
)
data2 <- data2 %>% 
  mutate(producto = case_when(
    sesion == 1 ~ recode(as.character(producto), !!!cod_sesion1),
    sesion == 2 ~ recode(as.character(producto), !!!cod_sesion2),
    TRUE ~ as.character(producto)   # si hubiera otras sesiones
  ))



data2 <- data2 %>% 
  mutate(
    calidad = case_when(
      producto %in% c(
        "Cordero con piel de lobo",
        "Portillo",
        "Killka",
        "Santa Julia"
      ) ~ "Varietal",
      
      producto %in% c(
        "Luigi Bosca",
        "Rutini",
        "Escorihuela Gascón",
        "Trumpeter"
      ) ~ "Reserva",
      
      producto %in% c(
        "Angelica Zapata",
        "Pequeñas Producciones",
        "El Enemigo",
        "DV Catena Nicasia"
      ) ~ "Gran Reserva",
      
      TRUE ~ NA_character_      # por si queda algún caso sin clasificar
    )
  )


data2 <- data2 %>% 
  select(calidad, everything())




plot<- panellipse(data2,col.p=1,col.j=2,firstvar=5, level.search.desc =0.05,graph.type = "ggplot")

plot$graph$plotIndEll+
  theme(aspect.ratio = 1) +labs(title="")+
  theme(axis.title.y = element_text(hjust = 0.5))+
  theme(axis.title.x = element_text(hjust = 0.5))+

  stat_ellipse(type = "t")

plot$graph$plotVarVariab+ theme(legend.position = "none")+
  labs(title="")+
  theme(axis.title.y = element_text(hjust = 0.5))+
  theme(axis.title.x = element_text(hjust = 0.5))












# ##### producto

 res.panelperf <- panelperf(data,firstvar=5,formul="~Producto+panelista+sesion+panelista:Producto+panelista:sesion+Producto:sesion",random=T)
 coltable(res.panelperf$p.value[order(res.panelperf$p.value[,1]),],col.lower="gray", level.lower = 0.05,cex=0.8)


 #poder de Discrimination
 str(data)
 res.paneliperf <- paneliperf(data,formul="~Producto+panelista+ sesion+Producto:panelista+Producto:sesion+panelista:sesion", formul.j="~Producto+sesion",col.j=3,firstvar=5,synthesis=TRUE)
 names(res.paneliperf)
 res.magicsort <- magicsort(res.paneliperf$prob.ind,method="median")
 round(res.magicsort,3)
 coltable(round(res.magicsort,2),level.lower=0.05,level.upper=0.06, col.lower="gainsboro",col.upper="gray",cex = 0.5, nbcol=16)
 write.table(round(res.magicsort,3),"poderdiscri.csv",row.names = TRUE)
 #Acuerdo de los panelistas
 res.paneliperf <- paneliperf(data,formul="~Producto+panelista+ sesion+Producto:panelista+Producto:sesion+panelista:sesion", formul.j="~Producto+sesion",col.j=3,firstvar=5,synthesis=TRUE)
 names(res.paneliperf)
 res.magicsort <- magicsort(res.paneliperf$agree.ind,method="median")
 round(res.magicsort,3)
 coltable(round(res.magicsort,2),level.lower=-0.001,level.upper=0.80, col.lower="gainsboro",col.upper="gray",cex = 0.5,nbcol=16)
 write.table(round(res.magicsort,3),"poderdiscri.csv",row.names = TRUE)
 
 #Repetibilidad
 res.paneliperf <- paneliperf(data,formul="~Producto+panelista+ sesion+Producto:panelista+Producto:sesion+panelista:sesion", formul.j="~Producto+sesion",col.j=3,firstvar=5,synthesis=TRUE)
 names(res.paneliperf)
 res.magicsort <- magicsort(res.paneliperf$res.ind,method="median")
 round(res.magicsort,3)
 coltable(round(res.magicsort,2),level.lower=0.001,level.upper=1.96, col.lower="gainsboro",col.upper="gray",cex = 0.5,nbcol=16)

 
library(agricolae)
aov <- aov(data$Durazno ~ Producto+panelista+ sesion+Producto:panelista+Producto:sesion+panelista:sesion, data = data)
lsd <- LSD.test(aov, "Producto", p.adj = "bonferroni", alpha=0.1)
bar.group(lsd$groups, col="blue", border = "blue", density=30,cex.names = 0.6, ylim=c(0,3))

