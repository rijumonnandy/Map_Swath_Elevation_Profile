#SWATH

setwd("C:/Users/Rijumon/Documents/ArcGIS/Projects/MyProject")
DEM <- read.csv("DEM1.csv")
DEM$latitude2 <- round(DEM$latitude2, digits = 2)
newDEM2 <- DEM[order(DEM$latitude2),]
newDEM <- data.frame(newDEM2$latitude2[1],newDEM2$grid_code[1],newDEM2$grid_code[1],newDEM2$grid_code[1])
colnames(newDEM)<- list("long","mean","min","max")

#reorganization of dataframe
z=1
n=1
for(i in 1:4158303){
  if(newDEM2$latitude2[i] == newDEM$long[z]){
    if(newDEM2$grid_code[i] > newDEM$max[z]){
      newDEM$max[z] = newDEM2$grid_code[i]
    }
    
    if(newDEM2$grid_code[i] < newDEM$min[z]){
      newDEM$min[z] = newDEM2$grid_code[i]
    }
    newDEM$mean[z] = ((newDEM$mean[z]*n) + newDEM2$grid_code[i])/(n+1)
    n = n + 1
  }
  else{
    n=1
    newDEM <- rbind(newDEM,c(newDEM2$latitude2[i],newDEM2$grid_code[i],newDEM2$grid_code[i],newDEM2$grid_code[i]))
    z=z+1
  }
}
library (ggplot2)
library(dplyr)
Swath <- read.csv("SWATHdone")
ggplot(Swath, aes(long,mean))+geom_line(size = 1)+geom_line(Swath, mapping = aes(x=long,y=min), color = "red", size = 1)+geom_line(Swath, mapping = aes(x=long,y=max), color = "green", size = 1)+theme(panel.background = element_rect(fill = "white", size = 1, linetype = "solid"),plot.title = element_text(hjust = 0.5),axis.line = element_line(colour = "black", size = 0.5),axis.ticks = element_line(colour = "black", size = 0.5),axis.text = element_text(size = 12),aspect.ratio = 0.4)+ggtitle("Elevation Profile")+xlab("")+ylab("")+scale_x_continuous(breaks = scales::pretty_breaks(n = 10))
#for shaded diagram
ggplot(Swath, aes(long,mean))+geom_line(size = 1)+theme(panel.background = element_rect(fill = "white", size = 1, linetype = "solid"),plot.title = element_text(hjust = 0.5),axis.line = element_line(colour = "black", size = 0.5),axis.ticks = element_line(colour = "black", size = 0.5),axis.text = element_text(size = 12),aspect.ratio = 0.4)+ggtitle("Elevation Profile")+xlab("")+ylab("")+scale_x_continuous(breaks = scales::pretty_breaks(n = 10))+geom_ribbon(Swath,mapping = aes(ymin=min,ymax=max),fill="grey",alpha = 0.5)

#Fig3 Proj2
tran1<-read.csv("tran2.csv")
newDEM2<-tran1[order(tran1$POINT_X),]
newDEM <- data.frame(newDEM2$POINT_X[1],newDEM2$grid_code[1],newDEM2$grid_code[1],newDEM2$grid_code[1])
colnames(newDEM)<- list("long","mean","min","max")
z=1
n=1
for(i in 1:nrow(newDEM2)){
  if(newDEM2$POINT_X[i] == newDEM$long[z]){
    if(newDEM2$grid_code[i] > newDEM$max[z]){
      newDEM$max[z] = newDEM2$grid_code[i]
    }
    
    if(newDEM2$grid_code[i] < newDEM$min[z]){
      newDEM$min[z] = newDEM2$grid_code[i]
    }
    newDEM$mean[z] = ((newDEM$mean[z]*n) + newDEM2$grid_code[i])/(n+1)
    n = n + 1
  }
  else{
    n=1
    newDEM <- rbind(newDEM,c(newDEM2$POINT_X[i],newDEM2$grid_code[i],newDEM2$grid_code[i],newDEM2$grid_code[i]))
    z=z+1
  }
}
Swath<-read.csv("Fig3Sw.csv")
