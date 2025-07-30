#ggplot2 installieren
#install.packages("ggplot2")
#install.packages("stringr")
library(tidyverse)

#Histogramme für die Latenzen
latenz_alle <- read.csv('Latenzen.csv', sep=';', fileEncoding='latin1', check.names=F)

latenz_alle <- latenz_data
class(latenz_alle$Gesamtlatenz)
#Daten korrekt aufbereiten 
latenz_alle <- latenz_alle %>%
  rename("Erkenntnislatenz" = "ï»¿Erkenntnislatenz")

latenz_alle$Gesamtlatenz <-gsub(",", ".", (latenz_alle$Gesamtlatenz))
latenz_alle$Handlungslatenz <-gsub(",", ".", (latenz_alle$Handlungslatenz))
latenz_alle$Erkenntnislatenz <-gsub(",", ".", (latenz_alle$Erkenntnislatenz))
latenz_alle$Gesamtlatenz <- as.numeric(latenz_alle$Gesamtlatenz)
latenz_alle$Handlungslatenz <- as.numeric(latenz_alle$Handlungslatenz)
latenz_alle$Erkenntnislatenz <- as.numeric(latenz_alle$Erkenntnislatenz)


#Histogram Gesamtlatenz
plot_GL <- ggplot(latenz_alle, aes(x=Gesamtlatenz)) +
  geom_histogram(binwidth = 10, fill = "deepskyblue4", color = "white") +
  theme (panel.background = element_rect(fill = "white"), # Background color of plotting area
         panel.grid.major.y=element_line(color="gray90"), # Major horizontal grid lines
         panel.grid.minor.y=element_line(color="gray90"), # Minor horizontal grid lines
         panel.grid.major.x=element_blank(),              # Remove major vertical grid lines
         panel.grid.minor.x=element_blank(),          
         axis.line.x=element_line(color="gray90"),
  )+
  scale_y_continuous(breaks=seq(0, 15, by = 3), limits=c(0,15), expand = c(0,0))+
  scale_x_continuous(breaks=seq(0, 1600, by = 52), limits=c(0, 1600)) +
  labs(title = "Gesamtlatenz", x = "Wochen", y = "Absolute Häufigkeit")

plot_GL
#Histogram Erkenntnislatenz
plot_EL <- ggplot(latenz_alle, aes(x=Erkenntnislatenz)) +
  geom_histogram(binwidth = 6, fill = "maroon4", color = "white") +
  theme (panel.background = element_rect(fill = "white"), # Background color of plotting area
         panel.grid.major.y=element_line(color="gray90"), # Major horizontal grid lines
         panel.grid.minor.y=element_line(color="gray90"), # Minor horizontal grid lines
         panel.grid.major.x=element_blank(),              # Remove major vertical grid lines
         panel.grid.minor.x=element_blank(),          
         axis.line.x=element_line(color="gray90"),
  )+
  scale_y_continuous(breaks=seq(0, 9, by = 2), limits=c(0,9), expand = c(0,0))+
  scale_x_continuous(breaks=seq(0, 650, by = 52), limits=c(0, 650)) +
  labs(title = "Erkenntnislatenz", x = "Wochen", y = "Absolute Häufigkeit")

#Histogram Hanldungslatenz
plot_HL <- ggplot(latenz_alle, aes(x=Handlungslatenz)) +
  geom_histogram(binwidth = 13, fill = "darkgreen", color = "white") +
  theme (panel.background = element_rect(fill = "white"), # Background color of plotting area
         panel.grid.major.y=element_line(color="gray90"), # Major horizontal grid lines
         panel.grid.minor.y=element_line(color="gray90"), # Minor horizontal grid lines
         panel.grid.major.x=element_blank(),              # Remove major vertical grid lines
         panel.grid.minor.x=element_blank(),          
         axis.line.x=element_line(color="gray90"),
  )+
  
  scale_y_continuous(breaks=seq(0, 13, by = 2), limits=c(0,13), expand = c(0,0))+
  scale_x_continuous(breaks=seq(-104, 1600, by = 52), limits=c(-104, 1600)) +
  labs(title = "Handlungslatenz", x = "Wochen", y = "Absolute Häufigkeit")

#alle anzeigen lassen
plot_HL
plot_EL
plot_GL
