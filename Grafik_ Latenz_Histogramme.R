#ggplot2 installieren
#install.packages("ggplot2")
#install.packages("stringr")
library(tidyverse)

#Histogramme für die Latenzen
#latenz_alle <- read.csv('Latenzen.csv', sep=';', fileEncoding='latin1', check.names=F)
latenz_data <- read_csv("latenz_data_complete.csv")

latenz_alle <- latenz_data


####### Histogram Gesamtlatenz #######
plot_GL <- ggplot(latenz_alle, aes(x=Gesamtlatenz)) +
  geom_histogram(aes(y=..density..), binwidth = 52, fill = "deepskyblue4", color = "white", alpha = 0.7) +
  geom_density(color = "maroon4", size = 0.8) +
  theme (panel.background = element_rect(fill = "white"), # Background color of plotting area
         panel.grid.major.y=element_line(color="gray90"), # Major horizontal grid lines
         panel.grid.minor.y=element_line(color="gray90"), # Minor horizontal grid lines
         panel.grid.major.x=element_blank(),              # Remove major vertical grid lines
         panel.grid.minor.x=element_blank(),          
         axis.line.x=element_line(color="gray90"),
         #axis.text.y = element_blank(),
         #axis.ticks.y = element_blank(),
         plot.title = element_text(size = 34, hjust = 0.5, color = "grey20", face = "bold"),
         axis.text.x = element_text(size = 20, color = "grey30"),
         axis.title.x = element_text(size = 30, color = "grey30"),
         )+
  scale_x_continuous(limits = c(-52, 1600),
                     breaks = c(0, 52, 104, 156, 208, 260, 312, 364, 416, 468, 520, 624, 728, 780, 832, 988, 1040, 1560)) +
  labs(title = "", x = "Gesamtlatenz in Wochen", y = "Absolute Häufigkeit")

n <- nrow(latenz_alle)
bw <- 26

abs_plot_GL <- ggplot(latenz_alle, aes(x = Gesamtlatenz)) +
  geom_histogram(binwidth = bw, boundary = 0, fill = "deepskyblue4", color = "white", alpha = 0.7) +
  geom_density(aes(y = after_stat(density) * n * bw), color = "maroon4", size = 0.8) +
  theme(panel.background = element_rect(fill = "white"),
        panel.grid.major.y = element_line(color = "gray90"),
        panel.grid.minor.y = element_line(color = "gray90"),
        panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank(),
        axis.line.x = element_line(color = "gray90"),
        plot.title = element_text(size = 34, hjust = 0.5, color = "grey20", face = "bold"),
        axis.text.x = element_text(size = 22, color = "grey30", margin = margin(t = 8)),
        axis.title.x = element_text(size = 30, color = "grey30", margin = margin(t = 8)),
        axis.text.y = element_text(size = 22, color = "grey30", margin = margin(l = 8, r = 8)),
        axis.title.y = element_text(size = 30, color = "grey30"),
        axis.ticks.length = unit(8, "pt")
  ) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.05)),
                     limits = c(0, 1600),
                     breaks = c(0, 52, 104, 156, 208, 260, 312, 364, 416, 468, 520, 624, 728, 936, 1040, 1144, 1248, 1352, 1456, 1560)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(title = "", x = "Gesamtlatenz in Wochen", y = "Absolute Häufigkeit")

#plot_GL
ggsave("Histogramm_Gesamtlatenz_A.svg", abs_plot_GL, width = 24, height = 10)

####### Histogram Erkenntnislatenz #######
plot_EL <- ggplot(latenz_alle, aes(x=Erkenntnislatenz)) +
  geom_histogram(aes(y=..density..), binwidth = 52, fill = "deepskyblue3", color = "white", alpha = 0.7) +
  geom_density(color = "maroon4", size = 0.8) +
  theme (panel.background = element_rect(fill = "white"), # Background color of plotting area
         panel.grid.major.y=element_line(color="gray90"), # Major horizontal grid lines
         panel.grid.minor.y=element_line(color="gray90"), # Minor horizontal grid lines
         panel.grid.major.x=element_blank(),              # Remove major vertical grid lines
         panel.grid.minor.x=element_blank(),          
         axis.line.x=element_line(color="gray90"),
         axis.text.y = element_blank(),
         axis.ticks.y = element_blank(),
         plot.title = element_text(size = 34, hjust = 0.5, color = "grey20", face = "bold"),
         axis.text.x = element_text(size = 22, color = "grey30"),
         axis.title.x = element_text(size = 30, color = "grey30")
  )+
  scale_x_continuous(limits=c(-220, 1600),
                     breaks = c(-110, -52, 0, 52, 104, 156, 208, 260, 312, 416, 468, 520, 572, 624, 780, 936, 1553)) +
  labs(title = "Häufigkeitsverteilung der Erkenntnislatenz", x = "Erkenntnislatenz in Wochen", y = "")

plot_EL
ggsave("Histogramm_Erkenntnislatenz.svg", plot_EL, width = 24, height = 12)  

####### Histogram Hanldungslatenz #######
plot_HL <- ggplot(latenz_alle, aes(x=Handlungslatenz)) +
  geom_histogram(aes(y=..density..), binwidth = 13, fill = "deepskyblue3", color = "white", alpha = 0.7) +
  geom_density(color = "maroon4", size = 0.8) +
  theme (panel.background = element_rect(fill = "white"), # Background color of plotting area
         panel.grid.major.y=element_line(color="gray90"), # Major horizontal grid lines
         panel.grid.minor.y=element_line(color="gray90"), # Minor horizontal grid lines
         panel.grid.major.x=element_blank(),              # Remove major vertical grid lines
         panel.grid.minor.x=element_blank(),          
         axis.line.x=element_line(color="gray90"),
         axis.text.y = element_blank(),
         axis.ticks.y = element_blank(),
         plot.title = element_text(size = 34, hjust = 0.5, color = "grey20", face = "bold"),
         axis.text.x = element_text(size = 22, color = "grey30"),
         axis.title.x = element_text(size = 30, color = "grey30")
  )+
  scale_x_continuous(limits=c(-13, 613),
                     breaks = c(0, 13, 26, 39, 52, 65, 78, 91, 104, 156, 221, 260, 299, 364, 416, 468, 546, 600)) +
  labs(title = "Häufigkeitsverteilung der Handlungslatenz", x = "Handlungslatenz in Wochen", y = "")

plot_HL
ggsave("Histogramm_Handlungslatenz.svg", plot_HL, width = 24, height = 12)  
