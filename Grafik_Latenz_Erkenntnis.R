#ggplot2 installieren
#install.packages("tidyverse")
library(tidyverse)

#working directory einstellen
#setwd('C:/Users/ann-k/sciebo/Arbeit/08 Promotion/05_Q2&3 2024 - BAs & Empra/Ergebnisse')

#datensatz einlesen
latenz_alle <- read.csv('Latenzen.csv', sep=';', fileEncoding='latin1', check.names=F)
latenz_alle <- latenz_alle %>%
  rename("Erkenntnislatenz" = "ï»¿Erkenntnislatenz")

#daten vorbereiten
latenz_alle$Gesamtlatenz <-gsub(",", ".", (latenz_alle$Gesamtlatenz))
latenz_alle$Handlungslatenz <-gsub(",", ".", (latenz_alle$Handlungslatenz))
latenz_alle$Erkenntnislatenz <-gsub(",", ".", (latenz_alle$Erkenntnislatenz))
latenz_alle$Gesamtlatenz <- as.numeric(latenz_alle$Gesamtlatenz)
latenz_alle$Handlungslatenz <- as.numeric(latenz_alle$Handlungslatenz)
latenz_alle$Erkenntnislatenz <- as.numeric(latenz_alle$Erkenntnislatenz)

latenz_alle$Erkenntnis <- as.factor(latenz_alle$Erkenntnis)

#semantische Labels erstellen

Erkenntnis_label <- c("1" = "Ich hatte eigenständig diese Erkenntnis", "2" = "Mich hat eine Bezugsperson darauf gebracht", "3" = "Ich wurde von einer Fachperson darauf gebracht", "4" = "Durch Informationssuche", "5" = "Sonstiges")
Erkenntnis_label <- str_wrap(as.character(Erkenntnis_label), width = 30)

#latenz_alle <- latenz_data_complete

#kombinierten Plot für Erkenntnis erstellen
Erkenntnis_Latenz <- ggplot(latenz_alle, aes(x = factor(Erkenntnis))) +
  geom_hline(yintercept = 206/30, color = "skyblue3", linewidth = 1, alpha = 0.5) +
  # Bar graph for counts on primary y-axis
  geom_bar(aes(y = ..count..), stat = "count", fill = "darkorange", alpha = 0.5) +
  # Boxplots on secondary y-axis
  geom_boxplot(aes(y = Gesamtlatenz / (1620/60)), fill = "lightblue", color = "skyblue4", width=0.4) + #definiert die Boxplots
  stat_boxplot(aes(y = Gesamtlatenz / (1620/60)), geom = "errorbar", color = "skyblue4", width=0.2) + #fügt errorbars hinzu
  stat_summary(aes(y = Gesamtlatenz / (1620/60)), fun.y=mean, geom="point", shape=1, size=2, color="skyblue4") +
  # Adjust scales
  scale_y_continuous(
    name = "Häufigkeit der Nennungen", breaks=seq(0, 60, by = 10),
    limits = c(0, 60),
    sec.axis = sec_axis(~ . * (1620/60), name="Gesamtlatenz in Wochen", breaks=seq(0, 1620, by = 270)) #definiert die zwei y-Achsen
  ) +
  scale_x_discrete(labels = Erkenntnis_label) +
  theme(text = element_text(family = "Times New Roman"),
        plot.title = element_text(size = 28),
        axis.text.x = element_text(size=12, angle = 0, hjust = 0.5,margin=margin(t=-15), color="grey30"),
        axis.text.y.left = element_text(size=12, color="darkorange4"),
        axis.text.y.right = element_text(size=12, color="skyblue4"),
        axis.title.y.left = element_text(size = 16, color="darkorange4"),
        axis.title.y.right = element_text(size = 16, color="skyblue4"),
        axis.title.x=element_text(size=16, color="grey30"),
        axis.ticks.x = element_blank(),
        axis.ticks.y.left = element_blank(),
        axis.ticks.y.right = element_blank(),
        plot.background = element_rect(fill = "white"),  # Background color of entire plot
        panel.background = element_rect(fill = "white"), # Background color of plotting area
        panel.grid.major.y=element_line(color="gray90"), # Major horizontal grid lines
        panel.grid.minor.y=element_line(color="gray90"), # Minor horizontal grid lines
        panel.grid.major.x=element_blank(),              # Remove major vertical grid lines
        panel.grid.minor.x=element_blank()               # Remove minor vertical grid lines
  ) +
  labs(title = "Gesamtlatenz x Erkenntnis", x = "Erkenntnis")

Erkenntnis_Latenz

#Experiment - zwei Boxplots pro Balken

legende_dummy <- factor(c("Erkenntnislatenz", "Handlungslatenz"))

#kombinierten Plot für Erkenntnis erstellen
Erkenntnis_Latenz2 <- ggplot(latenz_alle, aes(x = factor(Erkenntnis))) +
  geom_hline(yintercept = 48/17, color = "lightgreen", linewidth = 1, alpha = 0.7) +
  geom_hline(yintercept = 157/17, color = "plum2", linewidth = 1, alpha = 0.7) +
  # Bar graph for counts on primary y-axis
  geom_bar(aes(y = ..count..), stat = "count", fill = "skyblue2", alpha = 0.5) +
  # Boxplots on secondary y-axis
  geom_boxplot(aes(y = Erkenntnislatenz / (1000/60)), fill = "lightgreen", color = "darkgreen", width=0.3, position=position_nudge(x=-0.2), show.legend = TRUE) + #definiert die Boxplots
  stat_boxplot(aes(y = Erkenntnislatenz / (1000/60)), geom = "errorbar", color = "darkgreen", width=0.2, position=position_nudge(x=-0.2)) + #fügt errorbars hinzu
  stat_summary(aes(y = Erkenntnislatenz / (1000/60)), fun.y=mean, geom="point", shape=21, size=2, color="darkgreen", position=position_nudge(x=-0.2)) +
  geom_boxplot(aes(y = Handlungslatenz / (1000/60)), fill = "plum2", color = "orchid4", width=0.3, position=position_nudge(x=0.2), show.legend = TRUE) + #definiert die Boxplots
  stat_boxplot(aes(y = Handlungslatenz / (1000/60)), geom = "errorbar", color = "orchid4", width=0.2, position=position_nudge(x=0.2)) + #fügt errorbars hinzu
  stat_summary(aes(y = Handlungslatenz / (1000/60)), fun.y=mean, geom="point", shape=21, size=2, color="orchid4", position=position_nudge(x=0.2)) +
  # Adjust scales
  scale_y_continuous(
    name = "Häufigkeit der Nennungen", breaks=seq(0, 60, by = 10),
    limits = c(0, 60),
    sec.axis = sec_axis(~ . * (1000/60), name="Latenz in Wochen", breaks=seq(0, 1000, by = 100)) #definiert die zwei y-Achsen
  ) +
  scale_x_discrete(labels = Erkenntnis_label) +
  # legende erstellen aus dummy Variable
  theme(text = element_text(family = "Times New Roman"),
        plot.title = element_text(size = 28),
        axis.text.x = element_text(size=12, angle = 0, hjust = 0.5,margin=margin(t=-15), color="grey30"),
        axis.text.y.left = element_text(size=12, color="skyblue4"),
        axis.text.y.right = element_text(size=12, color="skyblue4"),
        axis.title.y.left = element_text(size = 16, color="skyblue4"),
        axis.title.y.right = element_text(size = 16, color="skyblue4"),
        axis.title.x=element_text(size=16, color="grey30"),
        axis.ticks.x = element_blank(),
        axis.ticks.y.left = element_blank(),
        axis.ticks.y.right = element_blank(),
        plot.background = element_rect(fill = "white"),  # Background color of entire plot
        panel.background = element_rect(fill = "white"), # Background color of plotting area
        panel.grid.major.y=element_line(color="gray90"), # Major horizontal grid lines
        panel.grid.minor.y=element_line(color="gray90"), # Minor horizontal grid lines
        panel.grid.major.x=element_blank(),              # Remove major vertical grid lines
        panel.grid.minor.x=element_blank(),              # Remove minor vertical grid lines
        legend.position = "right") +
  labs(title = "Gesamtlatenz x Erkenntnis", x = "Erkenntnis")

Erkenntnis_Latenz2

#einfachen Plot für Erkenntnis erstellen
Erkenntnis.plot <- ggplot(latenz_alle, aes(y = factor(Erkenntnis))) +
  # Bar graph for counts on primary y-axis
  geom_bar(aes(x = ..count..), stat = "count", fill = "cadetblue3", alpha = 0.5) +
  # Adjust scales
  scale_x_continuous(
    name = "Häufigkeit der Nennungen", breaks=seq(0, 60, by = 10),
    limits = c(0, 60),
  ) +
  scale_y_discrete(labels = Erkenntnis_label) +
  # legende erstellen aus dummy Variable
  theme(text = element_text(family = "Times New Roman"),
        plot.title = element_text(size = 28, color="cadetblue4"),
        axis.text.y = element_text(size=18, angle = 0, hjust = 1, margin=margin(r=-15), color="grey30"),
        axis.text.x = element_text(size=18, color="cadetblue4"),
        #axis.text.x.right = element_text(size=12, color="white"),
        axis.title.x = element_text(size = 18, color="cadetblue4", margin=margin(t=10)),
        #axis.title.x = element_text(size = 16, color="white"),
        axis.title.y=element_blank(),
        axis.ticks.y = element_blank(),
        axis.ticks.x = element_blank(),
        plot.background = element_rect(fill = "white"),  # Background color of entire plot
        panel.background = element_rect(fill = "white"), # Background color of plotting area
        panel.grid.major.x=element_line(color="gray90"), # Major horizontal grid lines
        panel.grid.minor.x=element_line(color="gray90"), # Minor horizontal grid lines
        panel.grid.major.y=element_blank(),              # Remove major vertical grid lines
        panel.grid.minor.y=element_blank(),              # Remove minor vertical grid lines
        legend.position = "right") +
  labs(title = "Wie sind Sie zu der Erkenntnis gelangt?", y = "Erkenntnis")

Erkenntnis.plot
