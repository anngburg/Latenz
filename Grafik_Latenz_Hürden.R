#ggplot2 installieren
#install.packages("ggplot2")
#install.packages("stringr")
library(tidyverse)

#working directory einstellen
#setwd('C:/Users/ann-k/sciebo/Arbeit/08 Promotion/05_Q2&3 2024 - BAs & Empra/Ergebnisse')

#datensatz einlesen
latenz_qual <- read.csv('latenz_Daten.csv', sep=';', fileEncoding='latin1', check.names=F)

#daten vorbereiten
anzahl_nennungen <- sapply(latenz_qual, function(x) sum(!is.na(x)))
#print(anzahl_nennungen)
anzahl <- data.frame(Hürden = names(anzahl_nennungen), Anzahl = anzahl_nennungen)

anzahl$Hürden <- as.factor(anzahl$Hürden)
anzahl$Hürden <- str_wrap(as.character(anzahl$Hürden), width = 15)
#vektor mit der gewünschtenn Reihenfolge meiner Faktoren definieren und ebenfalls string-wrappen
reihenfolgeH <- c("Wartezeit/ Therapeut finden", "Eingestehen/ Erkennen der Erkrankung/ dass man Hilfe benötigt", "Scham/ Angst", "Stigmatisierung (von Gesellschaft, Familie)", "Depressive Symptome", 
                  "Fehlendes Wissen & Informationen", "Kein Vertrauen in die Art der Hilfe", "Diagnose bekommen (Haus-/Fachärzte finden keine Ursache)", "Keine Hürden", "Sonstiges")
reihenfolgeH <- str_wrap(as.character(reihenfolgeH), width = 15)
#jetzt kann die Reihenfolge aus dem Vektor mit den eigentlichen Daten zusammengeführt werden
anzahl$Hürden <- factor(anzahl$Hürden, levels = reihenfolgeH)

latenz_qual_long <- pivot_longer(latenz_qual, cols = everything(), names_to = "Hürden", values_to = "Latenz")
latenz_qual_long$Hürden <- str_wrap(as.character(latenz_qual_long$Hürden), width = 15)

#sanity check
print(head(latenz_qual_long))
print(names(latenz_qual_long))

latenz_data <- latenz_data %>% filter(Gesamtlatenz < 1500)

print(summary(latenz_data$Gesamtlatenz))
print(str(latenz_data$Gesamtlatenz))

barchart <- ggplot(data = anzahl, aes(x = Hürden, y = Anzahl))+
  geom_col()

barchart

#kombinierten Plot erstellen
HürdenxLatenz <- ggplot() +
  geom_hline(yintercept = 166 / 30, color = "skyblue3", linewidth = 1, alpha = 0.5, linetype = 3) +
  geom_hline(yintercept = 88 / 30, color = "skyblue3", linewidth = 1, alpha = 0.5)+
  # Bar graph for counts on primary y-axis
  geom_bar(data = anzahl, aes(x = factor(Hürden), y = Anzahl), stat = "identity", fill = "pink3", alpha = 0.5) +
  # Boxplots on secondary y-axis
  geom_boxplot(data = latenz_qual_long, aes(x = Hürden, y = Latenz / (1600/70)), fill = "lightblue", color = "skyblue4", width=0.4, linewidth = 0.6) + #definiert die Boxplots
  stat_boxplot(data = latenz_qual_long, aes(x = Hürden, y = Latenz / (1600/70)), geom = "errorbar", color = "skyblue4", width=0.2, linewidth = 0.6) + #fügt errorbars hinzu
  stat_summary(data = latenz_qual_long, aes(x = Hürden, y = Latenz / (1600/70)), fun.y=mean, geom="point", shape=1, size=3, color="skyblue4") + #fügt einen Kreis beim Mittelwert hinzu
  # Adjust scales
  scale_y_continuous(
    name = "Häufigkeit der Nennungen", breaks=seq(0, 70, by = 5),
    limits = c(0, 70),
    sec.axis = sec_axis(~ . * (1600/70), name="Gesamtlatenz in Wochen", breaks=seq(0, 1600, by = 200)) #definiert die zwei y-Achsen
  ) +
  theme(text = element_text(family = "Arial"),
        plot.title = element_text(size = 28),
        axis.text.x = element_text(size=10, angle = 0, hjust = 0.5,margin=margin(t=-15), color="grey30"),
        axis.text.y.left = element_text(size=14, color="palevioletred4"),
        axis.text.y.right = element_text(size=14, color="skyblue4"),
        axis.title.y.left = element_text(size = 18, color="palevioletred4"),
        axis.title.y.right = element_text(size = 18, color="skyblue4"),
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
  labs(title = "Gesamtlatenz x Hürden", x = "Hürden")

HürdenxLatenz
ggsave("HürdenxLatenz.png", width = 12.3, height = 7.7, units = "in")
