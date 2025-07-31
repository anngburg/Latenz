library(tidyverse)

#datensatz einlesen
latenz_qual <- read.csv('UnterstützungxLatenz_daten.csv', sep = ";", check.names=F)

#daten vorbereiten
anzahl_nennungen <- sapply(latenz_qual, function(x) sum(!is.na(x)))
#print(anzahl_nennungen)
anzahl <- data.frame(Unterstützung = names(anzahl_nennungen), Anzahl = anzahl_nennungen)


#Variable "Unterstützung" in anzahl als Faktor definieren und string-wrappen
anzahl$Unterstützung <- as.factor(anzahl$Unterstützung)
anzahl$Unterstützung <- str_wrap(as.character(anzahl$Unterstützung), width = 20)
#vektor mit der gewünschtenn Reihenfolge meiner Faktoren definieren und ebenfalls string-wrappen
reihenfolgeU <- c("Andere Person", "Starke Symptome/ Suizidalität", "Insitutionelle Hilfe", "einschneidende Lebensereignisse", "negative Auswirkungen auf Arbeit/ Studium/ etc.", 
              "Repräsentation in der Öffentlichkeit/ Identifikation mit Betroffenen", "Zusammenbruch", "Keine", "Sonstiges")
reihenfolgeU <- str_wrap(as.character(reihenfolgeU), width = 20)
#jetzt kann die Reihenfolge aus dem Vektor mit den eigentlichen Daten zusammengeführt werden
anzahl$Unterstützung <- factor(anzahl$Unterstützung, levels = reihenfolgeU)

#jetzt noch die Daten für die Boxplots preparieren
latenz_qual_long <- pivot_longer(latenz_qual, cols = everything(), names_to = "Unterstützung", values_to = "Latenz")
latenz_qual_long$Unterstützung <- str_wrap(as.character(latenz_qual_long$Unterstützung), width = 20)

#sanity check
print(head(latenz_qual_long))
print(names(latenz_qual_long))

#kombinierten Plot erstellen
UnterstützungxLatenz <- ggplot() +
  geom_hline(yintercept = 180 / 10, color = "skyblue3", linewidth = 1, alpha = 0.5) +
  geom_hline(yintercept = 80 / 10, color = "skyblue3", linewidth = 1, alpha = 0.5, linetype = 3) +
  # Bar graph for counts on primary y-axis
  geom_bar(data = anzahl, aes(x = factor(Unterstützung), y = Anzahl), stat = "identity", fill = "palegreen3", alpha = 0.5) +
  # Boxplots on secondary y-axis
  geom_boxplot(data = latenz_qual_long, aes(x = Unterstützung, y = Latenz / (1000/100)), fill = "lightblue", color = "skyblue4", width=0.4, linewidth = 0.8) + #definiert die Boxplots
  stat_boxplot(data = latenz_qual_long, aes(x = Unterstützung, y = Latenz / (1000/100)), geom = "errorbar", color = "skyblue4", width=0.2, linewidth = 0.8) + #fügt errorbars hinzu
  stat_summary(data = latenz_qual_long, aes(x = Unterstützung, y = Latenz / (1000/100)), fun.y=mean, geom="point", shape=1, size=3, color="skyblue4") +
  # Adjust scales
  scale_y_continuous(
    name = "Häufigkeit der Nennungen", breaks=seq(0, 100, by = 5), limits = c(0, 100), #definiert die erste y-Achse
    sec.axis = sec_axis(~ . * (1000/100), name="Gesamtlatenz in Wochen", breaks=seq(0, 1000, by = 100)) #definiert die zweite y-Achse
  ) +
  theme(text = element_text(family = "Arial"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.text.x = element_text(size=16.5, angle = 0, hjust = 0.5,margin=margin(t=-5), color="grey30"),
        axis.text.y.left = element_text(size=16, color="darkgreen"),
        axis.text.y.right = element_text(size=16, color="skyblue4"),
        axis.title.y.left = element_text(size = 20, color="darkgreen"),
        axis.title.y.right = element_text(size = 20, color="skyblue4"),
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
  labs(title = "Gesamtlatenz x Unterstützung", x = "")

UnterstützungxLatenz

ggsave("UnterstützungxLatenz.svg", UnterstützungxLatenz, width = 20, height = 12)

