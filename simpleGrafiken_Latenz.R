library(tidyverse)

latenz_data <- read_csv("latenz_data_complete.csv")

####### Horizontales Balkendiagramm zu "Erkenntnis des Hilfebedarfs" #######

#Erkenntnis_label <- c("1" = "Ich hatte eigenständig diese Erkenntnis", 
#                      "2" = "Mich hat eine Bezugsperson darauf gebracht", 
#                      "3" = "Ich wurde von einer Fachperson darauf gebracht", 
#                      "4" = "Durch Informationssuche", "5" = "Sonstiges")

#irgendwie funktioniert es in diesem Plot nicht die label darzustellen, daher der Umweg über den umformatierten Datensatz
#Plot1_Erkenntnis <- ggplot(latenz_data, aes(y = desc(Erkenntnis)))+
#  geom_bar(color = "#a1d3ed", fill = "#a1d3ed")+
#  geom_text(stat='count', aes(label=..count..), hjust = -0.5, size=4.5)+
#  theme_minimal()+
#  theme(
#    axis.title.x = element_text(size=18),
#    axis.text.x = element_text(size=14),
#    axis.text.y = element_text(size=14),
#    title = element_text(size=24)
#    )+
#  labs(title = "Erkenntnis des Hilfebedarfs", x = "Anzahl Nennungen", y = "")


Erkenntnis_data <- latenz_data %>% select(Erkenntnis) 
Erkenntnis_data$label <- Erkenntnis_data$Erkenntnis 
Erkenntnis_data <- Erkenntnis_data %>% mutate(label = case_when(
                                              label == 1 ~ "Ich hatte eigenständig\ndiese Erkenntnis",
                                              label == 2 ~ "Mich hat eine Bezugsperson\ndarauf gebracht",
                                              label == 3 ~ "Ich wurde von einer\nFachperson darauf gebracht",
                                              label == 4 ~ "Durch Informationssuche",
                                              label == 5 ~ "Sonstiges"
                                              ))

Erkenntnis_data$label <- fct_rev(fct_infreq(Erkenntnis_data$label))

Plot1_Erkenntnis <- ggplot(Erkenntnis_data, aes(y = label))+
  geom_bar(color = "#a1d3ed", fill = "#a1d3ed")+
  geom_text(stat='count', aes(label=..count..), hjust = -0.5, size=9, color = "grey30")+
  theme_minimal()+
  theme(plot.title = element_text(size = 34, hjust = 0.5, color = "grey20", face = "bold"),
        axis.text.x = element_text(size = 30, color = "grey30"),
        axis.text.y = element_text(size = 30, color = "grey30"),
        axis.title.x = element_text(size = 30, color = "grey30")
  )+
  labs(title = "Erkenntnis des Hilfebedarfs", x = "Anzahl Nennungen", y = "")

print(Plot1_Erkenntnis)

ggsave("Barplot_Erkenntnis.svg", Plot1_Erkenntnis, width = 20, height = 12)

####### Horizontales Balkendiagramm zu "Erster Kontaktpunkt ins formelle Hilfssystem" #######
Erstkontakt_data <- latenz_data %>% select(Erstkontakt)
Erstkontakt_data$label <- Erstkontakt_data$Erstkontakt
Erstkontakt_data <- Erstkontakt_data %>% mutate(label = case_when(
                                                label == 1 ~ "Hausarzt/-ärztin",
                                                label == 2 ~ "116-117/Telefonhotline",
                                                label == 3 ~ "psychotherapeutische/\npsychiatrische Praxis", 
                                                label == 4 ~ "Klinikaufenthalt",
                                                label == 5 ~ "Beratungsstelle einer\nHochschule",
                                                label == 6 ~ "durch die Eltern",
                                                label == 7 ~ "Sonstiges"
                                                ))

Erstkontakt_data$label <- fct_rev(fct_infreq(Erstkontakt_data$label))

Plot2_Erstkontakt <- ggplot(Erstkontakt_data, aes(y = label))+
  geom_bar(color = "#a1d3ed", fill = "#a1d3ed")+
  geom_text(stat='count', aes(label=..count..), hjust = -0.5, size=9, color = "grey30")+
  theme_minimal()+
  theme(plot.title = element_text(size = 34, hjust = 0.5, color = "grey20", face = "bold"),
        axis.text.x = element_text(size = 30, color = "grey30"),
        axis.text.y = element_text(size = 30, color = "grey30"),
        axis.title.x = element_text(size = 30, color = "grey30")
  )+
  labs(title = "Erster Kontaktpunkt ins formelle Hilfssystem", x = "Anzahl Nennungen", y = "")
  
print(Plot2_Erstkontakt)

ggsave("Barplot_Erstkontakt.svg", Plot2_Erstkontakt, width = 20, height = 12)

####### Horizontales Balkendiagramm zu "Bisherige Therapie-/Behandlungserfahrung" #######
Therapie_data <- latenz_data %>% select(Therapie)
Therapie_data$label <- Therapie_data$Therapie
Therapie_data <- Therapie_data %>% mutate(label = case_when(
                                          label == 1 ~ "Ich war in der Vergangenheit\nin Therapie/Behandlung", 
                                          label == 2 ~ "Ich bin aktuell in\nTherapie/Behandlug",
                                          label == 3 ~ "Ich war bisher nicht in\nTherapie/Behandlung"
                                          ))

Therapie_data$label <- fct_rev(fct_infreq(Therapie_data$label))

Plot3_Therapie <- ggplot(Therapie_data, aes(y = label))+
  geom_bar(color = "#a1d3ed", fill = "#a1d3ed")+
  geom_text(stat='count', aes(label=..count..), hjust = -0.5, size=9, color = "grey30")+
  theme_minimal()+
  theme(plot.title = element_text(size = 34, hjust = 0.5, color = "grey20", face = "bold"),
        axis.text.x = element_text(size = 30, color = "grey30"),
        axis.text.y = element_text(size = 30, color = "grey30"),
        axis.title.x = element_text(size = 30, color = "grey30")
  )+
  labs(title = "Bisherige Therapie-/Behandlungserfahrung", x = "Anzahl Nennungen", y = "")

print(Plot3_Therapie)

ggsave("Barplot_Therapieerfahrung.svg", Plot3_Therapie, width = 20, height = 8)
