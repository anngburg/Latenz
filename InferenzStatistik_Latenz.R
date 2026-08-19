install.packages("apaTables")
library(apaTables)
library(tidyverse)

latenz_data <- read.csv('latenz_data_complete.csv')

#INTERKORRELATIONSTABELLE

#latenz_data_oAus <- latenz_data |> filter(Gesamtlatenz < 1200)
#summary(latenz_data_oAus$Gesamtlatenz)
#ggplot(latenz_data_oAus, mapping = aes(x = Gesamtlatenz)) +
#geom_histogram(binwidth = 26, fill = "blue4", color = "blue4")

##Datensatz extrahieren nur mit interessierenden Werten
latenz_data_corr <- latenz_data %>%
  select(Gesamtlatenz, Erkenntnislatenz, Handlungslatenz, PHQ2_Sum, Kontaktangst_MW, BHSS_EuK_MW, BHSS_RuP_MW, BHSS_GefK_MW, SEK_Auf_MW, SEK_Klar_MW, SEK_Verst_MW, psyGK_MW, NGK_Sum,
         DepSter_Lit_MW, DepSter_Mis_MW, TMF_MW, IASSR_MW, SupportSeeking_MW, ASKU_MW, SozU_MW) %>%  filter(Gesamtlatenz < 700)

##Apa-Style Tabelle erstellen
Latenz_Interkorr <- apa.cor.table(
  latenz_data_corr,
  filename = "Latenz_Interkorr.doc",
  table.number = 1,
  show.conf.interval = TRUE, # FALSE ist hier nicht mehr möglich, man muss sich die ConfigInt ausgeben lassen
  show.sig.stars = TRUE,
  landscape = TRUE)

n_matrix <- crossprod(!is.na(latenz_data_corr))

# Freiheitsgrade
df_matrix <- n_matrix - 2

df_matrix

write.xlsx(Latenz_Interkorr, "Interkorrelationstabelle.xlsx")

scatterplot <- ggplot(data = latenz_data_corr, aes(x = Gesamtlatenz, y = SozU_MW))+
geom_point() +
  geom_smooth(method = glm)

print(scatterplot)

boxplotGL <- ggplot(data = latenz_data_corr, aes(y = Gesamtlatenz))+
  geom_boxplot()

print(boxplotGL)
#KORRELATIONSHYPOTHESEN

###Korrelations-Tests für Kontaktangst

###Korrelations-Tests für BHSS_EuK

###Korrelations-Tests für BHSS_RuP

###Korrelations-Tests für BHSS_GefK

###Korrelations-Tests für SEK_Auf

###Korrelations-Tests für SEK_Klar

###Korrelations-Tests für SEK_Verst

###Korrelations-Tests für psyGK

###Korrelations-Tests für NGK

###Korrelations-Tests für DepSter_Lit

###Korrelations-Tests für DepSter_Mis

###Korrelations-Tests für TMF

###Korrelations-Tests für IASSR

###Korrelations-Tests für SupportSeeking
corr_Handlung_SupportSeek <- cor.test(latenz_data_oAus$Handlungslatenz, latenz_data_oAus$SupportSeeking_MW, method = 'pearson', use = "complete.obs")

###Korrelations-Tests für ASKU

###Korrelations-Tests für SozU

#MEDIANSPLIT TTESTS

##Mediane der Latenzen als Variablen berechnen
median_GL <- median(latenz_data$Gesamtlatenz, na.rm = TRUE)
median_EL <- median(latenz_data$Erkenntnislatenz, na.rm = TRUE)
median_HL <- median(latenz_data$Handlungslatenz, na.rm = TRUE)

##dichotomisierte Variablen in den Datensatz hinzufügen
latenz_data$Gesamtlatenz_dich <- ifelse(latenz_data$Gesamtlatenz > median_GL, 2, 1)
latenz_data$Erkenntnislatenz_dich <- ifelse(latenz_data$Erkenntnislatenz > median_EL, 2, 1)
latenz_data$Handlungslatenz_dich <- ifelse(latenz_data$Handlungslatenz > median_HL, 2, 1)

###tTests für Kontaktangst

###tTests für BHSS_EuK

###tTests für BHSS_RuP

###tTests für BHSS_GefK

###tTests für SEK_Auf

###tTests für SEK_Klar

###tTests für SEK_Verst

###tTests für psyGK
ttest_psyGK_GL <- t.test(psyGK_MW ~ Gesamtlatenz_dich, var.equal = TRUE, data = latenz_data)
print(ttest_psyGK_GL)
ttest_psyGK_EL <- t.test(psyGK_MW ~ Erkenntnislatenz_dich, var.equal = TRUE, data = latenz_data)
print(ttest_psyGK_EL)
ttest_psyGK_HL <- t.test(psyGK_MW ~ Handlungslatenz_dich, var.equal = TRUE, data = latenz_data)
print(ttest_psyGK_HL)

###tTests für NGK

###tTests für DepSter_Lit

###tTests für DepSter_Mis

###tTests für TMF

###tTests für IASSR

###tTests für SupportSeeking

###tTests für ASKU

###tTests für SozU
