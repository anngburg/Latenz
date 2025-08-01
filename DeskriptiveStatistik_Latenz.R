install.packages("rempsyc")
install.packages("flextable")
install.packages("apaTables")
library(summarytools)


latenz_data <- read_csv("latenz_data_complete.csv")

####### Deskriptive Kennwerte der Fragebögen & Skalen zusammenfassen #######
Deskriptionen_Tabelle <- latenz_data %>% select(PHQ2_Sum, Kontaktangst_MW, BHSS_RuP_MW, BHSS_EuK_MW, BHSS_GefK_MW, SEK_Auf_MW, SEK_Klar_MW, SEK_Verst_MW,
                                                psyGK_MW, NGK_Sum, DepSter_Lit_MW, DepSter_Mis_MW, TMF_MW, IASSR_MW, SozU_MW, SupportSeeking_MW, ASKU_MW)

Deskriptionen_Tabelle <- data.frame(t(Deskriptionen_Tabelle)) 

Deskriptionen_Tabelle <- Deskriptionen_Tabelle %>%
  mutate_if(is.numeric, round, digits = 2) %>%
  rowwise() %>%
  mutate(
    N = sum(!is.na(c_across(X1:X171))),
    AM = mean(c_across(X1:X171), na.rm = TRUE),
    SD = sd(c_across(X1:X171), na.rm = TRUE),
    Min = min(c_across(X1:X171), na.rm = TRUE),
    Max = max(c_across(X1:X171), na.rm = TRUE),
  ) %>% mutate_if(is.numeric, round, digits = 2) %>% select(N, AM, SD, Min, Max)

Deskriptionen_Tabelle <- Deskriptionen_Tabelle %>% mutate(Spanne = paste0("[", Min, "-", Max, "]")) %>% select(-Min, -Max)

Deskriptionen_Tabelle <- as.matrix(Deskriptionen_Tabelle)

Zeilenbeschriftung <- c("Depressivität (PHQ-2)", "Kontaktangst (U-Bogen)", "Resignation & Problemminimierung (BHSS)", "Eigenständigkeit & Kontrolle (BHSS)", "Emotionale Kontrolliertheit (BHSS)",
                        "Emotionale Kompetenz - Aufmerksamkeit (SEK-27)", "Emotionale Kompetenz - Klarheit (SEK-27)", "Emotionale Kompetenz - Verständnis (SEK-27)", "Psychische Gesundheitskompetenz",
                        "Navigationale Gesundheitskompetenz (NGK-12)", "Depression Literacy (DepSter)", "Depression Misconceptions (DepSter)", "Geschlechterrollenorientierung (TMF)", 
                        "Selbststigmatisierung (IARSS)", "Soziale Unterstützung (F-Soz-U-K6)", "Support Seeking (BSSS)", "Allg. Selbstwirksamkeit (ASKU)")

row.names(Deskriptionen_Tabelle) <- Zeilenbeschriftung

Reliabilitäten_berechnen <- function(data) {
  
  #leeren Vektor erstellen  
  Reliabilitäten_alle <- c()
  
  Rel_PHQ <- cor.test(data$PHQ2_01, data$PHQ2_02, method = 'pearson', use = "complete.obs")
  Reliabilitäten_alle["Rel_PHQ"] <- Rel_PHQ$estimate
  
  Rel_KA <- psych::alpha(data[, c("Kontaktangst_01", "Kontaktangst_02", "Kontaktangst_03", "Kontaktangst_04", "Kontaktangst_05")])
  Reliabilitäten_alle["Rel_KA"] <- Rel_KA$total$raw_alpha
  
  Rel_RuP <- psych::alpha(data[, c("BHSS_RuP_01", "BHSS_RuP_02", "BHSS_RuP_03", "BHSS_RuP_04", "BHSS_RuP_05", "BHSS_RuP_06")])
  Reliabilitäten_alle["Rel_RuP"] <- Rel_RuP$total$raw_alpha
  
  Rel_EuK <- psych::alpha(data[, c("BHSS_EuK_01", "BHSS_EuK_02", "BHSS_EuK_03", "BHSS_EuK_04", "BHSS_EuK_05", "BHSS_EuK_06", "BHSS_EuK_07", "BHSS_EuK_08", "BHSS_EuK_09", "BHSS_EuK_10")])
  Reliabilitäten_alle["Rel_EuK"] <- Rel_EuK$total$raw_alpha
  
  Rel_GefK <- psych::alpha(data[, c("BHSS_GefK_01", "BHSS_GefK_02", "BHSS_GefK_03", "BHSS_GefK_04")])
  Reliabilitäten_alle["Rel_GefK"] <- Rel_GefK$total$raw_alpha
  
  Rel_Auf <- psych::alpha(data[, c("SEK_Auf_01", "SEK_Auf_02", "SEK_Auf_03")])
  Reliabilitäten_alle["Rel_Auf"] <- Rel_Auf$total$raw_alpha
  
  Rel_Klar <- psych::alpha(data[, c("SEK_Klar_01", "SEK_Klar_02", "SEK_Klar_03")])
  Reliabilitäten_alle["Rel_Klar"] <- Rel_Klar$total$raw_alpha
  
  Rel_Ver <- psych::alpha(data[, c("SEK_Verst_01", "SEK_Verst_02", "SEK_Verst_03")])
  Reliabilitäten_alle["Rel_Ver"] <- Rel_Ver$total$raw_alpha
  
  Rel_PsyGK <- psych::alpha(data[, c("psyGK_01", "psyGK_02", "psyGK_03", "psyGK_04", "psyGK_05", "psyGK_06", "psyGK_07")])
  Reliabilitäten_alle["Rel_PsyGK"] <- Rel_PsyGK$total$raw_alpha
  
  Rel_NGK <- psych::alpha(data[, c("NGK_01", "NGK_02", "NGK_03", "NGK_04", "NGK_05", "NGK_06", "NGK_07", "NGK_08", "NGK_09", "NGK_10", "NGK_11", "NGK_12")])
  Reliabilitäten_alle["Rel_NGK"] <- Rel_NGK$total$raw_alpha
  
  Rel_DepLit <- psych::alpha(data[, c("DepSter_Lit_01", "DepSter_Lit_02", "DepSter_Lit_03", "DepSter_Lit_04", "DepSter_Lit_05", "DepSter_Lit_06")])
  Reliabilitäten_alle["Rel_DepLit"] <- Rel_DepLit$total$raw_alpha
  
  Rel_DepMis <- psych::alpha(data[, c("DepSter_Mis_01", "DepSter_Mis_02", "DepSter_Mis_03", "DepSter_Mis_04", "DepSter_Mis_05", "DepSter_Mis_06", "DepSter_Mis_07", "DepSter_Mis_08")])
  Reliabilitäten_alle["Rel_DepMis"] <- Rel_DepMis$total$raw_alpha
  
  Rel_TMF <- psych::alpha(data[, c("TMF_01", "TMF_02", "TMF_03", "TMF_04", "TMF_05", "TMF_06")])
  Reliabilitäten_alle["Rel_TMF"] <- Rel_TMF$total$raw_alpha
  
  Rel_IARSS <- psych::alpha(data[, c("IASSR_01", "IASSR_02", "IASSR_03", "IASSR_04", "IASSR_05", "IASSR_06")])
  Reliabilitäten_alle["Rel_IARSS"] <- Rel_IARSS$total$raw_alpha
  
  Rel_SozU <- psych::alpha(data[, c("SozU_01", "SozU_02", "SozU_03", "SozU_04", "SozU_05", "SozU_06")])
  Reliabilitäten_alle["Rel_SozU"] <- Rel_SozU$total$raw_alpha
  
  Rel_BSSS <- psych::alpha(data[, c("SupportSeeking_01", "SupportSeeking_02", "SupportSeeking_03", "SupportSeeking_04", "SupportSeeking_05")])
  Reliabilitäten_alle["Rel_BSSS"] <- Rel_BSSS$total$raw_alpha
  
  Rel_ASKU <- psych::alpha(data[, c("ASKU_01", "ASKU_02", "ASKU_03")])
  Reliabilitäten_alle["Rel_ASKU"] <- Rel_ASKU$total$raw_alpha
  
  Reliabilitäten_alle <- as.matrix(Reliabilitäten_alle)
  
  Reliabilitäten_alle <- round(Reliabilitäten_alle, 2)
}

Reliabilitäten <- Reliabilitäten_berechnen(latenz_data)

Deskriptionen_Tabelle <- cbind(Deskriptionen_Tabelle [, "N", drop=FALSE], Reliabilitäten, Deskriptionen_Tabelle[, -1])
colnames(Deskriptionen_Tabelle) [2] = "Reliabilität"

write.xlsx(Deskriptionen_Tabelle, "Deskriptionen & Reliabilitäten.xlsx")
####### Erweiterte Soziodemographie ######
table(latenz_data$Tätigkeit)
table(latenz_data$Berufsfeld)
table(latenz_data$Einschluss_Diagnose)
table(latenz_data$Therapie)
table(latenz_data$Erkenntnis)
table(latenz_data$Erstkontakt)
latenz_data$Dauer <- (latenz_data$Dauer)/60
descr(latenz_data$Dauer)

####### Deskriptionen der Latenz x offene #######
# H - Gesamtlatenz
latenz_qual_Hürden_GL <- read.csv("HürdenxLatenz_daten_GL.csv", sep=';', fileEncoding = "UTF-8", check.names=F)

Deskriptionen_Hürden_GL <- data.frame(t(latenz_qual_Hürden_GL)) 

Deskriptionen_Hürden_GL <- Deskriptionen_Hürden_GL %>%
  mutate_if(is.numeric, round, digits = 2) %>%
  rowwise() %>%
  mutate(
    N = sum(!is.na(c_across(X1:X70))),
    AM = mean(c_across(X1:X70), na.rm = TRUE),
    Med = median(c_across(X1:X70), na.rm = TRUE),
    Min = min(c_across(X1:X70), na.rm = TRUE),
    Max = max(c_across(X1:X70), na.rm = TRUE),
  ) %>% mutate_if(is.numeric, round, digits = 2) %>% select(N, AM, Med, Min, Max)

Deskriptionen_Hürden_GL <- Deskriptionen_Hürden_GL %>% mutate(Spanne = paste0("[", Min, "-", Max, "]")) %>% select(-Min, -Max)

Deskriptionen_Hürden_GL <- as.matrix(Deskriptionen_Hürden_GL)

Zeilenbeschriftung_H <- c("Wartezeit/ Therapeut finden", "Eingestehen/ Erkennen der Erkrankung/ dass man Hilfe benötigt", "Scham/ Angst", 
                          "Stigmatisierung (von Gesellschaft, Familie)", "Depressive Symptome", "Fehlendes Wissen & Informationen", 
                          "Kein Vertrauen in die Art der Hilfe", "Diagnose bekommen (Haus-/Fachärzte finden keine Ursache)", "Keine Hürden", "Sonstiges")

row.names(Deskriptionen_Hürden_GL) <- Zeilenbeschriftung_H

# H - Erkenntnislatenz
latenz_qual_Hürden_EL <- read.csv('HürdenxLatenz_daten_EL.csv', sep=';', fileEncoding='latin1', check.names=F)

Deskriptionen_Hürden_EL <- data.frame(t(latenz_qual_Hürden_EL)) 

Deskriptionen_Hürden_EL <- Deskriptionen_Hürden_EL %>%
  mutate_if(is.numeric, round, digits = 2) %>%
  rowwise() %>%
  mutate(
    N = sum(!is.na(c_across(X1:X70))),
    AM = mean(c_across(X1:X70), na.rm = TRUE),
    Med = median(c_across(X1:X70), na.rm = TRUE),
    Min = min(c_across(X1:X70), na.rm = TRUE),
    Max = max(c_across(X1:X70), na.rm = TRUE),
  ) %>% mutate_if(is.numeric, round, digits = 2) %>% select(N, AM, Med, Min, Max)

Deskriptionen_Hürden_EL <- Deskriptionen_Hürden_EL %>% mutate(Spanne = paste0("[", Min, "-", Max, "]")) %>% select(-Min, -Max)

Deskriptionen_Hürden_EL <- as.matrix(Deskriptionen_Hürden_EL)

row.names(Deskriptionen_Hürden_EL) <- Zeilenbeschriftung_H

# H - Handlungslatenz
latenz_qual_Hürden_HL <- read.csv('HürdenxLatenz_daten_HL.csv', sep=';', fileEncoding='latin1', check.names=F)

Deskriptionen_Hürden_HL <- data.frame(t(latenz_qual_Hürden_HL)) 

Deskriptionen_Hürden_HL <- Deskriptionen_Hürden_HL %>%
  mutate_if(is.numeric, round, digits = 2) %>%
  rowwise() %>%
  mutate(
    N = sum(!is.na(c_across(X1:X70))),
    AM = mean(c_across(X1:X70), na.rm = TRUE),
    Med = median(c_across(X1:X70), na.rm = TRUE),
    Min = min(c_across(X1:X70), na.rm = TRUE),
    Max = max(c_across(X1:X70), na.rm = TRUE),
  ) %>% mutate_if(is.numeric, round, digits = 2) %>% select(N, AM, Med, Min, Max)

Deskriptionen_Hürden_HL <- Deskriptionen_Hürden_HL %>% mutate(Spanne = paste0("[", Min, "-", Max, "]")) %>% select(-Min, -Max)

Deskriptionen_Hürden_HL <- as.matrix(Deskriptionen_Hürden_HL)

row.names(Deskriptionen_Hürden_HL) <- Zeilenbeschriftung_H

Deskriptionen_Hürden <- cbind(Deskriptionen_Hürden_GL, Deskriptionen_Hürden_EL, Deskriptionen_Hürden_HL)

write.xlsx(Deskriptionen_Hürden, "Deskriptionen_LatenzxHürden.xlsx")

### Unterstützung

# U - Gesamtlatenz
latenz_qual_Unterstützung_GL <- read.csv('UnterstützungxLatenz_daten_GL.csv', sep = ";", check.names=F)

Deskriptionen_Unterstützung_GL <- data.frame(t(latenz_qual_Unterstützung_GL)) 

Deskriptionen_Unterstützung_GL <- Deskriptionen_Unterstützung_GL %>%
  mutate_if(is.numeric, round, digits = 2) %>%
  rowwise() %>%
  mutate(
    N = sum(!is.na(c_across(X1:X70))),
    AM = mean(c_across(X1:X70), na.rm = TRUE),
    Med = median(c_across(X1:X70), na.rm = TRUE),
    Min = min(c_across(X1:X70), na.rm = TRUE),
    Max = max(c_across(X1:X70), na.rm = TRUE),
  ) %>% mutate_if(is.numeric, round, digits = 2) %>% select(N, AM, Med, Min, Max)

Deskriptionen_Unterstützung_GL <- Deskriptionen_Unterstützung_GL %>% mutate(Spanne = paste0("[", Min, "-", Max, "]")) %>% select(-Min, -Max)

Deskriptionen_Unterstützung_GL <- as.matrix(Deskriptionen_Unterstützung_GL)

Zeilenbeschriftung_U <- c("Andere Person", "Starke Symptome/ Suizidalität", "Insitutionelle Hilfe", "einschneidende Lebensereignisse", 
                          "negative Auswirkungen auf Arbeit/ Studium/ etc.", "Repräsentation in der Öffentlichkeit/ Identifikation mit Betroffenen", 
                          "Zusammenbruch", "Keine", "Sonstiges")

row.names(Deskriptionen_Unterstützung_GL) <- Zeilenbeschriftung_U

# H - Erkenntnislatenz
latenz_qual_Unterstützung_EL <- read.csv('UnterstützungxLatenz_daten_EL.csv', sep=';', fileEncoding='latin1', check.names=F)

Deskriptionen_Unterstützung_EL <- data.frame(t(latenz_qual_Unterstützung_EL)) 

Deskriptionen_Unterstützung_EL <- Deskriptionen_Unterstützung_EL %>%
  mutate_if(is.numeric, round, digits = 2) %>%
  rowwise() %>%
  mutate(
    N = sum(!is.na(c_across(X1:X70))),
    AM = mean(c_across(X1:X70), na.rm = TRUE),
    Med = median(c_across(X1:X70), na.rm = TRUE),
    Min = min(c_across(X1:X70), na.rm = TRUE),
    Max = max(c_across(X1:X70), na.rm = TRUE),
  ) %>% mutate_if(is.numeric, round, digits = 2) %>% select(N, AM, Med, Min, Max)

Deskriptionen_Unterstützung_EL <- Deskriptionen_Unterstützung_EL %>% mutate(Spanne = paste0("[", Min, "-", Max, "]")) %>% select(-Min, -Max)

Deskriptionen_Unterstützung_EL <- as.matrix(Deskriptionen_Unterstützung_EL)

row.names(Deskriptionen_Unterstützung_EL) <- Zeilenbeschriftung_U

# H - Handlungslatenz
latenz_qual_Unterstützung_HL <- read.csv('UnterstützungxLatenz_daten_HL.csv', sep=';', fileEncoding='latin1', check.names=F)

Deskriptionen_Unterstützung_HL <- data.frame(t(latenz_qual_Unterstützung_HL)) 

Deskriptionen_Unterstützung_HL <- Deskriptionen_Unterstützung_HL %>%
  mutate_if(is.numeric, round, digits = 2) %>%
  rowwise() %>%
  mutate(
    N = sum(!is.na(c_across(X1:X70))),
    AM = mean(c_across(X1:X70), na.rm = TRUE),
    Med = median(c_across(X1:X70), na.rm = TRUE),
    Min = min(c_across(X1:X70), na.rm = TRUE),
    Max = max(c_across(X1:X70), na.rm = TRUE),
  ) %>% mutate_if(is.numeric, round, digits = 2) %>% select(N, AM, Med, Min, Max)

Deskriptionen_Unterstützung_HL <- Deskriptionen_Unterstützung_HL %>% mutate(Spanne = paste0("[", Min, "-", Max, "]")) %>% select(-Min, -Max)

Deskriptionen_Unterstützung_HL <- as.matrix(Deskriptionen_Unterstützung_HL)

row.names(Deskriptionen_Unterstützung_HL) <- Zeilenbeschriftung_U

Deskriptionen_Unterstützung <- cbind(Deskriptionen_Unterstützung_GL, Deskriptionen_Unterstützung_EL, Deskriptionen_Unterstützung_HL)
write.xlsx(Deskriptionen_Unterstützung, "Deskriptionen_LatenzxUnterstützung.xlsx")
