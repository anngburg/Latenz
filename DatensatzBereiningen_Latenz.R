library(xlsx)
library(tidyverse)

#latenz_data_chr <- read.csv('data_EmpraLatenz24_2025-02-21_11-48.csv', fileEncoding="UTF-16")
latenz_data_num_raw <- read_csv('data_EmpraLatenz24_2025-05-16_10-36.csv')

#head(latenz_data_chr)
head(latenz_data_num_raw)

#Variablen umbenennen
latenz_data_num_rename <- rename(latenz_data_num_raw,
       Kontaktangst_01 = BA01_01, #Kontaktangst
       Kontaktangst_02 = BA01_02,
       Kontaktangst_03 = BA01_03,
       Kontaktangst_04 = BA01_04,
       Kontaktangst_05 = BA01_05,
       
       BHSS_EuK_01 = BA03_01, #Barrieren: Streben nach Eigenständigkeit & Kontrolle
       BHSS_EuK_02 = BA03_02,
       BHSS_EuK_03 = BA03_03,
       BHSS_EuK_04 = BA03_04,
       BHSS_EuK_05 = BA03_05,
       BHSS_EuK_06 = BA03_06,
       BHSS_EuK_07 = BA03_07,
       BHSS_EuK_08 = BA03_08,
       BHSS_EuK_09 = BA03_09,
       BHSS_EuK_10 = BA03_10,
       
       BHSS_RuP_01 = BA03_11, #Barrieren: Tendenz zu Resignation & Problemminimierung
       BHSS_RuP_02 = BA03_12,
       BHSS_RuP_03 = BA03_13,
       BHSS_RuP_04 = BA03_14,
       BHSS_RuP_05 = BA03_15,
       BHSS_RuP_06 = BA03_16,
       
       BHSS_GefK_01 = BA03_17, #Barrieren: Emotionale Kontrolliertheit
       BHSS_GefK_02 = BA03_18,
       BHSS_GefK_03 = BA03_19,
       BHSS_GefK_04 = BA03_20,
       
       PHQ2_01 = DP01_01, #PHQ-2
       PHQ2_02 = DP01_02,
       
       Einschluss_Datenschutz = DS01, #Einschlusskriterien
       Einschluss_Volljährig = DS02,
       Einschluss_Geschlecht = EI01,
       Einschluss_Diagnose = EI03,
       Einschluss_Kontakt = EI04,
       
       Therapie = EI06, #nähere Beschreibung der Depressionserfahrung
       Therapie_now_was = EI07_01,
       Therapie_now_wann = EI07_02,
       Therapie_past_was = EI09_01,
       Therapie_past_wann = EI09_02,
       Erkenntnis = LZ02,
       Erkenntnis_anderes = LZ02_04,
       Erstkontakt = LZ03,
       Erstkontakt_anderes = LZ03_04,
       Handlungslatenz = LZ04_01,
       Gesamtlatenz = LZ05_01,
       Hürden = LZ08_01,
       Unterstützung = LZ09_01,
       
       SEK_Auf_01 = EK01_01, #SEK27 - Emotionale Kompetenzen
       SEK_Auf_02 = EK01_02,
       SEK_Auf_03 = EK01_03,
       SEK_Klar_01 = EK01_04,
       SEK_Klar_02 = EK01_05,
       SEK_Klar_03 = EK01_06,
       SEK_Verst_01 = EK01_07,
       SEK_Verst_02 = EK01_08,
       SEK_Verst_03 = EK01_09,
       
       psyGK_01 = GK01_01, #psychische Gesundheitskompetenz
       psyGK_02 = GK02_01,
       psyGK_03 = GK02_02,
       psyGK_04 = GK02_03,
       psyGK_05 = GK02_04,
       psyGK_06 = GK02_05,
       psyGK_07 = GK02_06,
       
       NGK_01 = GK03_01, #Navigationale Gesundheitskompetenz
       NGK_02 = GK03_02,
       NGK_03 = GK03_03,
       NGK_04 = GK03_04,
       NGK_05 = GK03_05,
       NGK_06 = GK03_06,
       NGK_07 = GK03_07,
       NGK_08 = GK03_08,
       NGK_09 = GK03_09,
       NGK_10 = GK03_10,
       NGK_11 = GK03_11,
       NGK_12 = GK03_12,
       
       DepSter_Lit_01 = GK04_01, #Depression Literacy
       DepSter_Lit_02 = GK04_02,
       DepSter_Lit_03 = GK04_03,
       DepSter_Lit_04 = GK04_04,
       DepSter_Lit_05 = GK04_05,
       DepSter_Lit_06 = GK04_06,
       
       DepSter_Mis_01 = GK04_07, #Depression Misconceptions
       DepSter_Mis_02 = GK04_08,
       DepSter_Mis_03 = GK04_09,
       DepSter_Mis_04 = GK04_10,
       DepSter_Mis_05 = GK04_11,
       DepSter_Mis_06 = GK04_12,
       DepSter_Mis_07 = GK04_13,
       DepSter_Mis_08 = GK04_14,
       
       TMF_01 = GR01_01, #Traditionelle Maskulinität
       TMF_02 = GR01_02,
       TMF_03 = GR01_03,
       TMF_04 = GR01_04,
       TMF_05 = GR01_05,
       TMF_06 = GR01_06,
       
       IASSR_01 = ST01_01, #Selbststigmatisierung
       IASSR_02 = ST01_02,
       IASSR_03 = ST01_03,
       IASSR_04 = ST01_04,
       IASSR_05 = ST01_05,
       IASSR_06 = ST01_06,
       
       SozU_01 = SU01_01, #F-Soz-U-K6 - Soziale Unterstützung
       SozU_02 = SU01_02,
       SozU_03 = SU01_03,
       SozU_04 = SU01_04,
       SozU_05 = SU01_05,
       SozU_06 = SU01_06,
       
       SupportSeeking_01 = SU02_01, #BSSS - Support Seeking
       SupportSeeking_02 = SU02_02,
       SupportSeeking_03 = SU02_03,
       SupportSeeking_04 = SU02_04,
       SupportSeeking_05 = SU02_05,
       
       ASKU_01 = SW01_01, #ASKU - Allgemeine Selbstwirksamkeit
       ASKU_02 = SW01_02,
       ASKU_03 = SW01_03,
      
       Alter = SD02_01, #Soziodemographie
       Bildung = SD03,
       Bildung_anderes = SD03_09,
       Tätigkeit = SD04,
       Tätigkeit_anderes = SD04_09,
       Berufsfeld = SD05,
       Berufsfeld_anderes = SD05_08,
       Beziehung = SD06,
       Beziehung_anderes = SD06_06,
       Kinder = SD07,
       Wohnsituation = SD08,
       Wohnsituation_anderes = SD08_06,
       
       Case = CASE, #Sonstige Systemvariablen, die nützlich sind
       Datum = STARTED,
       Anmerkungen = AN01_01,
       FehlendProzent = MISSING,
       Dauer = TIME_SUM,
       LetzteSeite = LASTPAGE
       )

#interim <- latenz_data_num_rename %>% select(Case, Alter, Gesamtlatenz, Handlungslatenz) %>% filter(!is.na(Gesamtlatenz) | !is.na(Handlungslatenz))
#write.xlsx(interim, "interim_numerisch.xlsx")

latenz_data_num_numeric <- latenz_data_num_rename %>% mutate(Gesamtlatenz = case_when(
                                                                Case == 190 ~ 12.5,
                                                                Case == 351 ~ 416,
                                                                Case == 521 ~ 260,
                                                                Case == 998 ~ 301,
                                                                Case == 1270 ~ 5.5,
                                                                Case == 1285 ~ 301,
                                                                Case == 1415 ~ 157,
                                                                Case == 1534 ~ 156,
                                                                Case ==  1645 ~ 261,
                                                                Case == 1938 ~ 208,
                                                                Case == 1953 ~ 5,
                                                                Case %in% c(314, 1279, 1391, 1637, 1646, 1674) ~ NA_real_,
                                                                TRUE ~ as.numeric(Gesamtlatenz))
                                                ) %>% mutate(Handlungslatenz = case_when(
                                                                Case == 517 ~ 0,
                                                                Case == 848 ~ 0.5,
                                                                Case == 1331 ~ 8.5,
                                                                Case == 1415 ~ 157,
                                                                Case == 1645 ~ 1,
                                                                Case == 1938 ~ 156,
                                                                Case %in% c(1279, 1467, 1646) ~ NA_real_,
                                                                TRUE ~ as.numeric(Handlungslatenz)
                                                                )
                                                ) %>% mutate(Erkrankungsalter = Alter - (Gesamtlatenz/52))


#überflüssige Variablen entfernen
latenz_data_num_cleaned <- subset(latenz_data_num_numeric, 
                          select = - c(SERIAL, REF, QUESTNNR, MODE, 
                                       TIME001:TIME019, MAILSENT:Q_VIEWER, 
                                       MAXPAGE, MISSREL, TIME_RSI))

latenz_data_num_cleaned[latenz_data_num_cleaned == -9] <- NA

#Variablen im richtigen Format speichern
latenz_data_num_typed <- latenz_data_num_cleaned
latenz_data_num_typed$Handlungslatenz <- as.numeric(latenz_data_num_cleaned$Handlungslatenz)
latenz_data_num_typed$Gesamtlatenz <- as.numeric(latenz_data_num_cleaned$Gesamtlatenz)
latenz_data_num_typed$Datum <- as.Date(latenz_data_num_cleaned$Datum, format = "%Y-%m-%d %H:%M:%S")


#einzelne Variablen richtig skalieren
latenz_data_num_scaled <- latenz_data_num_typed
latenz_data_num_scaled$PHQ2_01 <- latenz_data_num_scaled$PHQ2_01 - 1
latenz_data_num_scaled$PHQ2_02 <- latenz_data_num_scaled$PHQ2_02 - 1
latenz_data_num_scaled <- latenz_data_num_scaled %>% mutate(across(NGK_01:NGK_12, ~ifelse(. %in% c(1, 2), 0, ifelse(. %in% c(3, 4), 1, NA))))

#Mittel und Summenwerte, sowie Variablen für Erhebungswelle und Anzahl NAs berechnen
latenz_data_num_erweitert <- mutate(latenz_data_num_typed,
                                    Erkenntnislatenz = Gesamtlatenz - Handlungslatenz,
                                    Kontaktangst_MW = rowMeans(select(latenz_data_num_typed, Kontaktangst_01:Kontaktangst_05), na.rm = TRUE),
                                    BHSS_EuK_MW = rowMeans(select(latenz_data_num_typed, BHSS_EuK_01:BHSS_EuK_10), na.rm = TRUE),
                                    BHSS_RuP_MW = rowMeans(select(latenz_data_num_typed, BHSS_RuP_01:BHSS_RuP_06), na.rm = TRUE),
                                    BHSS_GefK_MW = rowMeans(select(latenz_data_num_typed, BHSS_GefK_01:BHSS_GefK_04), na.rm = TRUE),
                                    PHQ2_Sum = rowSums(select(latenz_data_num_typed, PHQ2_01:PHQ2_02), na.rm = TRUE),
                                    SEK_Auf_MW = rowMeans(select(latenz_data_num_typed, SEK_Auf_01:SEK_Auf_03), na.rm = TRUE),
                                    SEK_Klar_MW = rowMeans(select(latenz_data_num_typed, SEK_Klar_01:SEK_Klar_03), na.rm = TRUE),
                                    SEK_Verst_MW = rowMeans(select(latenz_data_num_typed, SEK_Verst_01:SEK_Verst_03), na.rm = TRUE),
                                    psyGK_MW = rowMeans(select(latenz_data_num_typed, psyGK_01:psyGK_07), na.rm = TRUE),
                                    NGK_Sum = rowSums(select(latenz_data_num_typed, NGK_01:NGK_12), na.rm = TRUE),
                                    DepSter_Lit_MW = rowMeans(select(latenz_data_num_typed, DepSter_Lit_01:DepSter_Lit_06), na.rm = TRUE),
                                    DepSter_Mis_MW = rowMeans(select(latenz_data_num_typed, DepSter_Mis_01:DepSter_Mis_08), na.rm = TRUE),
                                    TMF_MW = rowMeans(select(latenz_data_num_typed, TMF_01:TMF_06), na.rm = TRUE),
                                    IASSR_MW = rowMeans(select(latenz_data_num_typed, IASSR_01:IASSR_06), na.rm = TRUE),
                                    SupportSeeking_MW = rowMeans(select(latenz_data_num_typed, SupportSeeking_01:SupportSeeking_05), na.rm = TRUE),
                                    ASKU_MW = rowMeans(select(latenz_data_num_typed, ASKU_01:ASKU_03), na.rm = TRUE),
                                    SozU_MW = rowMeans(select(latenz_data_num_typed, SozU_01:SozU_06), na.rm = TRUE),
                                    Erhebungswelle = ifelse(year(Datum) == 2024, 1, ifelse (year(Datum) == 2025, 2, NA)),
                                    NAs = rowSums(is.na(latenz_data_num_typed))
                                    )

latenz_data_num_erweitert$Erhebungswelle <- as.factor(latenz_data_num_erweitert$Erhebungswelle)
latenz_data_num_erweitert$Therapie <- as.factor(latenz_data_num_erweitert$Therapie)

#interim <- latenz_data_num_erweitert %>% select(Case, Berufsfeld, Berufsfeld_anderes) 
#interim <- latenz_data_num_erweitert %>% select(Case, Tätigkeit, Tätigkeit_anderes)

latenz_data_num_erweitert <- latenz_data_num_erweitert %>% mutate(Berufsfeld = case_when(
                  Case %in% c(1926, 1918, 860, 1830, 1507, 1519, 1491, 1315, 1652) ~ 1, #praktisch-technisch
                  Case %in% c(943, 1672, 620, 978, 1442, 1769, 1704, 307, 1962) ~ 2, #wissenschaftlich-forschend
                  Case %in% c(1952, 1263) ~ 3, #künstlerisch-sprachlich
                  Case %in% c(1454) ~ 4, #sozial-erziehend-pflegend
                  Case %in% c(1674, 1906, 699) ~ 5, #wirtschaftlich
                  Case %in% c(1029, 1687, 1953, 1415, 190) ~ 6, #verwaltend
                  Case %in% c(1910) ~ 7, #rechtlich
                  Case %in% c() ~ 8, #Anderes
                  TRUE ~ Berufsfeld)) %>% mutate(Tätigkeit = case_when(
                  Case %in% c(1952, 1454, 1518) ~ 1, #keine Tätigkeit (arbeitsunfähig)
                  Case %in% c() ~ 2, #keine Tätigkeit (arbeitssuchend)
                  Case %in% c() ~ 3, #Schule
                  Case %in% c() ~ 4, #Ausbildung
                  Case %in% c(1275, 1189) ~ 5, #Studium
                  Case %in% c(1687, 1830, 1028, 1467, 1317, 1507, 190, 1938) ~ 6, #Angestelltentätigkeit/Beamtet
                  Case %in% c() ~ 7, #Selbstständigkeit
                  Case %in% c() ~ 8, #Rente
                  Case %in% c() ~ 9, #Anderes
                  TRUE ~ Tätigkeit))


#..._anderes Variablen umcodieren
#inspect_latenz_Erstkontakt <- latenz_data_num_erweitert |> filter(Erstkontakt == 7) |>
  #select(Case, Erstkontakt, Erstkontakt_anderes)

latenz_data_num_erweitert <- latenz_data_num_erweitert %>% mutate(Erstkontakt = case_when(
                   Case %in% c() ~ 1, #1 = Hausarzt
                   Case %in% c(943, 998) ~ 2, #2 = 116117 bzw. Hotline o.ä.
                   Case %in% c(1518) ~ 3, #3 = Psychotherapie oder Psychiatrische Praxis
                   Case %in% c(281, 462, 1164, 1174, 1413, 1643, 463, 1563) ~ 4, #4 = Klinikaufenthalt, Notaufnahme, etc.
                   Case %in% c(1189, 1258, 1275, 1447, 1453, 1507, 1336) ~ 5, #5 = Beratungsstelle an Uni oder beim AG
                   Case %in% c(404, 595) ~ 6, #6 = Eltern
                   Case %in% c() ~ 7, #7 = Sonstiges
                   TRUE ~ Erstkontakt)) # Keep original value otherwise

latenz_data_num_erweitert$Erstkontakt <- as.factor(latenz_data_num_erweitert$Erstkontakt)

#inspect_latenz_Erkenntnis <- latenz_data_num_erweitert |> filter(Erkenntnis == 5) |>  select(Case, Erkenntnis, Erkenntnis_anderes)


latenz_data_num_erweitert <- latenz_data_num_erweitert %>% mutate(Erkenntnis = case_when(
                  Case %in% c(200, 1270, 1334) ~ 1, #1 = Eigenständig
                  Case %in% c(943, 1331) ~ 2, #2 = Bezugsperson
                  Case %in% c(521, 1136, 1275, 1314) ~ 3, #3 = Fachpersonal /Ärztin
                  Case %in% c(1239, 1263) ~ 4, #4 = durch Informationsmaterial, z.B. Buch, Internetrecherche, etc.
                  Case %in% c(1467, 1507, 1518) ~ 5, #5 = Sonstiges
                  TRUE ~ Erkenntnis))

latenz_data_num_erweitert$Erkenntnis <- as.factor(latenz_data_num_erweitert$Erkenntnis)

#überarbeiteten Datensatz nach NAs filtern        
latenz_data_complete <- latenz_data_num_erweitert |> 
                          filter(NAs < 25)

write_csv(latenz_data_complete, "latenz_data_complete.csv")
