install.packages("rempsyc")
install.packages("flextable")
install.packages("apaTables")
library(rempsyc)
library(flextable)
library(apaTables)
library(tidyverse)
library(xlsx)

latenz_data <- read_csv("latenz_data_complete.csv")


#deskriptive Statistiken zusammenfassen und in APA-Tabellen abbilden
#laufen lassen auf bereinigte Daten

#Tabelle richtig runterreduzieren und transformieren
Tabelle_Deskriptionen_raw <- data.frame(
                  Depressivität = latenz_data$PHQ2_Sum, latenz_data$Gesamtlatenz, 
                  Erkenntnislatenz = latenz_data$Erkenntnislatenz, Handlungslatenz = latenz_data$Handlungslatenz)

Tabelle_Deskriptionen_flipped <- t(Tabelle_Deskriptionen_raw)
Tabelle_Deskriptionen_flipped <- data.frame(Tabelle_Deskriptionen_flipped)

Tabelle_Deskriptionen_statistic <- Tabelle_Deskriptionen_flipped |>
                mutate_if(is.numeric, round, digits = 2) |>
                rowwise() |>
                mutate(
                  Med = median(c_across(everything()), na.rm = TRUE),
                  AM = mean(c_across(everything()), na.rm = TRUE),
                  SD = sd(c_across(everything()), na.rm = TRUE),
                  Min = min(c_across(everything()), na.rm = TRUE),
                  Max = max(c_across(everything()), na.rm = TRUE),
                  N = sum(!is.na(c_across(everything())))
                  ) |>
                mutate_if(is.numeric, round, digits = 2) 

Tabelle_Deskriptionen <- Tabelle_Deskriptionen_statistic |>
                select(Med, AM, SD, Min, Max, N)

temp <- c("Depressivität", "Gesamtlatenz", "Erkenntnislatenz", "Handlungslatenz")
row.names(Tabelle_Deskriptionen) <- temp
rm(temp)  

Tabelle_Deskriptionen <- Tabelle_Deskriptionen |>
            rownames_to_column("Konstrukt")

#Tabelle in APA-Style ausdrucken
nice_table(Tabelle_Deskriptionen[ , ], 
           title = c("Tabelle 1", "Deskriptive Statistiken"), 
           note = c("Depressivität wurde mittels des PHQ2 erfasst. Latenz ist in Wochen angegeben.")
           )

table(latenz_data$Einschluss_Diagnose)
table(latenz_data$Therapie)
table(latenz_data$Erkenntnis)
table(latenz_data$Erstkontakt)