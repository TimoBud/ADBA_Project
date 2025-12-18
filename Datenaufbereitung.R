################################################################################
################################################################################
############################ DATA CREATION FOR ABDA ############################
################################################################################
################################################################################
library(tidyverse)
library(readxl)

Wahlergebnisse_BRD_2025 <- read_excel("C:/Users/budszuhn/Desktop/ABDA/Importierbar/Wahlergebnisse_BRD_2025.xls")
Arbeitslosigkeit <- read_excel("C:/Users/budszuhn/Desktop/ABDA/Importierbar/Arbeitslosigkeit.xls")
BevölkerungAlter <- read_excel("C:/Users/budszuhn/Desktop/ABDA/Importierbar/BevölkerungAlter.xls")
Einbürgerungen <- read_excel("C:/Users/budszuhn/Desktop/ABDA/Importierbar/Einbürgerungen.xls")
Gebietsgröße <- read_excel("C:/Users/budszuhn/Desktop/ABDA/Importierbar/Gebietsgröße.xls")
LohnUndEinkommen <- read_excel("C:/Users/budszuhn/Desktop/ABDA/Importierbar/LohnUndEinkommen.xls")


MedianAlter = BevölkerungAlter %>%
  filter(Altersklasse != 'Insgesamt') %>%
  mutate(Insgesamt  = as.numeric(Insgesamt),
         männlich  = as.numeric(männlich ),
         weiblich  = as.numeric(weiblich ),
         AK_u = case_when(Altersklasse == 'unter 3 Jahre' ~ 0,
                          Altersklasse == '3 bis unter 6 Jahre' ~ 3,
                          Altersklasse == '6 bis unter 10 Jahre' ~ 6,
                          Altersklasse == '10 bis unter 15 Jahre' ~ 10,
                          Altersklasse == '15 bis unter 18 Jahre' ~ 15,
                          Altersklasse == '18 bis unter 20 Jahre' ~ 18,
                          Altersklasse == '20 bis unter 25 Jahre' ~ 20,
                          Altersklasse == '25 bis unter 30 Jahre' ~ 25,
                          Altersklasse == '30 bis unter 35 Jahre' ~ 30,
                          Altersklasse == '35 bis unter 40 Jahre' ~ 35,
                          Altersklasse == '40 bis unter 45 Jahre' ~ 40,
                          Altersklasse == '45 bis unter 50 Jahre' ~ 45,
                          Altersklasse == '50 bis unter 55 Jahre' ~ 50,
                          Altersklasse == '55 bis unter 60 Jahre' ~ 55,
                          Altersklasse == '60 bis unter 65 Jahre' ~ 60,
                          Altersklasse == '65 bis unter 75 Jahre' ~ 65,
                          Altersklasse == '75 Jahre und mehr' ~ 75,
                          .default = NA),
         AK_o = case_when(Altersklasse == 'unter 3 Jahre' ~ 3,
                          Altersklasse == '3 bis unter 6 Jahre' ~ 6,
                          Altersklasse == '6 bis unter 10 Jahre' ~ 10,
                          Altersklasse == '10 bis unter 15 Jahre' ~ 15,
                          Altersklasse == '15 bis unter 18 Jahre' ~ 18,
                          Altersklasse == '18 bis unter 20 Jahre' ~ 20,
                          Altersklasse == '20 bis unter 25 Jahre' ~ 25,
                          Altersklasse == '25 bis unter 30 Jahre' ~ 30,
                          Altersklasse == '30 bis unter 35 Jahre' ~ 35,
                          Altersklasse == '35 bis unter 40 Jahre' ~ 40,
                          Altersklasse == '40 bis unter 45 Jahre' ~ 45,
                          Altersklasse == '45 bis unter 50 Jahre' ~ 50,
                          Altersklasse == '50 bis unter 55 Jahre' ~ 55,
                          Altersklasse == '55 bis unter 60 Jahre' ~ 60,
                          Altersklasse == '60 bis unter 65 Jahre' ~ 65,
                          Altersklasse == '65 bis unter 75 Jahre' ~ 75,
                          Altersklasse == '75 Jahre und mehr' ~ Inf,
                          .default = NA),
         ) %>%
  group_by(DG) %>%
  mutate(cumInsg = cumsum(Insgesamt) / sum(Insgesamt),
         classMass = Insgesamt / sum(Insgesamt)) %>%
  filter(cumInsg > .5) %>%
  filter(cumInsg == min(cumInsg)) %>%
  mutate(Median = AK_u + (AK_o - AK_u) * (.5 - (cumInsg - classMass)) / classMass) %>%
  ungroup()  %>%
  select(DG, Name, medianAge = Median)

MedianAlter %>%
  select(DG, Name, medianAge) %>%
  ggplot(aes(x = medianAge))+
  geom_histogram()
         
GeschlechterAnteile = BevölkerungAlter %>%
  mutate(weiblich = as.numeric(weiblich),
         männlich = as.numeric(männlich),
         Insgesamt = as.numeric(Insgesamt)) %>%
  group_by(DG, Name) %>%
  summarize(femalePerc = sum(weiblich) / sum(Insgesamt),
         malePerc =    sum(männlich) / sum(Insgesamt),
         totalPop = sum(Insgesamt)
         ) %>%
  ungroup()

GeschlechterAnteile %>%
  filter(femalePerc == min(femalePerc, na.rm = T) | femalePerc == max(femalePerc, na.rm=T))


################################################################################

TotalPop = GeschlechterAnteile %>%
  inner_join(MedianAlter) %>%
  inner_join(Gebietsgröße %>% select(-Datum)) %>%
  mutate(popDensity = totalPop/as.numeric(`Gebietsfläche in qkm`)) %>%
  inner_join(Arbeitslosigkeit %>% select(DG, 
                                        # `ausländische Arbeitslose`,  `Langzeitarbeitslose`, 
                                         `Arbeitslose insgesamt`)) %>%
  mutate(unemploymentRate = as.numeric(`Arbeitslose insgesamt`) / totalPop) %>%
  select(-`Gebietsfläche in qkm`, -`Arbeitslose insgesamt`) %>%
  inner_join(LohnUndEinkommen %>% 
               mutate(incomeTaxPerCapita = 1000*as.numeric(`Lohn- und Einkommensteuer Tsd. EUR`)/as.numeric(`Lohn- und Einkommensteuerpflichtige`)) %>%
               select(DG, incomeTaxPerCapita))


TotalPop %>% 
  ggplot(aes(x=incomeTaxPerCapita))+
  geom_histogram()

TotalPop %>% filter(incomeTaxPerCapita > 15000)
#' Sieht sinnvoll aus


VotingData = Wahlergebnisse_BRD_2025 %>%
  mutate(eligibleVoters = as.numeric(Wahlberechtigte),
         votingPerc = as.numeric(Wahlbeteiligung )/100,
         validVotes = as.numeric(`Gültige Zweitstimmen`),
         `CDU/CSU` = as.numeric(`CDU/CSU`),
         SPD = as.numeric(SPD),
         GreenParty  = as.numeric(GRÜNE),
         FDP = as.numeric(FDP),
         `DIE LINKE` = as.numeric(`DIE LINKE`),
         AfD   = as.numeric(AfD),
         `Sonstige Parteien` = as.numeric(`Sonstige Parteien`)
         ) %>%
  select(-Wahlberechtigte, -Wahlbeteiligung, -`Gültige Zweitstimmen`, -GRÜNE, -Datum)

bundestagswahl2025 = TotalPop %>% inner_join(VotingData)

