library(ggplot2)
library(sf)
library(rayshader)


# Daten
# Unternehmensdaten:
load("~/uds/02_Daten_aufbereitet/05_Jahresabschlussdaten/2021/IFLD_firms.RData")

# Geodaten:
load("/common1/trappl/uds/02_Daten_aufbereitet/Unternehmensliste_geodaten.Rdata")

# Gemeindedaten:
gemeinden <- st_read("/common1/uds/Geodaten/Geodaten/gemeinden.json")


data <- left_join(IFLD_firms, Unternehmensliste_geodaten, by = "fmainid")
rm(IFLD_firms, Unternehmensliste_geodaten)



#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# Hinzufügen von Regionaldaten und Pendlerdaten ----
#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Einlesen der Datei Ortschaften

Ortschaften <- read.xlsx(file = "data/Ortschaften.xlsx", sheetIndex = 1)


Ortschaften <- Ortschaften[,c(1:5)]


Ortschaften <- Ortschaften %>%
  separate_rows(Postleitzahl..Postleitzahl, sep = ",") %>%         
  mutate(Postleitzahl..Postleitzahl = str_trim(Postleitzahl..Postleitzahl)) %>%           
  filter(Postleitzahl..Postleitzahl != "")    


Ortschaften <- Ortschaften %>%
  rename(
    PLZ = Postleitzahl..Postleitzahl,
    Gemeindekennzahl = Gemeinde..Gemeindekennzahl,
    Gemeinde = Gemeinde..Name
  )

# Variable mit PLZ und Name:
Ortschaften$PLZ_Name <- paste(Ortschaften$PLZ, Ortschaften$Name, sep = ", ")


# Gleiche Variable im data-Datensatz:
data$PLZ_Name <- paste(data$f04, data$f05, sep = ", ")



# Manche gehören zu unterschiedlichen Gemeinden, es wird nur eine beibehalten:
Ortschaften <- Ortschaften[!duplicated(Ortschaften$PLZ_Name),]

# Welche Orte in data sind auch in Ortschaften?
table(data$PLZ_Name %in% Ortschaften$PLZ_Name)

# Welche sind nicht zuordenbar?

zuord <- data$PLZ_Name[!data$PLZ_Name %in% Ortschaften$PLZ_Name]
zuord <- unique(zuord)


write.xlsx(zuord, file = "data/zuord.xlsx")

zuord2 <- Ortschaften$PLZ_Name

write.xlsx(zuord2, file = "data/zuord2.xlsx")


matched <- read.xlsx(file = "data/zuord_matched.xlsx", sheetIndex = 1)

rm(zuord, zuord2)

data <- left_join(data, matched, by = c("PLZ_Name" = "OeNB"))

data$PLZ_Name[!is.na(data$Best_Match_Statistik_Austria)] <- data$Best_Match_Statistik_Austria[!is.na(data$Best_Match_Statistik_Austria)]

data$Best_Match_Statistik_Austria <- NULL


# Zum Datensatz hinzufügen:
data <- left_join(data, Ortschaften, by = "PLZ_Name")


table(is.na(data$Ortschaftskennzahl))

# Hinzuspielen der Makro-Daten


Pendler <- read.xlsx(file = "data/Pendler_Statistik_2021.xlsx", sheetIndex = 3, startRow = 3)
Pendler$Gemeindenummer <- as.character(Pendler$Gemeindenummer)

Pendler <- Pendler %>% dplyr::select(Gemeindenummer,
                              "Pendler" = proportion.of.commuters..in...,
                              "Population" = population.total,
                              "Unter15" = persons.under.15.years..in...,
                              "Uber65" = persons.65.years.and.over..in...,
                              "Ausl" = foreign.citizens...in...,
                              "Beschaftigung" = employment.rate..15.64.years.,
                              "Arbeitslosigkeit" = unemployment.rate..15.years.and.over.,
                              "Haushalte" = private.households,
                              "Haushalt_size" = average.household.size..in.persons.,
                              "Families" = families 
)



data <- left_join(data, Pendler, by = c("Gemeindekennzahl" = "Gemeindenummer"))

# Matrei und Fürstenfeld haben eine falsche Gemeindenummer?

data$Pendler[data$Gemeinde == "Fürstenfeld"] <- 56.9
data$Pendler[data$Gemeinde == "Matrei am Brenner"] <- 81.4



#++++++++++++++++++++++++++++++++++++++++++++++++++++
# Hinzufügen der NUTS-Daten:

nuts <- read.xlsx(file = "data/RegGemVz2025.xlsx", sheetName = "Gemeinden")

nuts <- nuts %>% dplyr::select("Gemeindekennzahl" = Gemeinde.kennziffer, "nuts3" = NUTS3.Code)
nuts$Gemeindekennzahl <- as.character(nuts$Gemeindekennzahl)


nuts <- nuts %>% distinct(Gemeindekennzahl, .keep_all = TRUE)


data <- left_join(data, nuts, by = c("Gemeindekennzahl" = "Gemeindekennzahl"))



#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# Daten gruppieren auf Gemeindeebene ----

data2 <- data %>% dplyr::group_by(Gemeindekennzahl) %>% 
                            summarise(Mitarbeiter = sum(MITARBEITER, na.rm = TRUE),
                                      Bilanzsumme = sum(BILANZSUMME, na.rm = TRUE),
                                      Umsatz = sum(JAHRESUMSATZ, na.rm = TRUE),
                                      Anzahl = n(),
                                      Population = mean(Population, na.rm = TRUE),
                                      Beschaftigung = mean(Beschaftigung, na.rm = TRUE),
                                      Arbeitslosigkeit = mean(Arbeitslosigkeit, na.rm = TRUE),
                                      Haushalte = mean(Haushalte, na.rm = TRUE),
                                      Families = mean(Families, na.rm = TRUE)
                                        )



data2 <- left_join(gemeinden, data2, by = c("iso" = "Gemeindekennzahl"))
Gemeindedaten <- data2




save(Gemeindedaten, file = "data/Gemeindedaten.Rdata")




 
