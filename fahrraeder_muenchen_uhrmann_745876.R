
# Laden der relevanter Libraries
library(zoo)
library(car)
library(tidyverse) # für die Plots
library(lmtest) # für den coeftest
library(sandwich)
library(rpart)
library(GGally)
library(corrplot) # plotten der Korrelation
library(neuralnet)
library(NeuralNetTools)
library(caret) # wird für die erzeugung des Samples benötigt

# ---

seed = 2024
set.seed(seed)

# ---

# Implementierung der Datensaetze
all_bike_frame = list(
  weather_jan = read.csv("2023_01_weather.csv"),
  weather_feb = read.csv("2023_02_Weather.csv"),
  weather_mar = read.csv("2023_03_weather.csv"),
  weather_apr = read.csv("2023_04_weather.csv"),
  weather_may = read.csv("2023_05_weather.csv"),
  weather_jun = read.csv("2023_06_weather.csv"),
  weather_jul = read.csv("2023_07_weather.csv"),
  weather_aug = read.csv("2023_08_weather.csv"),
  weather_sep = read.csv("2023_09_weather.csv"),
  weather_oct = read.csv("2023_10_weather.csv"),
  weather_nov = read.csv("2023_11_weather.csv"),
  weather_dec = read.csv("2023_12_weather.csv")
)

# ---


# Prüfen des Datensatzes auf Vollständigkeit, Konsistenz, etc.
# prüfen der Dataframes
index = 1
# Ggf hier einen alternativen Dataframe setzen, nativer Frame 1
col_count = 0
err = list() # liste mit den Indexen falscher Frames
names = list()

repeat {
  # check des Dataframes auf Konsistenz der Spalten
  # Prüfen der Frames auf gleiche Spaltenanzahl und Überschreiten der üblichen Spaltenmenge
  
  if (col_count == 0) {
    col_count = ncol(all_bike_frame[[index]])
  } else if (col_count != ncol(all_bike_frame[[index]])){
    cat("Frame mit Index", index, "hat abweichende Menge an Spalten! \n")
    err = append(err, index)
  } else if (ncol(all_bike_frame[[index]]) > 12){
    cat("Frame mit Index", index, "überschreitet die übliche Menge an Spalten \n")
    err = append(err, index)
  }
  
  # Gibt aus welche Frames ggf. falsch definiert und gibt den Basisframe aus
  index = index + 1 
  if (index > length(all_bike_frame) ){
    cat("Abweichende Spaltenmenge in", length(err), "Dataframe festgestellt. \n")
    if (length(err) > length(all_bike_frame)) {
      cat("Probleme mit Großteil der Frames festgestellt. Ggf. Problem mit Default Frame. \n")
    }
    print(head(all_bike_frame[[1]]))
    break
  }
}

# ---

# Prüfen der verschiedenen Parametereigenschaften für unpassenden Frame

str(all_bike_frame[12])

# Anpassen des unpassenden Dataframes
all_bike_frame[[12]][1] = NULL

# ---

# Entfernen nicht relevanter Spalten und Reihen

# Uhrzeiten und Richtungen entfernen
#   Uhrzeiten nicht relevant, da Abgrenzung durch Datum erfolgt
#   Richtung nicht relevant, da wir Gesamtdaten betrachten
for (x in 1:(length(all_bike_frame))) {
  all_bike_frame[[x]] = all_bike_frame[[x]][-c(2:3,5:6)]
}

# ---

# Pruefen auf NA-Values
na_list = list()
for (frame in all_bike_frame) {
  if (nrow(which(is.na(frame), arr.ind=TRUE)) != 0){
    na_list = (which(is.na(frame), arr.ind=TRUE))
    print(frame[na_list,])
  }
}
#NA Values in Frame fuer Juni!
#Nur fuer Kreuther!

# ---

# Ist der Frame weiterhin enthalten -> Pruefen fuer die restlichen Frames

for (frame in 1:length(all_bike_frame)) {
  if (any(all_bike_frame[[frame]][2]=="Kreuther")) {
    print(all_bike_frame[[frame]][1,1])
  }
}

# Kreuther nur bis Juni enthalten, nicht vorhanden in restelichen Frames

# ---

#Bootstrap fuer Kreuther bilden?
  #Ueberhaupt sinnvoll?


# Wie viele Instanzen der Kreuther Strasse existieren und
count = 0
for(frame in all_bike_frame) {
  count = count + length(which(frame$zaehlstelle=="Kreuther"))
}
cat("Es existieren", count, "Instanzen der Kreuther-Straße. Damit ist", count/365, "des Jahres 2023 abgedeckt. \n")

# Wir decken nicht einmal die Hälfte des Jahres ab und der Zaehler wurde bisher auch nicht wieder aufgebaut
# Ebenso handelt es sich scheinbar um eine Baustelle groessere Baustelle
#https://opendata.muenchen.de/dataset/daten-der-raddauerzaehlstellen-muenchen-2023
#   -> bilden eines Bootstraps damit vermutlich nicht wirklich sinnvoll

# ---

# Entfernen der Kreuther Straße

for (x in 1:(length(all_bike_frame))) {
  index = 1
  # liste der Indexe fuer Kreutherstraße
  pos = c()
  while (index != nrow(all_bike_frame[[x]])){
    if((all_bike_frame[[x]][index,2]) == "Kreuther"){
      pos = append(pos,index)
    }
    index = index + 1
  }
  if (length(pos) != 0) {
    all_bike_frame[[x]] = all_bike_frame[[x]][-c(pos),]
    cat("Kreuther Straße wurde entfernt von Frame", x, "\n")
  }
}

# ---

# Prüfen ob genügend Tage in den Monaten enthalten sind
mess_meng = 5 # Anzahl der Messgeraete
days = c(31,30,29,28)
for (frame in all_bike_frame) {
  for (day in days) {
    if (nrow(frame) %% day == 0 & nrow(frame)/mess_meng < 32 & nrow(frame)/mess_meng > 27) {
      cat((frame[1,1]), "hat stimmige Anzahl an Reihen mit", (nrow(frame)/mess_meng), "\n")
      break
    }
  }
}

# ---

#Verbinden der Dataframes, puefen und anpassen der Datum-Spalte
comp_frame = data.frame(all_bike_frame[[1]])

for (i in 2:length(all_bike_frame)) {
  comp_frame = rbind(comp_frame, all_bike_frame[[i]])
}

# Pruefen des gesamten frames
str(comp_frame)
dim(comp_frame)

# Formatieren des Datums in date-Format
comp_frame = comp_frame %>% mutate(datum=as.Date(datum, format="%Y.%m.%d"))
head(comp_frame)

# ---

# Definieren ergaenzenden Dataframes

wochentage = c("So", "Mo", "Di", "Mi", "Do", "Fr", "Sa")

# Feiertage
holidays = data.frame(
  name = c("Neujahr", "Heilige_Drei_Koenige", "Karfreitag", 
           "Ostermontag", "Tag_der_Arbeit", "Christi_Himmelfahrt", 
           "Pfingstmontag", "Fronleichnam", "Mariae_Himmelfahrt", 
           "Tag_der_Deutschen_Einheit", "Allerheiligen", 
           "1._Weihnachtsfeiertag", "2._Weihnachtsfeiertag"),
  
  start = as.Date(c("2023-01-01", "2023-01-06", "2023-04-07", "2023-04-10",
                    "2023-05-01", "2023-05-18", "2023-05-29", "2023-06-08",
                    "2023-08-15", "2023-10-03", "2023-11-01", "2023-12-25",
                    "2023-12-26"), format = "%Y-%m-%d"),
  
  end = as.Date(c("2023-01-01", "2023-01-06", "2023-04-07", "2023-04-10",
                  "2023-05-01", "2023-05-18", "2023-05-29", "2023-06-08",
                  "2023-08-15", "2023-10-03", "2023-11-01", "2023-12-25",
                  "2023-12-26"), format = "%Y-%m-%d")
)
head(holidays)

# definieren der Start und nicht inklusiven Ende der Jahreszeiten
seasons = data.frame(
  name = c("Fruehling", "Sommer", "Herbst"),
  start = as.Date(c("2023-03-20", "2023-06-21", "2023-09-23"), format = "%Y-%m-%d"),
  end = as.Date(c("2023-06-20", "2023-09-21", "2023-12-21"), format = "%Y-%m-%d")
)
head(seasons)

# definieren ausgewaehlter Grossevents
events = data.frame(
  name = c("Fruehlingsfest", "Muenchen_Pride_Weeks", "Tollwood_Sommer",
           "Superbloom_Festival",
           "Oktoberfest", "Toolwood_Winter", "Christkindlmarkt"),
  
  start = as.Date(c("2023-04-21", "2023-06-10", "2023-06-15", "2023-09-02" ,"2023-09-16", 
                    "2023-11-23", "2023-11-27"), format = "%Y-%m-%d"),
  
  end = as.Date(c("2023-05-07","2023-06-25", "2023-07-16", "2023-09-03", "2023-10-03",
                  "2023-12-31", "2023-12-24"), format = "%Y-%m-%d")
)

print(events)

# ---

# Einfuegen der Wochentage

comp_frame$wochentage = c("")
# Sortierung nach Datum um einfuegen zu erleichtern
comp_frame = comp_frame[order(comp_frame$datum),]


head(comp_frame)
index = 1
index2 = 1

repeat {
  comp_frame[index:(index + 4),length(comp_frame)] = wochentage[index2] # +4 um alle Zaehler abzudecken
  index = index + 5 # Sprung zum naechsten Wochentag
  
  # Looped durch die Wochentage um out of bounds zu vermeiden
  if (index2 < 7) {
    index2 = index2 + 1
  } else {
    index2 = 1
  }
  
  if (index > nrow(comp_frame)) {
    break
  }
}

print(head(comp_frame, n = 37)) # Abgleich mit mehr als einer Woche

# ---

# Definieren einer Funktion zum hinzufuegen der Dataframes
#   Erlaubt das auch das Einfuegen neuer Zeitraeume erfordet jedoch identische Formatierung

add_timeframe = function(main_frame, second_frame) {
  index = 1
  index2 = 1
  
  main_frame = main_frame[order(main_frame$datum),] # sicherstellen das geordnet
  
  while (index <= nrow(main_frame)) {
    # Datumsabgleich, wenn identisch beginnt einfuegen
    if (main_frame[index,1] == second_frame[index2,2]){
      # Definiert die Anzahl der anzupassenden Reihen / Multiplikation da 5 Zaehler
      x = length(second_frame[index2,2]:second_frame[index2,3]) * 5 
      # Einfuegen der Werte fuer die letzte Spalte des original Frames
      main_frame[index:((index+x)-1),length(main_frame)] = second_frame[index2,1]
      # Index gem. Zaehler erhoehen
      index = index + 4
      if (index2 < nrow(second_frame)){
        index2 = index2 + 1
      }
    }
    index = index + 1
  }
  return(main_frame)
}

# ---

# Anbinden der restlichen Dataframes

# Jahreszeiten
comp_frame$jahreszeit = c("Winter") # default fuer neue Spalte
comp_frame = add_timeframe(comp_frame,seasons)

# Feiertage
comp_frame$feiertage = c("Kein_Feiertag") # default fuer neue Spalte
comp_frame = add_timeframe(comp_frame,holidays)

# Events
comp_frame$events = c("Keine_Großveranstaltung") # default fuer neue Spalte
comp_frame = add_timeframe(comp_frame,events)


print(comp_frame)

# ---

# Pruefen des Frames

summary(comp_frame)
# Min = 0 für gesamt-Variable erscheint pro Tag unrealistisch aber nicht unmoeglich...
# Dimensionen
dim(comp_frame)
# data.types (ggf. chars für Neuronales faktorisieren...)
str(comp_frame)

# ---

# Plot's erstellen und anzeigen

plot_zaehler = ggplot(comp_frame, aes(x=zaehlstelle,y=gesamt)) + geom_boxplot()
plot_tage = ggplot(comp_frame, aes(x=wochentage,y=gesamt)) + geom_boxplot()
plot_season = ggplot(comp_frame, aes(x=jahreszeit,y=gesamt)) + geom_boxplot()
plot_event = ggplot(comp_frame, aes(x=events,y=gesamt)) + geom_boxplot() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

x11()
  plot(plot_zaehler)
x11()
  plot(plot_tage)
x11()
  plot(plot_season)
x11()
  plot(plot_event)

# ---

  err = c(which(comp_frame$gesamt == 0, arr.ind = T)) # index aller Reihen mit gesamt == 0
  comp_frame[(err),]
  
  # Was sind uebliche Werte fuer Margareten?
  all_mar = c(which(comp_frame$zaehlstelle == "Margareten", arr.ind = T))
  head(comp_frame[(all_mar),], n = 30) # Teils mehrere Tausend
  
  # Ausschliesslich Margareten -> ungewhöhnlich da normalerweise stark befahren...
  #   -> Ursache: Defekt nach Bauarbeiten von 09-05/10-25
  # https://opendata.muenchen.de/dataset/daten-der-raddauerzaehlstellen-muenchen-2023/resource/93250158-a33d-47b8-abb4-5aa8ea976bdb
  
# ---

# Visualisierung
  

plot_marg = ggplot(comp_frame[all_mar,], aes(x=datum, y=gesamt)) + geom_point() + geom_smooth() + labs(title = "Abb. 01 | Margareten original") + theme_minimal() # all_mar ist vector mit allen Margareten Reihen.

comp_frame_split = split(comp_frame, comp_frame$zaehlstelle) # split in verschiedene Frames nach Zaehlerstelle
plot_arnu = ggplot(comp_frame_split$Arnulf, aes(x=datum, y=gesamt)) + geom_point() + geom_smooth() + labs(title = "Arnulf") + theme_minimal()
plot_olymp = ggplot(comp_frame_split$Olympia, aes(x=datum, y=gesamt)) + geom_point() + geom_smooth() + labs(title = "Olympia") + theme_minimal()
plot_hirs = ggplot(comp_frame_split$Hirsch, aes(x=datum, y=gesamt)) + geom_point() + geom_smooth() + labs(title = "Hirsch") + theme_minimal()
plot_erha = ggplot(comp_frame_split$Erhardt, aes(x=datum, y=gesamt)) + geom_point() + geom_smooth() + labs(title = "Erhardt") + theme_minimal()

x11()
  plot(plot_marg) # Man erkennt ein Loch in den Daten
x11()
  plot(plot_arnu)
x11()
  plot(plot_olymp)
x11()
  plot(plot_hirs)
x11()
  plot(plot_erha)

# ---

# Dateninputation Margaretenstraße
  
# Vielleicht können Werte aus anderen Dataframes direkt imputiert werden?
  # Durchschnitt unter Beachtung der fehlenden Werte, tendenziell können Werte kleiner ausfallen
  cat("Margareten:",mean(comp_frame_split$Margareten[c(which(comp_frame_split$Margareten$gesamt != 0, arr.ind = T)),3]),
      "\n")
  lost_date = which(comp_frame_split$Margareten$gesamt == 0) # definiert die Indexe der 0 Tage der Margareten
  
  cat("Arnulf:", mean(comp_frame_split$Arnulf$gesamt[-lost_date]), "\n")
  cat("Olympia:", mean(comp_frame_split$Olympia$gesamt[-lost_date]), "\n")
  cat("Hirsch:", mean(comp_frame_split$Hirsch$gesamt[-lost_date]), "\n")
  cat("Erhardt:", mean(comp_frame_split$Erhardt$gesamt[-lost_date]), "\n")

# keine wikrlich stimmigen durchschnitte
  
# ---
  
# Ermitteln der Indexe der fehlenden Daten und ggf. Anpassung  
comp_frame_split$Margareten[c((lost_date[1]-7):(lost_date[length(lost_date)]+7)),] 
# vollständig geöffnet wurde die Baustelle vermutlich 5 Tage später

lost_date = seq(lost_date[1],lost_date[length(lost_date)] + 5)

# Entfernen der betroffenen Werte
comp_frame_split$Margareten[c((lost_date[1]):(lost_date[length(lost_date)])),3] = NA

# ---

# Generieren von Zufallswerten fuer die Fehlenden Daten

set.seed(seed) # Repl
mar_avg = mean(comp_frame_split$Margareten$gesamt, na.rm = TRUE) # ermitteln des Durchschnitts des Dataframes
w_mar_avg = 0.8 * mar_avg # Gewichteter Mean um den absteigenden Trend der Zeitserie besser repräsentieren zu können

# Imputation des Means in Datensatz
comp_frame_split$Margareten[lost_date,]$gesamt = w_mar_avg

# Plotten der eingesetzten Werte
plot_marg = ggplot(comp_frame_split$Margareten, aes(x=datum, y=gesamt)) + geom_point() + geom_smooth() + labs(title = "Abb. 02 | Imputation nur angepasster Mean") + theme_minimal()
x11()
  plot(plot_marg)

  
mar_sd = sd(comp_frame_split$Margareten$gesamt, na.rm = TRUE) # berechnen der Abweichung um nicht 

imp_data = round(rnorm(length(lost_date), mean = w_mar_avg, sd = mar_sd)) # introduce some randomness
imp_data = sqrt(imp_data**2) # Negative gesamtzahl nicht möglich -> korrektur

# Imputierte Daten
print(imp_data)

# Imputation
comp_frame_split$Margareten[lost_date,]$gesamt = imp_data

# ---

# Plotten des Dataframes

plot_marg = ggplot(comp_frame_split$Margareten, aes(x=datum, y=gesamt)) + geom_point() + geom_smooth() + labs(title = "Abb. 03 | Imputation mit Abweichung aus Margareten") + theme_minimal()
x11()
  plot(plot_marg) # starke Streuung und wir beachten in keiner Weise die Zeitseries

# ---
  
# Entfernen der Imputierten Werte

  comp_frame_split$Margareten[c((lost_date[1]):(lost_date[length(lost_date)])),3] = NA
  
# ---
  
# Koennen wir die Varianz aus anderen Dataframes benutzen

list = colnames(comp_frame)[4:8] # relevante Spaltennamen
index = seq(1:5)

while (index[5] <= nrow(comp_frame)) {
  
  for (x in seq(length(list))) {
    if (length(unique(comp_frame[index,list])[[x]]) != 1) { # triggert wenn unterschiedliche Werte erkannt werden.
      print(comp_frame$datum[(index[1])])
      print(list[x])
      break
    }
  }
  
  index = index + 5
}

# ---
  
# Hat einer der anderen Dataframes eine aehnliche Abweichung? Vergleich des Coefficient of Variation
  
cv_mar = sd(comp_frame_split$Margareten$gesamt[-lost_date], na.rm = TRUE) / mean(comp_frame_split$Margareten$gesamt[-lost_date], na.rm = TRUE)
  
cv_arn = sd(comp_frame_split$Arnulf$gesamt[-lost_date], na.rm = TRUE) / mean(comp_frame_split$Arnulf$gesamt[-lost_date], na.rm = TRUE)
cv_oly = sd(comp_frame_split$Olympia$gesamt[-lost_date], na.rm = TRUE) / mean (comp_frame_split$Olympia$gesamt[-lost_date], na.rm = TRUE)
cv_hir = sd(comp_frame_split$Hirsch$gesamt[-lost_date], na.rm = TRUE) / mean(comp_frame_split$Hirsch$gesamt[-lost_date], na.rm = TRUE)
cv_erh = sd(comp_frame_split$Erhardt$gesamt[-lost_date], na.rm = TRUE) / mean(comp_frame_split$Erhardt$gesamt[-lost_date], na.rm = TRUE)

# Relevant für Tab. 03
print(cv_mar)
print(cv_arn) # Dieser ist ähnlichsten aber ähnlich genug?
print(cv_oly)
print(cv_hir)
print(cv_erh)

print(cv_arn / cv_mar) # gerade unter 5%
# -> wir nehmen an das die Abweichung fuer die fehlenden Daten ähnlich ist

# ---
# Coefficient of Variation für fehlende Tage
cv_arn = sd(comp_frame_split$Arnulf$gesamt[lost_date], na.rm = TRUE) / mean(comp_frame_split$Arnulf$gesamt[lost_date], na.rm = TRUE)

# Alle Tage ohne Oktoberfest
lost_wo_okt = lost_date[! lost_date %in% (which(comp_frame_split$Arnulf$events == "Oktoberfest"))]

# ---

week_day = unique(comp_frame_split$Margareten$wochentage[lost_date]) # Start der Woche in diesem Fall Dienstag, da erster fehlender Wert
mean_wo_okt = c()
sd_wo_okt = c()

#Erzeugt zwei Vectoren mit entsprechenden means und Abweichungen
for (x in week_day) {
  new_mean = (mean(comp_frame_split$Arnulf[lost_wo_okt,]$gesamt[comp_frame_split$Arnulf[lost_wo_okt,]$wochentage == x]))
  new_sd = (sd(comp_frame_split$Arnulf[lost_wo_okt,]$gesamt[comp_frame_split$Arnulf[lost_wo_okt,]$wochentage == x]))
  mean_wo_okt = c(mean_wo_okt, new_mean)
  sd_wo_okt = c(sd_wo_okt, new_sd)
}

print(week_day)
print(mean_wo_okt)
print(sd_wo_okt)

# ---

# Die Abweichung während des Oktoberfest könnte sich stark von der üblichen Abweichung in dem Zeitraum unterscheiden -> separate Betrachtung der Abweichungen

mean_okt = c()
sd_okt = c()

for (x in week_day) {
  new_mean = mean(comp_frame_split$Arnulf$gesamt[comp_frame_split$Arnulf$events == "Oktoberfest" & 
                                                   comp_frame_split$Arnulf$wochentage == x])
  new_sd = sd(comp_frame_split$Arnulf$gesamt[comp_frame_split$Arnulf$events == "Oktoberfest" & 
                                               comp_frame_split$Arnulf$wochentage == x])
  
  mean_okt = c(mean_okt, new_mean)
  sd_okt = c(sd_okt, new_sd)
}

print(week_day)
print(mean_okt)
print(sd_okt)

# ---

# Einfuegen der Daten ohne Oktoberfest

set.seed(seed)
x = 1
rm(pos)

while (x <= length(week_day)) {
  new_mean = w_mar_avg * (mean_wo_okt[x] / mean(comp_frame_split$Arnulf[lost_wo_okt,]$gesamt))
  pos = which(comp_frame_split$Margareten[lost_wo_okt,]$wochentage == week_day[x])
  
  imp_data = round(rnorm(length(pos), mean = new_mean, sd = sd_wo_okt[x])) # erzeugen der Zufallswerte
  imp_data = sqrt((imp_data**2)) # make sure this is not negative
  
  # Eingesetzte Werte nach Wochentag
  print(week_day[x])
  print(imp_data)
  
  comp_frame_split$Margareten[lost_wo_okt,]$gesamt[pos] = imp_data # Werte einfügen
  
  x = x + 1
}

# ---

# Ploten der Daten

plot_marg = ggplot(comp_frame_split$Margareten, aes(x=datum, y=gesamt)) + geom_point() + geom_smooth() + labs(title = "Anpassung ohne Oktoberfest") + theme_minimal()
x11()
  plot(plot_marg)

# ---
  
# Alle Tage des Oktoberfests nach Index
lost_w_okt = lost_date[lost_date %in% (which(comp_frame_split$Arnulf$events == "Oktoberfest"))]
print(lost_w_okt)
print(comp_frame_split$Arnulf[lost_w_okt,])

# ---

# Ermittelt den angepassten Durchschnitte für alle Tage während des Oktoberfest und erzeugt Zufallswerte

set.seed(seed)
x = 1
rm(pos)

while (x <= length(week_day)) {
  new_mean = w_mar_avg * (mean_okt[x] / mean(comp_frame_split$Arnulf[lost_wo_okt,]$gesamt)) # angepasster mean an das Oktoberfest
  pos = which(comp_frame_split$Margareten[lost_w_okt,]$wochentage == week_day[x]) # indexe der entsprechenden Tage
  
  imp_data = round(rnorm(length(pos), mean = new_mean, sd = sd_okt[x])) # erzeugen der Zufallswerte
  imp_data = sqrt((imp_data**2)) # make sure this is not negative
  
  print(week_day[x])
  print(imp_data)
  
  comp_frame_split$Margareten[lost_w_okt,]$gesamt[pos] = imp_data # Werte einfügen
  
  x = x + 1 # next iteration
}

# ---

# Ploten der Daten

plot_marg = ggplot(comp_frame_split$Margareten, aes(x=datum, y=gesamt)) + geom_point() + geom_smooth() + labs(title = "Abb. 04 | Imputation mit angepasster Abweichung") + theme_minimal()
x11()
  plot(plot_marg) 

# ---

# Verbinden in den alten Dataframe
comp_frame = unsplit(comp_frame_split, comp_frame$zaehlstelle)

# ---

plot_all = ggplot(comp_frame, aes(x=datum, y=gesamt)) + geom_point() + geom_smooth() + labs(title = "Gesamte Fahrraddaten nach Standort") + theme_minimal()
x11()
  plot(plot_all)

# ---

# Verallgemeinerung der Daten 

comp_frame_mod = comp_frame[-c(2)]

# Wir koennen den Mean benutzen da alle daten fuer die entsprechenden Parameter identisch sind
comp_frame_mod = comp_frame_mod %>% group_by(datum) %>% summarize(gesamt = sum(gesamt), 
                                                                  min.temp = mean(min.temp),
                                                                  max.temp = mean(max.temp),
                                                                  niederschlag = mean(niederschlag),
                                                                  bewoelkung = mean(bewoelkung),
                                                                  sonnenstunden = mean(sonnenstunden))

# Die Label müssen noch zusätzlich eingefügt werden.

index = 1 # iteriert durch die Reihen des vollständigen Frames
index2 = 1 # iteriert durch die Reihen des modifizierten Frames

while (index <= nrow(comp_frame)) {
  comp_frame_mod$wochentage[index2] = (comp_frame$wochentage[index])
  comp_frame_mod$jahreszeit[index2] = (comp_frame$jahreszeit[index])
  comp_frame_mod$feiertage[index2] = (comp_frame$feiertage[index])
  comp_frame_mod$events[index2] = (comp_frame$events[index])
  
  index = index + 5
  index2 = index2 + 1
}

comp_frame_mod

# ---

# Angepasster Datenframe um alle Daten zu erfassen.
plot_all = ggplot(comp_frame_mod, aes(x=datum, y=gesamt)) + geom_point() + geom_smooth() + labs(title = "Abb. 05 | Radverkehr verbunden") + theme_minimal()
x11()
  plot(plot_all)

# ---
  
# Erzeugen eines Abgleichs um eine grafische Gegenüberstellung zu ermöglichen
veri = comp_frame_split[-4]

veri = unsplit(veri, c(comp_frame_split$Arnulf$zaehlstelle, comp_frame_split$Erhardt$zaehlstelle, comp_frame_split$Hirsch$zaehlstelle, comp_frame_split$Olympia$zaehlstelle))
veri = veri[-c(2)]
veri = veri %>% group_by(datum) %>% summarize(gesamt = sum(gesamt), 
                                              min.temp = mean(min.temp),
                                              max.temp = mean(max.temp),
                                              niederschlag = mean(niederschlag),
                                              bewoelkung = mean(bewoelkung),
                                              sonnenstunden = mean(sonnenstunden))
index = 1
index2 = 1

while (index <= nrow(comp_frame)) {
  veri$wochentage[index2] = (comp_frame$wochentage[index])
  veri$jahreszeit[index2] = (comp_frame$jahreszeit[index])
  veri$feiertage[index2] = (comp_frame$feiertage[index])
  veri$events[index2] = (comp_frame$events[index])
  
  index = index + 5
  index2 = index2 + 1
}


plot_all = ggplot(veri, aes(x=datum, y=gesamt)) + geom_point() + geom_smooth() + labs(title = "Abb. 06 | Radverkehr ohne Margareten") + theme_minimal()
x11()
  plot_all

# ---  

rm(comp_frame_split) # entfernen der comp_frame_split liste -> wird nicht mehr benoetigt

# ---

# Prüfen auf der Correlation der verschiedenen Parameter
cols = c(1,8:11)
correlation = cor(comp_frame_mod[-cols])
x11()
  corrplot(correlation, method = "number", title = "Abb. 07 | Korrelation der Parameter", mar=c(0,0,1,0),)
  # Man erkennt eine hohe correlation sowhol zwischen min.temp und max.temp als auch zwischen bewoelkung & sonnenstunden
    # temperaturen sollen beide in das zukünftige modell einfließen -> behalten, aber für evaluierung berücksichtigen
    # sonnnenstuden repräsentieren mit den 0.68 die gesamtzahl besser -> entfernen bewoelkung

# entfernen bewoelkung
  comp_frame_mod["bewoelkung"] = NULL
  comp_frame_mod
  
# ---

# Begin des Modeling

# Erzeugen des Daten-Splits
set.seed(seed)

df = comp_frame_mod[,-1] # neuer Frame für editierung / datum exkludiert

groups = paste(df$wochentage, df$jahreszeit) # erzeugt gruppen die später im Sampling ausgeglichen dargestellt werden sollen
# Andernfalls wäre es möglich das schlecht verteilte trainings-/testdaten erzeugt werden

# Erzeugen der Indexe für den Split
train_index = createDataPartition(groups, p = 0.8, list = FALSE)


# Split der Daten in Training, Test und y-Werte der Testdaten
train = as.data.frame(df[train_index, ]) # Split der Trainingsdaten
test = as.data.frame(df[-train_index, ]) # Split der Testdaten

# ---

# Verifizieren der Sample Verteilung

# Prüfen der Verteilungen für die einzelnen Wochentage
table(df$wochentage) / nrow(df)
table(train$wochentage) / nrow(train)
table(test$wochentage) / nrow(test)

# Prüfen der Verteilungen für die Jahreszeiten
table(df$jahreszeit) / nrow(df)
table(train$jahreszeit) / nrow(train)
table(test$jahreszeit) / nrow(test)

# ---

# Hot Encoding 
df = model.matrix(~ . - 1, data = df ) # Hot Encoding

train = as.data.frame(df[train_index, ])
test = as.data.frame(df[-train_index, ])
y_test = df[-train_index,1] # für spätere Verifizierung

# ---

# gibt MSE, RMSE, rRMSE, und R2 als vekcor für die zuletzt erzeugten Trainings/Testdaten und die y_label aus 
evalu = function(inp_model, transformed = F){
  
  if (transformed) {
    pred = predict(inp_model, test[-1]) * scaler$std[1] + scaler$mean[1]
    y = y_test * scaler$std[1] + scaler$mean[1] # wird separat gesetzt um die Standardtisierung für y_test nicht zu überschreiben
  } else {
    pred = predict(inp_model, test[-1])
    y = y_test # damit die Funktionen unten trotzdem funktionieren...
  }
  
  mse = mean((y - pred)^2) # Mean Squared Error
  rmse = sqrt(mse) # Root Mean Squared Error
  rrmse = rmse / mean(as.data.frame(df)$gesamt) #Relative Root Mean Squared Error
  R2 = round(cor(pred, y)^2,6) # Residuenquadrate
  
  testresult = c("MSE" = mse, "RMSE" = rmse, "RRMSE" = rrmse, "R2" = R2)
  
  for (x in 1:length(testresult)) {
    print(testresult[x])
  }
  
  return(testresult)
  
}

# ---

# vergleicht alle resultierenden Metriken um eine performance evaluation zu beschleunigen
compr = function(model_result1, model_result2) {
  print("Vergleich Model1 - Model2")
  for (x in (model_result1 - model_result2)) {
    print(x)
  }
}

# ---

# Funktion die relevante Plots für ein Modell erzeugt
# transformed wird benötigt um für eine spätere Daten transformation die Daten leichter interpretierbar zu machen.
plot_model = function(inp_model, transformed = F, name1 = "Performance Daten: München Fahrradnutzungszahlen", name2 = "Residuenplot nach Index") {
  plot_data = data.frame(echte = y_test, vorhergesagte = predict(inp_model, test))
  # Rückrechnung sollte eine Skalierung auf die Daten angewandt worden sein.
  if (transformed) {
    plot_data = plot_data * scaler$std[1] + scaler$mean[1]
    plot_data[2] = round(plot_data[2])
  }
  
  # hinzufügen von Index- und Residueninformationen
  plot_data[3] = data.frame(index = (1:length(y_test)))
  plot_data[4] = (plot_data[1] - plot_data[2])
  colnames(plot_data)[4] = "residuen" # der Name konnte nicht schön direkt angepasst werden -> Korrektur
  
  # Plottet die Vorhersagungen gegen die echten Werte
  model_plot1 = ggplot(plot_data, aes(x = echte, y = vorhergesagte)) +  geom_point() + geom_abline(intercept = 0, slope = 1, color = "blue") +
    labs(title = name1) + theme_minimal()
  x11()
    plot(model_plot1) # plot 
  
  # Plottet die Residuen gegen den Index
  model_plot2 = ggplot(plot_data, aes(x = index, y = residuen)) + geom_line() + # Scatterplot der Residuen
    geom_hline(yintercept = 0, color = "blue") + # Horizontale Linie bei y=0
    labs(title = name2) + theme_minimal()
  x11()
    plot(model_plot2)
}
# ---

# Die lineare Regression wird die Natur der Daten vermutlich nicht gut repräsentieren können
# trotzdem wäre ein gutes lineares Modell ein benchmark mit dem alternative Modelle vergleichen könnte


# 1. Lineares Modell

# Lineares Modell mit allen Parametern
model1 = lm(gesamt ~ ., data = train)
# ---

# Model1 Prüfen der Metriken
model1_res = evalu(model1) # Metriken model1
plot_model(model1)
# ---

reset(model1)
bptest(model1)
coeftest(model1) # Unter umständen könnte man die wochentage in Kategorien zusammenfassen 
# ---

# 2. Lineares Modell
# Nur die ursprünglichen Parameter sind enthalten

train = train[,1:5]
test = test[,1:5]

model2 = lm(gesamt ~ ., data = train)
coeftest(model2)
# ---

# Model2 Prüfen der Metriken und Modelvergleich
model2_res = evalu(model2)
compr(model2_res, model1_res)
# R2 - Starke Verschlechterung der Metriken
# ---

# 3. Lineares Modell
# Viele Parameter in modell1, vermutlich Überspezifiziert -> Verallgemeinerung einiger Parameter

# Reset des Dataframe
df = comp_frame_mod[,-1]

# Verallgemeinern der Wochentage -> stimmige zusammenfassung und laut coeftest relevant
df$wochentage = ifelse(((df$wochentage != ("Sa")) & (df$wochentage != ("So"))), 0, 1) # definiert wochenende als Bool

df$feiertage = ifelse(df$feiertage == "Kein_Feiertag", 0, 1)
names(df)[names(df) == "wochentage"] = "wochenende"

train = as.data.frame(df[train_index, ])
test = as.data.frame(df[-train_index, ])

model3 = lm(gesamt ~ ., data = train)

# ---
# Evaluation Model3
model3_res = evalu(model3)
compr(model3_res, model1_res)
# R2 - insgesammt eine Verbesserung zu Model1

coeftest(model3)
# ---

# Speichern des bisherigen Dataframe für zukünftige Zwecke
df_opt = df
# ---

# 4. Lineares Modell
# Viele der Events scheinen relevant zu sein, vielleicht hilft hier auch eine verallgemeinerung 
df$events = ifelse(df$events == "Keine_Großveranstaltung", 0, 1)

train = as.data.frame(df[train_index, ])
test = as.data.frame(df[-train_index, ])

model4 = lm(gesamt ~ ., data = train)
# ---

# Evaluation Model4
model4_res = evalu(model4)
compr(model4_res, model3_res)
# Verallgemeinerung der Events hat Performance in allen aspekten verschlechtert
coeftest(model4) # Parameter der Events jetzt keine Signifikanz nach mehr nach HAC SE
# ---

# 5. Lineares Modell
# Zeile wiederherstellen
df$events = comp_frame_mod$events

# Superbloom_Festival und Toolwood_Winter gelten laut coeftest von mod model3 als unwichtig
# entfernen wir die Beiden

df$events[df$events == "Superbloom_Festival"] = "Keine_Großveranstaltung"
df$events[df$events == "Toolwood_Winter"] = "Keine_Großveranstaltung" # Christkindlmarkt ist zu diesem Zeitpunkt schon beendet

train = as.data.frame(df[train_index, ])
test = as.data.frame(df[-train_index, ])

model5 = lm(gesamt ~ ., data = train)
# ---

# Evaluation Model5
model5_res = evalu(model5)
compr(model5_res, model4_res) # Model5 performt besser! Auch gegen Model3?
compr(model5_res, model3_res) # Model3 performt tendenziell immer noch am besten / Performance ist aber nicht viel schlechter zu 3... -> vielleicht besser durch Ockhams?
coeftest(model5)
# ---

# 6. Lineares Model
# min.temp hatte eine hohe Korrelation zu max.temp, wie läuft es ohne?
df = df_opt
df = df[-2]

train = as.data.frame(df[train_index, ])
test = as.data.frame(df[-train_index, ])

model6 = lm(gesamt ~ ., data = train)
# ---

# Evaluation Model6
model6_res = evalu(model6)
compr(model6_res, model3_res) # sehr geringe Verbesserung.

plot_model(model6)
coeftest(model6)
# ---

# Speichern des bisherigen Dataframe für zukünftige Zwecke
df_opt = df
# ---

vif(model6) # Die Jahreszeiten weisen eine starke Autokorrelation auf, vermutlich mit den Sonnenstunden.
# ---

# 7. Lineares Modell
df = df[-6] # entfernen der Jahreszeiten

train = as.data.frame(df[train_index, ])
test = as.data.frame(df[-train_index, ])

model7 = lm(gesamt ~ ., data = train)
# ---

# Evaluation Model7
model7_res = evalu(model7)
compr(model7_res, model6_res) # nochmal eine bessere Performance

vif(model7)
# minimale Verschlechterung aber das Modell ist stark vereinfacht und die Werte für den Vif sind bedeutend besser -> wird weiter bearbeitet

coeftest(model7)
# ---

# 8. Lineares Modell
# Neues Testen mit entfernen des Superbloom und des Winter Tollwood
df$events[df$events == "Superbloom_Festival"] = "Keine_Großveranstaltung"
df$events[df$events == "Toolwood_Winter"] = "Keine_Großveranstaltung" # Christkindlmarkt ist zu diesem Zeitpunkt schon beendet

train = as.data.frame(df[train_index, ])
test = as.data.frame(df[-train_index, ])

model8 = lm(gesamt ~ ., data = train)
# ---

# Evaluation Model8
model8_res = evalu(model8) 
compr(model8_res, model7_res) # wieder minimale Verschlechterung, aber sehr gering -> wir behalten die Anpassung nach Ockham
plot_model(model8)
coeftest(model8)
# ---

# Zwischenspeichern des bisher optimalen Frames
df_opt = df
# ---

# 9. Lineares Modell
# entfernen des Oktoberfest, fällt in die Signifikanz ist aber am wenigsten Signifikant
df$events[df$events == "Oktoberfest"] = "Keine_Großveranstaltung"

train = as.data.frame(df[train_index, ])
test = as.data.frame(df[-train_index, ])

model9 = lm(gesamt ~ ., data = train)
# ---

# Zwischenspeichern des bisher optimalen Frames
df_opt = df
# ---

# Evaluation Model9

model9_res = evalu(model9)
compr(model9_res, model8_res) # Verschlechterung des Modells

coeftest(model9)
# ---

# Evaluation multiple Regression 
# Model8 hat in den Grundmetriken mit am besten performt und ist recht stark vereinfacht
# Loop erlaubt zugänglichere Darstellung der Metriken
for (x in model9_res) {
  print(x)
}

# wie steht es um die restlichen Tests?
# Liegt linearität vor? 
resettest(model9) # Abb. 08

# Te4st auf Heteroskedaszität
bptest(model9) # Abb. 10

# Test auf Autokorrelation
dwtest(model9) # Abb. 12

# Test auf Multikollinearität
vif(model9) # Abb. 13

# Test auf Normalverteilung
# Die Residuen wurden sollten in diesem Fall basierend auf den Test-Daten ermittlet werdem
model9_residuen = y_test - predict(model9, df_opt[-train_index,][-1])
shapiro.test(model9_residuen) # Abb. 14

plot_model(model9, F, "Abb. 09 | Veranschaulichung von R2 für model9", "Abb. 11 | Verhalten der Residuen nach Index für model9")


# Neuronale Netze

# Model 10 - Datenbearbeitung
df = comp_frame_mod[,-1] # Zurücksetzen auf unbearbeiteten Frame

df = model.matrix(~ . - 1, data = df ) # Hot Encoding

train = as.data.frame(df[train_index, ])
test = as.data.frame(df[-train_index, ])

# Skalieren der Werte
scaler = preProcess(train, method = c("center", "scale")) # Z-Score Normalisierung / wir ziehen den mean der entsprechenden parameter ab und teilen durch standard Abweichung 
train = predict(scaler, train)
test = predict(scaler, test)
y_test = test[,1] # für spätere Verifizierung


# erzeugt die Formel für das neuronale Netz / möchte man nicht händisch schreiben...
f = as.formula(paste("gesamt", "~", paste((colnames(train[-1])), collapse = " + ")))
# ---

# Model 10 - Konfiguration
set.seed(seed) # Replizierbarkeit

# ~23 Neuronen gemäß (2/3)*(|Input|+|Output|)
model10 = neuralnet(f, data = train, hidden = 3, err.fct = "sse", lifesign = "full", act.fct = "logistic", 
                    linear.output = T)

# Metriken
model10_res = evalu(model10, T)

compr(model10_res, model9_res) # Verschlechterung gegenüber Regression
# ---

# Model 11 - Datenbearbeitung
# Das 1. Netz ist sehr komplex, konzentrieren wir uns auf die moeglichst wenige parameter

train = train[,1:5] # nur die übrigen ursprünglichen Parameter
test = test[,1:5] # nur die übrigen ursprünglichen Parameter
# ---

# Model 11 - Konfiguration
set.seed(seed) # Replizierbarkeit

# Netzformel
f = as.formula(paste("gesamt", "~", paste((colnames(train[-1])), collapse = " + ")))

# 3 Neuronen gemäß (2/3)*(|Input|+|Output|)
model11 = neuralnet(f, data = train, hidden = 2, err.fct = "sse", lifesign = "full", act.fct = "logistic", 
                    linear.output = T)
model11_res = evalu(model11, T)
# R2 - Es fehlen vermutlich einige relevante Parameter aber für ein stark vereinfachtes Model auch nicht schlecht.

compr(model11_res, model9_res) # deutliche Verschlechterung
# ---

# Model 12 - Konfiguration
set.seed(seed) # Replizierbarkeit

# Netzformel
f = as.formula(paste("gesamt", "~", paste((colnames(train[-1])), collapse = " + ")))

# 7 Neuronen gemäß (2/3)*(|Input|+|Output|)
model12 = neuralnet(f, data = train, hidden = 2, err.fct = "sse", lifesign = "full", act.fct = "logistic", 
                    linear.output = T)
model12_res = evalu(model12, T)
compr(model12_res, model8_res) # etwas schlechtere Performance...
# Softplus würde hier R2 von 0.9 erzeugen
x11()
  lekprofile(model12, group_show = F, group_vals = c(0.4, 0.6))
# ---
  
# Model 13 - Datenbearbeitung
df = comp_frame_mod[,-1] # Zurücksetzen auf unbearbeiten Frame

df = df[-c(2)] # entfernt die minimale Temperatur
df[5] = df_opt[5] # übernimmt die Anpassung der Wochentage nach optimalem Frame
df[7] = df_opt[6] # übernimmt die Feiertage nach optimalem Frame

df = model.matrix(~ . - 1, data = df ) # Hot Encoding
train = as.data.frame(df[train_index, ])
test = as.data.frame(df[-train_index, ])

scaler = preProcess(train, method = c("center", "scale")) # Skalierung
train = predict(scaler, train)
test = predict(scaler, test)
# ---

# Model 13 - Konfiguration
set.seed(seed) # Replizierbarkeit

# Netzformel
f = as.formula(paste("gesamt", "~", paste((colnames(train[-1])), collapse = " + ")))

# 11 Neuronen gemäß (2/3)*(|Input|+|Output|)
model13 = neuralnet(f, data = train, hidden = 3, err.fct = "sse", lifesign = "full", act.fct = "logistic", 
                    linear.output = T)
model13_res = evalu(model13, T)
# ---

# Model 14 - Datenbearbeitung
df = comp_frame_mod[,-1] # Zurücksetzen auf unbearbeiteten Frame

df = df[-2] # entfernt die minimal Temperatur
df[5] = df_opt[5] # übernimmt die Anpassung der Wochentage nach optimalem Frame
df[7] = df_opt[6] # übernimmt die Feiertage nach optimalem Frame
df[4]
df = df[-4]

df = model.matrix(~ . - 1, data = df ) # Hot Encoding
train = as.data.frame(df[train_index, ])
test = as.data.frame(df[-train_index, ])

scaler = preProcess(train, method = c("center", "scale")) # Skalierung
train = predict(scaler, train)
test = predict(scaler, test)
# ---

# Model 14 - Konfiguration
set.seed(seed) # Replizierbarkeit

# Netzformel
f = as.formula(paste("gesamt", "~", paste((colnames(train[-1])), collapse = " + ")))

# 10 Neuronen max gemäß (2/3)*(|Input|+|Output|)
model14 = neuralnet(f, data = train, hidden = c(5), err.fct = "sse", lifesign = "full", act.fct = "logistic", 
                    linear.output = T)
model14_res = evalu(model14, T)
# ---

# Model 15 - Datenbearbeitung
df = comp_frame_mod[,-1] # zurücksetzen auf unbearbeiteten Frame

df = df[-2] # entfernt die minimal Temperatur
df[5] = df_opt[5] # übernimmt die Anpassung der Wochentage nach optimalem Frame
df[7] = df_opt[6] # übernimmt die Feiertage nach optimalem Frame
df[7] = df_opt[7] # übernimmt die events nach optimalem Frame
df = df[-4] # entfernt die Sonnenstunden

df = model.matrix(~ . - 1, data = df ) # Hot Encoding
train = as.data.frame(df[train_index, ])
test = as.data.frame(df[-train_index, ])

scaler = preProcess(train, method = c("center", "scale")) # Skalierung
train = predict(scaler, train)
test = predict(scaler, test)
# ---

# Model 15 - Konfiguration
set.seed(seed) # Replizierbarkeit

# Netzformel
f = as.formula(paste("gesamt", "~", paste((colnames(train[-1])), collapse = " + ")))

# ~8 Neuronen gemäß (2/3)*(|Input|+|Output|)
model15 = neuralnet(f, data = train, hidden = c(2), err.fct = "sse", lifesign = "full", act.fct = "logistic", 
                    linear.output = T)
model15_res = evalu(model15, T)
# ---

# Model16 - Datenbearbeitung
df = df_opt
df$events[df$events == "Muenchen_Pride_Weeks"] = "Keine_Großveranstaltung"

df = model.matrix(~ . - 1, data = df ) # Hot Encoding
train = as.data.frame(df[train_index, ])
test = as.data.frame(df[-train_index, ])

scaler = preProcess(train, method = c("center", "scale")) # Skalierung
train = predict(scaler, train)
test = predict(scaler, test)
# ---

# Model 16 - Konfiguration
set.seed(seed) # Replizierbarkeit

# Netzformel
f = as.formula(paste("gesamt", "~", paste((colnames(train[-1])), collapse = " + ")))

# ~6 Neuronen gemäß (2/3)*(|Input|+|Output|)
model16 = neuralnet(f, data = train, hidden = 4, err.fct = "sse", lifesign = "full", act.fct = "logistic", 
                    linear.output = T)
model16_res = evalu(model16, T) 
compr(model16_res, model9_res) # beste performance nach metrik
x11()
  plot(model16) # Abb. 15
  
plot_model(model16, T, "Abb. 16 | Veranschaulichung von R2 für model16", "Abb. 17 | Residuen nach Index für model16")

x11()
  lekprofile(model16, group_show = F, group_vals = c(0.6, 0.4)) # Abb. 18
# ---

# Model17 - Datenbearbeitung
df = df_opt
df$events = ifelse(df$events == "Keine_Großveranstaltung", 0, 1)


df = model.matrix(~ . - 1, data = df ) # Hot Encoding
train = as.data.frame(df[train_index, ])
test = as.data.frame(df[-train_index, ])

scaler = preProcess(train, method = c("center", "scale")) # Skalierung
train = predict(scaler, train)
test = predict(scaler, test)
# ---

# Model 17 - Konfiguration
set.seed(seed) # Replizierbarkeit

# Netzformel
f = as.formula(paste("gesamt", "~", paste((colnames(train[-1])), collapse = " + ")))

# ~4 Neuronen gemäß (2/3)*(|Input|+|Output|)
model17 = neuralnet(f, data = train, hidden = 4, err.fct = "sse", lifesign = "full", act.fct = "logistic", 
                    linear.output = T)
model17_res = evalu(model17, T)
# ---

# Model 18 - Datenbearbeitung
df = df_opt # Zurücksetzen auf optimalen Frame
df$events[df$events == "Christkindlmarkt"] = "Keine_Großveranstaltung"

df = model.matrix(~ . - 1, data = df ) # Hot Encoding
train = as.data.frame(df[train_index, ])
test = as.data.frame(df[-train_index, ])

scaler = preProcess(train, method = c("center", "scale")) # Skalierung
train = predict(scaler, train)
test = predict(scaler, test)
# ---

# Model 18 - Konfiguration
set.seed(seed) # Replizierbarkeit

# Netzformel
f = as.formula(paste("gesamt", "~", paste((colnames(train[-1])), collapse = " + ")))

# ~6 Neuronen gemäß (2/3)*(|Input|+|Output|)
model18 = neuralnet(f, data = train, hidden = 5, err.fct = "sse", lifesign = "full", act.fct = "logistic", 
                    linear.output = T)
model18_res = evalu(model18, T)
# ---

# Model 19 - Modellierung
df = df_opt # Zurücksetzen auf optimalen Frame
df$events[df$events == "Fruehlingsfest"] = "Keine_Großveranstaltung"

df = model.matrix(~ . - 1, data = df ) # Hot Encoding
train = as.data.frame(df[train_index, ])
test = as.data.frame(df[-train_index, ])

scaler = preProcess(train, method = c("center", "scale")) # Skalierung
train = predict(scaler, train)
test = predict(scaler, test)
# ---

# Model 19 - Konfiguration
set.seed(seed) # Replizierbarkeit

# Netzformel
f = as.formula(paste("gesamt", "~", paste((colnames(train[-1])), collapse = " + ")))

# ~6 Neuronen gemäß (2/3)*(|Input|+|Output|)
model19 = neuralnet(f, data = train, hidden = 4, err.fct = "sse", lifesign = "full", act.fct = "logistic", 
                    linear.output = T)
model19_res = evalu(model19, T)
# ---

# Das final gewählte Modell ist model16