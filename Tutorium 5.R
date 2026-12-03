#Tutorium 5

#clutter removal
rm(list = ls())


#Aufgabe 1 und 2 sind nicht in dem Skript enthalten. Das liegt daran, dass sich die Fragestellung
#nicht zur Darstellung in R eignet. Ich hoffe also, ihr habt gut aufgepasst im Tut ^^


#Aufgabe 3
#Wir gehen jetzt normalverteilte Hechte angeln
#einmal kurz zur visualisierung
par(mfrow = c(1,1))

hist(rnorm(10000, 40, 10), breaks = 40)
abline(v = 50, col = 2, lwd = 2)

#Berechnung:
1 - pnorm(50, 40, 10)
#oder
pnorm(50, 40, 10, lower.tail = FALSE)

#Aufgabe 4
#Zufallszahlen durch die Gegend schmeißen

#a)
#Objekt mit random Werten
x1 <- rnorm(10, mean = 0, sd = 3)
par(mfrow = c(1,2))

#Hirstogramm und QQ-Plot erstellen
hist(x1, main = '')
qqnorm(x1, main = '')
qqline(x1, col = 2, lty = 2, lwd = 2)

#b)
#und jetzt das Ganze 7 Mal und vergleichen
par(mfcol = c(2,7), mar = c(1,1,1,1))
#hier müssen wir zum ersten Mal mar verwenden. um die Plots in die richtige Größe
#zu coercen

for ( i in 1:7) {
  x1 = rnorm(10, mean = 0, sd = 3)
  hist(x1, main = '')
  qqnorm(x1, main = '')
  qqline(x1, col = 2, lty = 2, lwd = 2)
}


#c)
for ( i in 1:7) {
  x1 = rnorm(100, mean = 0, sd = 3)
  hist(x1, main = '')
  qqnorm(x1, main = '')
  qqline(x1, col = 2, lty = 2, lwd = 2)
}


#Aufgabe 5
#Datenvergleich logarithmiert und nicht-logarithmiert

#a)
brains.df <- read.table("Data/BrainAllometry_Supplement_Data.csv", header = TRUE,
                        skip = 1, sep = ",")

par(mfrow = c(2,2), mar = c(4,4,1,1))

#b)
#histogramm und QQ-Plots
hist(brains.df$Mean_brain_mass_g, main = "")
qqnorm(brains.df$Mean_brain_mass_g, main='')
qqline(brains.df$Mean_brain_mass_g, col = 2, lty = 2, lwd = 2)

#c)
#und nochmal log-transformiert
hist(log10(brains.df$Mean_brain_mass_g), main = "")
qqnorm(log10(brains.df$Mean_brain_mass_g), main='')
qqline(log10(brains.df$Mean_brain_mass_g), col = 2, lty = 2, lwd = 2)

#d)
#Naja, nur so semi. Vor der log-transformation sind die Daten nicht normalverteilt
#sondern stark rechtschief
#nach der log-transformation sind die Daten etwas besser normalverteilt, aber immer
#noch nicht gut. Wir haben starke Abweichungen an den Enden des QQ-Plots, was
#vermutlich mit der Datenmenge zusammenhängt








