#Tutorium 6

install.packages("plotrix")
library(plotrix)

#clutter removal
rm(list = ls())


#Aufgabe 1
#Erhöhung Stichprobenzahl
#a: Kein Effekt
#b: Nimmt ab
#c: Kein Effect
#d: Nimmt zu


#Aufgabe 2
#Signifikanzniveau auf 0.01 ändern
#a: Nimmt ab
#b: Nimmt zu
#c: Kein Effect
#d: verringert sich


#Aufgabe 3
#Sie führen einen statistischen Test durch und finden einen p-Wert größer als 
#das Signifikanzniveau. Weshalb akzeptieren Sie nicht die Nullhypothese?

#Nein! Man kann eine Nullhypothese nicht annehmen, sondern nur ablehnen!
#Das ist abhängig von der Power des Test


#Aufgabe 4
#Nehmen Sie an daß die Nullhypothese korrekt ist. Wie würde sich eine Erhöhung 
#der Stichprobenanzahl darauf auswirken einen Typ 1 Fehler zu begehen?

#Lol, gar nicht. Ein fehler 1.Art ist ein falsch positiver Fehler. Wenn wir die
#H0 nicht ablehnen, dann haben wir uns schon auf negativ festgelegt, können also
#keinen Fehler 1.Art machen


#Aufgabe 5
#Nehmen Sie an daß die Nullhypothese falsch ist. Wie würde sich eine Erhöhung 
#der Stichprobenanzahl darauf auswirken einen Typ 1 Fehler zu begehen?

#Die Wahrscheinlichkeit nimmt ab! Mit mehr Stichproben steigt die Power des Tests
#wodurch die Chance die Nullhypothese fälschlicherweise nicht abzulehnen sinkt


#Aufgabe 6
#Wassertemperatur und Schwimmgeschwindigkeit

#a)
Flöhe <- c(1.18, 0.74, 1.07, 1.24, 1.02, 0.91, 1.55, 1.4, 1.7, 
       1.02, 0.71, 0.96, 1.24, 0.92, 1.02, 1.36, 1.28, 0.99)
hist(Flöhe, main = 'Geschwindigkeitsverhältnis: 20°C / 10°C', xlab = "Geschwindigkeit")

#b)
#Hypothese: Die Wassertemperatur beeinflusst die Geschwindigkeit der Wasserflöhe
#H0: Verhältnis der Geschwindigkeit = 1
#H1: Verhältnis der Gecshwindigkeit =/ 1

t.test(Flöhe, mu = 1)

#c)
#Das 95% Konfidenzintervall kann man der Tabelle entnehmen
t.test(Flöhe, mu = 1)

#alternativ auch
str(t.test(Flöhe, mu = 1))
t.test(Flöhe, mu = 1)$conf.int

#d)
se.flöhe <- sd(Flöhe)/sqrt(18)
tcrit <- qt(0.025, df = 17)
#wir berechnen unseren Standartfehler und t critical Wert


plot(Flöhe  ~ jitter(rep(1, 18)), col = "dodgerblue", pch = 19, xlim = c(0.95, 1.05),
     las = 1, xlab = "", xaxt = "n")
plotCI(1, mean(Flöhe), abs(tcrit * se.flöhe), add = T, pch = 19, lwd = 2)
abline(h = 1, lty = 2)
#und dann plotten wir


#e)
power.t.test(n = length(Flöhe), delta = 1 - mean(Flöhe), sd = sd(Flöhe), 
             sig.level = 0.05, type = "one.sample")

#f)
power.t.test(power = 0.8, delta = 1 - mean(Flöhe), sd = sd(Flöhe), 
             sig.level = 0.05, type = "one.sample")

#der command "power.t.test" kann so verwendet werden, dass ein fehlender Wert
#mit den anderen berechnet werden kann


#Aufgabe 7

#a)
#leider können wir die t.test Funktion nicht verwenden, da diese reelle Ergebnisse
#braucht, also müssen wir es manuell berechnen
diff <- 1   #unsere Abweichung vom Normalwert
sd <- 15
n <- 1000

se <- sd/sqrt(n)
t <- diff/se

p <- 2 * (1 - pt(t, n))
p

#b)
cohen.d <- diff/sd

#c)
#dafür ändern wir einfach n
n2 <- 25
se2 <- sd/sqrt(n2)

t2 <- diff/se2

p2 <- 2 * (1 - pt(t2, n2))

#d)
#und hier können wir wieder die power.t.test
power.t.test( sd=15, sig.level = 0.05, power = 0.9, delta= 1, alternative='two.sided',
              type='one.sample')










