#carico il file excel
library(readxl)
serie_femminili <- read_excel("~/materiale demografia d'impresa/tesi/cap3/femminile/serie attive femminili 2011to2023.xlsx")

#metto le province come nomi delle righe
province = serie_femminili[1]
serie_femminili = serie_femminili[,-1]
rownames(serie_femminili) = province$Provincia

# Calcola il totale delle imprese attive per anno
totale_per_anno <- data.frame(Totale = colSums(serie_femminili))
# Estrai gli anni dall'indice del dataframe
anni <- as.numeric(rownames(totale_per_anno))

#grafico a linee per visualizzare l'andamento
plot(anni, totale_per_anno$Totale, type = "l", xlab = "Anno", ylab = "Totale Imprese Attive Femminili", cex.lab = 0.75,
     main = "Imprese femminili attive in Italia 2011-2023", xlim = c(2011, 2023), ylim=c(1100000,1300000), cex.axis = 0.75)
# Aggiungi un pallino in corrispondenza di ogni valore
points(anni, totale_per_anno$Totale, col = "red", pch = 19)
# Aggiungi un'etichetta con il valore vicino a ogni pallino, diminuendo la dimensione dei valori
text(anni, totale_per_anno$Totale, labels = totale_per_anno$Totale, pos = 1, offset = -1.5, col = "blue", cex = 0.5)
# Imposta gli anni come tick sull'asse x
axis(1, at = anni, cex.axis = 0.75)
# Imposta i tick sull'asse y con valori specifici
axis(2, at = seq(1100000,1300000, by = 25000), cex.axis = 0.75)

