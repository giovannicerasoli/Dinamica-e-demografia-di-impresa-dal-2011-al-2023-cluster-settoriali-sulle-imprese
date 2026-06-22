#carico il file excel
library(readxl)
serie_giovanili <- read_excel("~/materiale demografia d'impresa/tesi/cap3/giovanile/serie attive giovanili 2011to2023.xlsx")

#metto le province come nomi delle righe
province = serie_giovanili[1]
serie_giovanili = serie_giovanili[,-1]
rownames(serie_giovanili) = province$Provincia

# Calcola il totale delle imprese attive per anno
totale_per_anno <- data.frame(Totale = colSums(serie_giovanili))
# Estrai gli anni dall'indice del dataframe
anni <- as.numeric(rownames(totale_per_anno))

#grafico a linee per visualizzare l'andamento
plot(anni, totale_per_anno$Totale, type = "l", xlab = "Anno", ylab = "Totale Imprese Attive Giovanili", cex.lab = 0.75, 
     main = "Imprese giovanili attive in Italia 2011-2023", xlim = c(2011, 2023), ylim=c(450000,650000), cex.axis = 0.75)
# Aggiungi un pallino in corrispondenza di ogni valore
points(anni, totale_per_anno$Totale, col = "red", pch = 19)
# Aggiungi un'etichetta con il valore vicino a ogni pallino, diminuendo la dimensione dei valori
text(anni, totale_per_anno$Totale, labels = totale_per_anno$Totale, pos = 1, offset = -1.5, col = "blue", cex = 0.55)
# Imposta gli anni come tick sull'asse x
axis(1, at = anni, cex.axis = 0.75)
# Imposta i tick sull'asse y con valori specifici
axis(2, at = seq(450000,650000, by = 25000), cex.axis = 0.75)



