#carico il file excel
library(readxl)
serie_straniere <- read_excel("~/materiale demografia d'impresa/tesi/cap3/straniere/serie attive straniere 2011to2023.xlsx")

#metto le province come nomi delle righe
province = serie_straniere[1]
serie_straniere = serie_straniere[,-1]
rownames(serie_straniere) = province$Provincia

# Calcola il totale delle imprese attive per anno
totale_per_anno <- data.frame(Totale = colSums(serie_straniere))
# Estrai gli anni dall'indice del dataframe
anni <- as.numeric(rownames(totale_per_anno))

#grafico a linee per visualizzare l'andamento
plot(anni, totale_per_anno$Totale, type = "l", xlab = "Anno", ylab = "Totale Imprese Attive", 
     main = "Imprese straniere attive in Italia 2011-2023", xlim = c(2011, 2023), ylim=c(800000,1200000))
# Aggiungi un pallino in corrispondenza di ogni valore
points(anni, totale_per_anno$Totale, col = "red", pch = 19)
# Aggiungi un'etichetta con il valore vicino a ogni pallino, diminuendo la dimensione dei valori
text(anni, totale_per_anno$Totale, labels = totale_per_anno$Totale, pos = 3, col = "blue", cex = 0.8)
# Imposta gli anni come tick sull'asse x
axis(1, at = anni)
# Imposta i tick sull'asse y con valori specifici
axis(2, at = seq(800000,1200000, by = 50000))