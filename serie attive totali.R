#carico il file excel
library(readxl)
serie_totali <- read_excel("~/materiale demografia d'impresa/tesi/cap1/totale/serie attive totali 2011to2023.xlsx")

#metto le province come nomi delle righe
province = serie_totali[1]
serie_totali = serie_totali[,-1]
rownames(serie_totali) = province$Provincia

# Calcola il totale delle imprese attive per anno
totale_per_anno <- data.frame(Totale = colSums(serie_totali))
# Estrai gli anni dall'indice del dataframe
anni <- as.numeric(rownames(totale_per_anno))

#grafico a linee per visualizzare l'andamento
plot(anni, totale_per_anno$Totale, type = "l", xlab = "Anno", ylab = "Totale Imprese Attive", cex.lab = 0.75, 
     main = "Imprese totali attive in Italia 2011-2023", xlim = c(2011, 2023), ylim=c(5090000,5300000), cex.axis = 0.75)
# Aggiungi un pallino in corrispondenza di ogni valore
points(anni, totale_per_anno$Totale, col = "red", pch = 19)
# Aggiungi un'etichetta con il valore vicino a ogni pallino, diminuendo la dimensione dei valori
# Imposta un offset verticale per evitare sovrapposizioni con le linee del grafico
text(anni, totale_per_anno$Totale, labels = totale_per_anno$Totale, pos = 1, offset = -1.5, col = "blue", cex = 0.5)
# Imposta gli anni come tick sull'asse x
axis(1, at = anni,  cex.axis = 0.75)
# Imposta i tick sull'asse y con valori specifici
axis(2, at = seq(5100000, 5300000, by = 25000), cex.axis = 0.75)


#plot per 5 province selezionate dai cluster
# Seleziona solo le righe corrispondenti alle province desiderate
province_selezionate <- serie_totali[c("MILANO", "FIRENZE", "MODENA", "ALESSANDRIA", "FERMO"), ]
# Imposta i nomi delle righe con i nomi delle province desiderate
rownames(province_selezionate) <- c("MILANO", "FIRENZE", "MODENA", "ALESSANDRIA", "FERMO")
# Trasponi la matrice per avere gli anni come variabili
province_selezionate <- t(province_selezionate)
# Crea il plot
matplot(anni, province_selezionate, type = "l", lty = 1, lwd = 2,
        xlab = "Anno", ylab = "Numero di imprese attive",
        main = "Andamento imprese attive per cluster", cex.main = 2,
        col = rainbow(ncol(province_selezionate)), xaxt = "n", xlim = c(2011, 2023), ylim=c(0,350000))  # Disabilita l'asse x
# Imposta gli anni come tick sull'asse x
axis(1, at = anni, labels = anni)
# Imposta i tick sull'asse y con valori specifici
axis(2, at = seq(0, 350000, by = 50000))
# Scrivi manualmente le etichette della legenda
legend_labels <- c("MILANO (cluster 5)", "FIRENZE (cluster 3)", "MODENA (cluster 4)", "ALESSANDRIA (cluster 1)", "FERMO (cluster 2)")
# Aggiungi una legenda personalizzata senza riquadro
legend("topleft", legend = legend_labels, col = rainbow(ncol(province_selezionate)), 
       lty = 1, lwd = 0.5, text.width = 3, cex = 0.65, bty = "n")
# Aggiungi punti per ogni valore
for (i in 1:ncol(province_selezionate)) {
  points(anni, province_selezionate[,i], col = rainbow(ncol(province_selezionate))[i], pch = 19)
}

