#carico il file excel
library(readxl)
f_attive_2023 <- read_excel("~/materiale demografia d'impresa/tesi/cap3/femminile/R_attive_femminili_2023.xlsx")

#metto le province come nomi delle righe
province = f_attive_2023[1]
f_attive_2023 = f_attive_2023[,-1]
rownames(f_attive_2023) = province$Provincia

#CLUSTER ANALYSIS

#CLUSTER GERARCHICA

#standardizzazione variabili
f_attive_2023_st = scale(f_attive_2023)
#inerzia totale
inerzia_tot = (dim(f_attive_2023_st)[1]-1)*dim(f_attive_2023_st)[2]

#aggregazione gerarchica con distanza EUCLIDEA
d = dist(f_attive_2023_st,method="euclidean")
#matrice delle distanze delle variabili standardizzate
round(d,2)

#metodo di WARD
aggregazione = hclust(d,method="ward.D")
aggregazione
#dendogramma delle unità sperimentali
par(mar = c(5, 4, 4, 2) + 0.1) 
plot(aggregazione, main = "Imprese femminili attive 2023", cex.main = 2, xlab = "Province", ylab = "Distanza", cex = 0.6)
#numero calssi individuato
num_clus = 5
gruppi = cutree(aggregazione,k=num_clus)
gruppi
#visualizzazione gruppi su dendogramma
rect.hclust(aggregazione,k=num_clus,border="red")
#numerosità dei gruppi
table(gruppi)
#inerzia
dist_int_medie=c(1:num_clus); dist_int_max=c(1:num_clus); inerzie_int_med=c(1:num_clus)
for (i in 1:num_clus)
{a=rowSums(scale(f_attive_2023_st[gruppi==i,],scale=F)^2)
dist_int_medie[i]=mean(sqrt(a))
dist_int_max[i]=max(sqrt(a))
inerzie_int_med[i]=mean(a)}
compattezza= cbind(table(gruppi), dist_int_medie,dist_int_max,inerzie_int_med)
colnames(compattezza)[1]="n"
round(compattezza,2)
inerzia_int = sum(inerzie_int_med*table(gruppi))
percent_inerzia_fra = round((inerzia_tot-inerzia_int)/inerzia_tot*100,2)
percent_inerzia_fra

# Calcola le medie della variabile "Attive femminili 2023" per ciascun cluster
medie_per_cluster <- tapply(f_attive_2023$`Attive femminili 2023`, gruppi, mean)
mediane_per_cluster <- tapply(f_attive_2023$`Attive femminili 2023`, gruppi, median)

compattezza <- compattezza[,-4]
compattezza <- compattezza[,-3]
compattezza <- cbind(compattezza,media2023=medie_per_cluster)
compattezza <- cbind(compattezza,mediane2023=mediane_per_cluster)
print(round(compattezza,2))

#creazione del dataframe con risultati cluster
risultati_cluster_ventitre_ward <- data.frame(Provincia = rownames(f_attive_2023), Gruppo_Cluster = gruppi)

#Aggiunta nomi cluster su dendogramma
# Aggiunta dei nomi dei cluster sotto i riquadri rossi nell'ordine desiderato
mtext("Cluster 1",side = 1,line = 0,at=17, col = "blue", cex = 0.8)
mtext("Cluster 2",side = 1,line = 0,at=53, col = "blue", cex = 0.8)
mtext("Cluster 5",side = 1,line = 0,at=69.5, col = "blue", cex = 0.8)
mtext("Cluster 4",side = 1,line = 0,at=77, col = "blue", cex = 0.8)
mtext("Cluster 3",side = 1,line = 0,at=95, col = "blue", cex = 0.8)

#creazione dei boxplot per ogni variabile suddivisa per cluster
par(mfrow = c(1, 1))
for (i in 1:ncol(f_attive_2023)) {  
  formula <- reformulate("gruppi", response = colnames(f_attive_2023)[i])
  boxplot(formula, data = f_attive_2023, main = colnames(f_attive_2023)[i], xlab = "Cluster", ylab = colnames(f_attive_2023)[i], col = rainbow(num_clus), ylim = c(0,90000))
}
par(mfrow = c(1, 1))

