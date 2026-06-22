#carico il file excel
library(readxl)
variazioni <- read_excel("~/materiale demografia d'impresa/tesi/cap2/totale/R_2011-2020-2023 variazioni percentuali attive totali.xlsx")

#metto le province come nomi delle righe
province = variazioni[1]
variazioni = variazioni[,-1]
rownames(variazioni) = province$Provincia

#CLUSTER ANALYSIS

#CLUSTER GERARCHICA

#standardizzazione variabili
variazioni_st = scale(variazioni)
#inerzia totale
inerzia_tot = (dim(variazioni_st)[1]-1)*dim(variazioni_st)[2]

#aggregazione gerarchica con distanza EUCLIDEA
d = dist(variazioni_st,method="euclidean")
#matrice delle distanze delle variabili standardizzate
round(d,2)

#metodo di WARD
aggregazione = hclust(d,method="ward.D")
aggregazione
#dendogramma delle unità sperimentali
par(mar = c(5, 4, 4, 2) + 0.1) 
plot(aggregazione, main = "Variazioni % imprese totali 2011-2020-2023", cex.main = 2, xlab = "Province", ylab = "Distanza", cex = 0.6)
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
{a=rowSums(scale(variazioni_st[gruppi==i,],scale=F)^2)
dist_int_medie[i]=mean(sqrt(a))
dist_int_max[i]=max(sqrt(a))
inerzie_int_med[i]=mean(a)}
compattezza= cbind(table(gruppi), dist_int_medie,dist_int_max,inerzie_int_med)
colnames(compattezza)[1]="n"
round(compattezza,2)
inerzia_int = sum(inerzie_int_med*table(gruppi))
percent_inerzia_fra = round((inerzia_tot-inerzia_int)/inerzia_tot*100,2)
percent_inerzia_fra

#creazione del dataframe con risultati cluster
risultati_cluster_ward <- data.frame(Provincia = rownames(variazioni), Gruppo_Cluster = gruppi)

#Aggiunta nomi cluster su dendogramma
# Definisci l'ordine desiderato dei cluster
ordine_cluster <- c(2, 3, 5, 1, 4)  # Modifica questo vettore secondo il tuo ordine desiderato
# Definisci le distanze desiderate tra i nomi dei cluster
distanze <- c(10, 20, 30, 30, 10)  # Modifica queste distanze secondo le tue preferenze
# Crea un vettore con i nomi dei cluster nell'ordine desiderato
nomi_cluster_ordine <- paste("Cluster", ordine_cluster)
# Aggiunta dei nomi dei cluster sotto i riquadri rossi nell'ordine desiderato
for (i in 1:num_clus) {
  rect_coords <- rect.hclust(aggregazione, k=num_clus)[[ordine_cluster[i]]]
  x_coord <- mean(rect_coords[1:2])
  y_coord <- -1  # Sposta i nomi in basso sull'asse y
# Calcola l'offset orizzontale in base alle distanze desiderate
  if (i > 1) {
    offset <- sum(distanze[1:(i-1)])
  } else {
    offset <- 0
  }
  mtext(nomi_cluster_ordine[i], side = 1, line = 0, at = x_coord + offset, col = "blue", cex = 0.8)
}

#creazione dei boxplot per ogni variabile suddivisa per cluster
colori <- c("red", "orange", "green", "blue", "purple")
par(mfrow = c(1, 1))
par(mfrow = c(2, 2))
for (i in 1:ncol(variazioni)) {  
  formula <- reformulate("gruppi", response = colnames(variazioni)[i])
  boxplot(formula, data = variazioni, main = colnames(variazioni)[i], xlab = "Cluster", ylab = colnames(variazioni)[i], col = colori)
}
title("Aggregazione gerarchica variazioni % imprese totali 2011-2020-2023", line = -1, outer = TRUE)
par(mfrow = c(1, 1))

###################################################################################################

#CLUSTER GERARCHICA con variabili riferite agli anni 2011-2023 e 2020-2023
variazioni_a <- variazioni[, c("variazione % 2011-2023", "variazione % 2020-2023")]
rownames(variazioni_a) = province$Provincia

#standardizzazione variabili
variazioni_a_st = scale(variazioni_a)
#inerzia totale
inerzia_tot = (dim(variazioni_a_st)[1]-1)*dim(variazioni_a_st)[2]

#aggregazione gerarchica con distanza EUCLIDEA
d = dist(variazioni_a_st,method="euclidean")
#matrice delle distanze delle variabili standardizzate
round(d,2)

#metodo di WARD
aggregazione = hclust(d,method="ward.D")
aggregazione
#dendogramma delle unità sperimentali
par(mar = c(5, 4, 4, 2) + 0.1) 
plot(aggregazione, main = "Imprese totali attive: variazioni % 2011-2023 e 2020-2023", cex.main = 2, xlab = "Province", ylab = "Distanza", cex = 0.6)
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
{a=rowSums(scale(variazioni_a_st[gruppi==i,],scale=F)^2)
dist_int_medie[i]=mean(sqrt(a))
dist_int_max[i]=max(sqrt(a))
inerzie_int_med[i]=mean(a)}
compattezza= cbind(table(gruppi), dist_int_medie,dist_int_max,inerzie_int_med)
colnames(compattezza)[1]="n"
round(compattezza,2)
inerzia_int = sum(inerzie_int_med*table(gruppi))
percent_inerzia_fra = round((inerzia_tot-inerzia_int)/inerzia_tot*100,2)
percent_inerzia_fra

# Calcola le medie della variabile "Attive totali 2011" per ciascun cluster
medie_11_23 <- tapply(variazioni_a$`variazione % 2011-2023`, gruppi, mean)
medie_20_23 <- tapply(variazioni_a$`variazione % 2020-2023`, gruppi, mean)

compattezza <- compattezza[,-4]
compattezza <- compattezza[,-3]
compattezza <- cbind(compattezza,media11_23=medie_11_23)
compattezza <- cbind(compattezza,media20_23=medie_20_23)
print(round(compattezza,2))

#creazione del dataframe con risultati cluster
risultati_cluster_ward <- data.frame(Provincia = rownames(variazioni_a), Gruppo_Cluster = gruppi)

#Aggiunta nomi cluster su dendogramma
# Definisci l'ordine desiderato dei cluster
ordine_cluster <- c(2, 3, 5, 4, 1)  # Modifica questo vettore secondo il tuo ordine desiderato
# Definisci le distanze desiderate tra i nomi dei cluster
distanze <- c(10, 30, 10, 30, 10)  # Modifica queste distanze secondo le tue preferenze
# Crea un vettore con i nomi dei cluster nell'ordine desiderato
nomi_cluster_ordine <- paste("Cluster", ordine_cluster)
# Aggiunta dei nomi dei cluster sotto i riquadri rossi nell'ordine desiderato
for (i in 1:num_clus) {
  rect_coords <- rect.hclust(aggregazione, k=num_clus)[[ordine_cluster[i]]]
  x_coord <- mean(rect_coords[1:2])
  y_coord <- -1  # Sposta i nomi in basso sull'asse y
  # Calcola l'offset orizzontale in base alle distanze desiderate
  if (i > 1) {
    offset <- sum(distanze[1:(i-1)])
  } else {
    offset <- 0
  }
  mtext(nomi_cluster_ordine[i], side = 1, line = 0, at = x_coord + offset, col = "blue", cex = 0.8)
}

#creazione dei boxplot per ogni variabile suddivisa per cluster
par(mfrow = c(1, 1))
par(mfrow = c(1, 2))
for (i in 1:ncol(variazioni_a)) {  
  formula <- reformulate("gruppi", response = colnames(variazioni_a)[i])
  boxplot(formula, data = variazioni_a, main = colnames(variazioni_a)[i], xlab = "Cluster", ylab = colnames(variazioni_a)[i], col = colori, ylim = c(-20, 15))
}
par(mfrow = c(1, 1))

###################################################################################################

#CLUSTER GERARCHICA con variabili riferite agli anni 2011-2020 e 2020-2023
variazioni_b <- variazioni[, c("variazione % 2011-2020", "variazione % 2020-2023")]
rownames(variazioni_b) = province$Provincia

#standardizzazione variabili
variazioni_b_st = scale(variazioni_b)
#inerzia totale
inerzia_tot = (dim(variazioni_b_st)[1]-1)*dim(variazioni_b_st)[2]

#aggregazione gerarchica con distanza EUCLIDEA
d = dist(variazioni_b_st,method="euclidean")
#matrice delle distanze delle variabili standardizzate
round(d,2)

#metodo di WARD
aggregazione = hclust(d,method="ward.D")
aggregazione
#dendogramma delle unità sperimentali
par(mar = c(5, 4, 4, 2) + 0.1) 
plot(aggregazione, main = "Variazioni % imprese totali 2011-2020 e 2020-2023", cex.main = 2, xlab = "Province", ylab = "Distanza", cex = 0.6)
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
{a=rowSums(scale(variazioni_b_st[gruppi==i,],scale=F)^2)
dist_int_medie[i]=mean(sqrt(a))
dist_int_max[i]=max(sqrt(a))
inerzie_int_med[i]=mean(a)}
compattezza= cbind(table(gruppi), dist_int_medie,dist_int_max,inerzie_int_med)
colnames(compattezza)[1]="n"
round(compattezza,2)
inerzia_int = sum(inerzie_int_med*table(gruppi))
percent_inerzia_fra = round((inerzia_tot-inerzia_int)/inerzia_tot*100,2)
percent_inerzia_fra

# Calcola le medie della variabile "Attive totali 2011" per ciascun cluster
medie_11_20 <- tapply(variazioni_b$`variazione % 2011-2020`, gruppi, mean)
medie_20_23 <- tapply(variazioni_b$`variazione % 2020-2023`, gruppi, mean)

compattezza <- compattezza[,-4]
compattezza <- compattezza[,-3]
compattezza <- cbind(compattezza,media11_20=medie_11_20)
compattezza <- cbind(compattezza,media20_23=medie_20_23)
print(round(compattezza,2))


#creazione del dataframe con risultati cluster
risultati_cluster_ward <- data.frame(Provincia = rownames(variazioni_b), Gruppo_Cluster = gruppi)

#Aggiunta nomi cluster su dendogramma
# Definisci l'ordine desiderato dei cluster
ordine_cluster <- c(2, 1, 5, 4, 3)  # Modifica questo vettore secondo il tuo ordine desiderato
# Definisci le distanze desiderate tra i nomi dei cluster
distanze <- c(20, 20, 3, 20, 10)  # Modifica queste distanze secondo le tue preferenze
# Crea un vettore con i nomi dei cluster nell'ordine desiderato
nomi_cluster_ordine <- paste("Cluster", ordine_cluster)
# Aggiunta dei nomi dei cluster sotto i riquadri rossi nell'ordine desiderato
for (i in 1:num_clus) {
  rect_coords <- rect.hclust(aggregazione, k=num_clus)[[ordine_cluster[i]]]
  x_coord <- mean(rect_coords[1:2])
  y_coord <- -1  # Sposta i nomi in basso sull'asse y
  # Calcola l'offset orizzontale in base alle distanze desiderate
  if (i > 1) {
    offset <- sum(distanze[1:(i-1)])
  } else {
    offset <- 0
  }
  mtext(nomi_cluster_ordine[i], side = 1, line = 0, at = x_coord + offset, col = "blue", cex = 0.8)
}

#creazione dei boxplot per ogni variabile suddivisa per cluster
par(mfrow = c(1, 1))
par(mfrow = c(1, 2))
for (i in 1:ncol(variazioni_b)) {  
  formula <- reformulate("gruppi", response = colnames(variazioni_b)[i])
  boxplot(formula, data = variazioni_b, main = colnames(variazioni_b)[i], xlab = "Cluster", ylab = colnames(variazioni_b)[i], col = colori, ylim = c(-15, 15))
}
par(mfrow = c(1, 1))

###################################################################################################

#CLUSTER NON GERARCHICA
num_clus = 5
agg_kmeans = kmeans(variazioni_st,center=num_clus)
agg_kmeans
print(table(agg_kmeans$cluster))

#creazione del dataframe con risultati cluster
risultati_cluster_kmeans <- data.frame(Provincia = rownames(variazioni), Gruppo_Cluster = agg_kmeans$cluster)

#CLUSTER NON GERARCHICA - Boxplot per ogni variabile suddivisa per cluster
par(mfrow = c(1, 1))
par(mfrow = c(2, 2)) 
for (i in 1:ncol(variazioni)) {  
  formula <- reformulate("agg_kmeans$cluster", response = colnames(variazioni)[i])
  boxplot(formula, data = variazioni, main = colnames(variazioni)[i], xlab = "Cluster", ylab = colnames(variazioni)[i], col = rainbow(num_clus))
}
title("Aggregazione non gerarchica variazioni % imprese totali 2011-2020-2023", line = -1, outer = TRUE)
par(mfrow = c(1, 1))

