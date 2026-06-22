#carico il file excel
library(readxl)
variazioni_totale <- read_excel("~/materiale demografia d'impresa/tesi/cap3/straniere/2011-2020-2023/R_2011-2020-2023 variazioni sul totale attive straniere.xlsx")

#metto le province come nomi delle righe
province = variazioni_totale[1]
variazioni_totale = variazioni_totale[,-1]
rownames(variazioni_totale) = province$Provincia



library(ggplot2)

# Crea il grafico a dispersione
ggplot(data = variazioni_totale, aes(x = `variazione sul totale 2011-2020`, y = `variazione sul totale 2020-2023`)) +
  geom_point() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "blue") +  # Aggiunge l'asse orizzontale (y) a zero
  geom_vline(xintercept = 0, linetype = "dashed", color = "blue") +  # Aggiunge l'asse verticale (x) a zero
  labs(x = "Variazione sul totale 2011-2020", y = "Variazione sul totale 2020-2023", title = "Scatterplot delle Variazioni sul Totale")



# Calcola le variabili standardizzate
variazioni_totale_st <- scale(variazioni_totale)
# Converti la matrice in un dataframe
variazioni_totale_st <- as.data.frame(variazioni_totale_st)



#2020-2023 e 2011-2023
# Definisci la funzione per determinare la posizione di ciascuna osservazione
posizione <- function(x, y) {
  if (x >= -0.5 && x <= 0.5 && y >= -0.5 && y <= 0.5) {
    return("Riquadro")
  } else if (x >= 0 && y >= 0) {
    return("Quadrante I")
  } else if (x < 0 && y >= 0) {
    return("Quadrante II")
  } else if (x < 0 && y < 0) {
    return("Quadrante III")
  } else {
    return("Quadrante IV")
  }
}

# Creiamo un vettore per memorizzare la posizione di ogni osservazione
posizioni <- apply(variazioni_totale_st[, c("variazione sul totale 2020-2023", "variazione sul totale 2011-2023")], 1, function(row) posizione(row["variazione sul totale 2020-2023"], row["variazione sul totale 2011-2023"]))

# Aggiungiamo la colonna posizione al dataframe
variazioni_totale_st$posizione <- posizioni

# Crea il grafico a dispersione
ggplot(data = variazioni_totale_st, aes(x = `variazione sul totale 2020-2023`, y = `variazione sul totale 2011-2023`, color = posizione)) +
  geom_point() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "blue") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "blue") +
  geom_polygon(data = data.frame(x = c(0.5, 0.5, -0.5, -0.5, 0.5), y = c(0.5, -0.5, -0.5, 0.5, 0.5)), aes(x = x, y = y), fill = "transparent", color = "black") +
  geom_text(aes(label = rownames(variazioni_totale_st)), vjust = -0.5, hjust = 0, size = 2) +
  labs(x = "Variazione sul totale 2020-2023 (standardizzato)", y = "Variazione sul totale 2011-2023 (standardizzato)", title = "Scatterplot delle Variazioni sul Totale - straniere (Standardizzato)") +
  scale_color_manual(values = c("Riquadro" = "green", "Quadrante I" = "blue", "Quadrante II" = "purple", "Quadrante III" = "red", "Quadrante IV" = "orange"))

# Creiamo un vettore per memorizzare la posizione di ogni osservazione
dentro_riquadro <- ifelse(variazioni_totale_st$`variazione sul totale 2020-2023` >= -0.5 & 
                            variazioni_totale_st$`variazione sul totale 2020-2023` <= 0.5 & 
                            variazioni_totale_st$`variazione sul totale 2011-2023` >= -0.5 & 
                            variazioni_totale_st$`variazione sul totale 2011-2023` <= 0.5, 
                          "Sì", "No")

# Creiamo il dataframe
risultati <- data.frame(Osservazione = rownames(variazioni_totale_st), 
                        Dentro_Riquadro = dentro_riquadro,
                        Posizione = variazioni_totale_st$posizione)

###################################################################################################

#2011-2020 e 2020-2023
# Definisci la funzione per determinare la posizione di ciascuna osservazione
posizione <- function(x, y) {
  if (x >= -0.5 && x <= 0.5 && y >= -0.5 && y <= 0.5) {
    return("Riquadro")
  } else if (x >= 0 && y >= 0) {
    return("Quadrante I")
  } else if (x < 0 && y >= 0) {
    return("Quadrante II")
  } else if (x < 0 && y < 0) {
    return("Quadrante III")
  } else {
    return("Quadrante IV")
  }
}

# Creiamo un vettore per memorizzare la posizione di ogni osservazione
posizioni <- apply(variazioni_totale_st[, c("variazione sul totale 2011-2020", "variazione sul totale 2020-2023")], 1, function(row) posizione(row["variazione sul totale 2011-2020"], row["variazione sul totale 2020-2023"]))

# Aggiungiamo la colonna posizione al dataframe
variazioni_totale_st$posizione <- posizioni

# Crea il grafico a dispersione
ggplot(data = variazioni_totale_st, aes(x = `variazione sul totale 2011-2020`, y = `variazione sul totale 2020-2023`, color = posizione)) +
  geom_point() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "blue") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "blue") +
  geom_polygon(data = data.frame(x = c(0.5, 0.5, -0.5, -0.5, 0.5), y = c(0.5, -0.5, -0.5, 0.5, 0.5)), aes(x = x, y = y), fill = "transparent", color = "black") +
  geom_text(aes(label = rownames(variazioni_totale_st)), vjust = -0.5, hjust = 0, size = 2) +
  labs(x = "Variazione sul totale 2011-2020 (standardizzato)", y = "Variazione sul totale 2020-2023 (standardizzato)", title = "Scatterplot delle Variazioni sul Totale - straniere (Standardizzato)") +
  scale_color_manual(values = c("Riquadro" = "green", "Quadrante I" = "blue", "Quadrante II" = "orange", "Quadrante III" = "red", "Quadrante IV" = "purple"))

# Creiamo un vettore per memorizzare la posizione di ogni osservazione
dentro_riquadro <- ifelse(variazioni_totale_st$`variazione sul totale 2011-2020` >= -0.5 & 
                            variazioni_totale_st$`variazione sul totale 2011-2020` <= 0.5 & 
                            variazioni_totale_st$`variazione sul totale 2020-2023` >= -0.5 & 
                            variazioni_totale_st$`variazione sul totale 2020-2023` <= 0.5, 
                          "Sì", "No")

# Creiamo il dataframe
risultati <- data.frame(Osservazione = rownames(variazioni_totale_st), 
                        Dentro_Riquadro = dentro_riquadro,
                        Posizione = variazioni_totale_st$posizione)
