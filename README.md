# Dinamica e demografia di impresa in Italia

Questo progetto nasce dalla mia **tesi di laurea triennale** in Statistica Matematica e Trattamento Informatico dei Dati.

L’obiettivo è analizzare l’evoluzione del tessuto imprenditoriale italiano tra il 2011 e il 2023, studiando le imprese attive a livello provinciale e individuando differenze territoriali, settoriali e demografiche.

## Obiettivi dell’analisi

L’analisi si concentra su:

* andamento delle imprese attive nelle province italiane;
* confronto tra il 2011, il 2020 e il 2023;
* studio delle imprese femminili, giovanili e straniere;
* approfondimento dei settori del commercio, delle costruzioni e del turismo;
* individuazione di gruppi di province con caratteristiche simili tramite analisi cluster.

Particolare attenzione è rivolta agli effetti della pandemia COVID-19 e alle differenze tra il periodo precedente e successivo al 2020.

## Dati utilizzati

I dati provengono dalla banca dati **StockView di InfoCamere**, che raccoglie informazioni sulle imprese iscritte al Registro delle Imprese.

L’analisi considera esclusivamente le **imprese attive**, cioè le imprese effettivamente operative nel periodo di riferimento.

Le osservazioni riguardano:

* 105 province italiane;
* il periodo 2011-2023;
* imprese totali, femminili, giovanili e straniere;
* i settori Ateco di commercio, costruzioni e turismo.

## Metodologia

L’analisi è stata svolta principalmente attraverso tecniche di clustering.

In particolare, è stato utilizzato il metodo gerarchico di Ward con distanza euclidea, suddividendo le province in cinque cluster per consentire confronti coerenti tra anni, tipologie di impresa e settori economici.

```r id="i6yerf"
Metodo di clustering: Ward
Distanza utilizzata: euclidea
Numero di cluster: 5
```

Le analisi cluster sono state confrontate con un metodo empirico basato su grafici di dispersione delle variazioni percentuali standardizzate.

Sono state analizzate le variazioni nei periodi:

```r id="zkgy5s"
2011-2023
2011-2020
2020-2023
```

Tutte le elaborazioni, i grafici e gli indicatori statistici sono stati realizzati in `RStudio`.

## Principali risultati

### Imprese attive totali

Tra il 2011 e il 2023, il numero complessivo di imprese attive in Italia diminuisce di circa:

```r id="urqrpc"
177.898 imprese
```

corrispondenti a una variazione pari a:

```r id="wrj4zv"
-3.37%
```

La struttura territoriale rimane tuttavia abbastanza stabile: le grandi province, in particolare Milano, Roma, Napoli e Torino, restano costantemente nel cluster con il maggior numero di imprese attive.

Milano rappresenta un caso distintivo, poiché risulta l’unica tra le province maggiori a mostrare un andamento chiaramente crescente nel periodo analizzato.

### Imprese femminili

Le imprese femminili mostrano una sostanziale stabilità nel periodo più recente.

Il confronto tra il 2014 e il 2023 evidenzia una lieve crescita:

```r id="4cqmgu"
+0.92%
```

Il 2014 è utilizzato come anno di riferimento per alcune analisi sulle variazioni, poiché in quell’anno è stata modificata la metodologia di calcolo delle imprese femminili.

### Imprese giovanili

Le imprese giovanili registrano il calo più marcato tra le diverse tipologie analizzate.

Tra il 2011 e il 2023 diminuiscono di:

```r id="r252hx"
180.073 imprese
```

pari a:

```r id="2yrtib"
-28.58%
```

La loro quota sul totale delle imprese attive passa da quasi il 12% nel 2011 all’8.83% nel 2023.

Questo andamento riflette anche la riduzione della popolazione giovane e il progressivo invecchiamento della popolazione italiana.

### Imprese straniere

Le imprese straniere rappresentano invece la componente più dinamica del tessuto imprenditoriale italiano.

Tra il 2011 e il 2023 aumentano di:

```r id="19umyi"
167.520 imprese
```

con una crescita vicina al:

```r id="v59upy"
+40%
```

La loro incidenza sul totale delle imprese attive passa dal 7.94% all’11.51%.

L’incremento è particolarmente evidente nelle grandi aree urbane e nelle province con una maggiore presenza di attività commerciali e di servizi.

## Analisi settoriale

L’analisi approfondisce anche tre comparti economici rilevanti:

* `commercio`;
* `costruzioni`;
* `turismo`.

I risultati mostrano una tendenza prevalentemente negativa per commercio e costruzioni, mentre il turismo evidenzia una crescita nel periodo complessivo, nonostante il forte impatto della pandemia nel breve periodo.

## Confronto tra clustering e metodo empirico

Il confronto tra il clustering di Ward e il metodo empirico evidenzia una corrispondenza variabile a seconda della tipologia di impresa e del periodo analizzato.

Le differenze sono dovute principalmente a:

* presenza di province con comportamenti anomali;
* diversa numerosità dei gruppi ottenuti;
* elevata concentrazione di osservazioni vicino ai confini dei quadranti;
* sensibilità del clustering rispetto a valori estremi.

Nonostante queste differenze, entrambi gli approcci consentono di individuare tendenze territoriali coerenti e di evidenziare province con dinamiche particolari.

## Conclusioni

La tesi evidenzia un tessuto imprenditoriale italiano complessivamente in riduzione, ma caratterizzato da dinamiche molto diverse tra categorie di imprese.

In sintesi:

* le imprese totali diminuiscono moderatamente;
* le imprese femminili rimangono sostanzialmente stabili;
* le imprese giovanili diminuiscono in modo significativo;
* le imprese straniere crescono in maniera rilevante;
* commercio e costruzioni mostrano prevalentemente una contrazione;
* il turismo presenta un andamento più favorevole;
* le grandi città mantengono una posizione dominante nella struttura produttiva nazionale.

L’analisi cluster ha consentito di sintetizzare le differenze tra province e di individuare gruppi territoriali con dinamiche imprenditoriali simili, offrendo una lettura quantitativa dell’evoluzione della demografia d’impresa italiana.

