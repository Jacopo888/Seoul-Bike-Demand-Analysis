library(car)
library(rgl)
library(MASS)
library(leaps)
library(GGally)
library(ellipse)
library(faraway)
library(readr)


# Definiamo i nomi delle colonne
nomi_colonne <- c("date", "count", "hour", "temp", "humidity",
                  "wind", "visibility", "dew_point", "solar",
                  "rainfall", "snowfall", "season", "holiday", "functioning")

# Leggiamo il file saltando la prima riga problematica
bike <- read.csv("data/SeoulBikeData.csv", 
                 header = FALSE, 
                 skip = 1, 
                 col.names = nomi_colonne, 
                 fileEncoding = "latin1")


# --- Conversione variabili categoriche in factor ---
# Le variabili categoriche vanno convertite in factor prima di usarle in lm().
# R creerà automaticamente le dummy (K-1 colonne) per ogni variabile categorica.
bike$season      <- factor(bike$season)
bike$holiday     <- factor(bike$holiday)
bike$functioning <- factor(bike$functioning)

cat("Livelli season:\n")
print(levels(bike$season))
cat("Livelli holiday:\n")
print(levels(bike$holiday))
cat("Livelli functioning:\n")
print(levels(bike$functioning))

# --- Rimozione osservazioni non operative ---
# Nei giorni non operativi (functioning == "No") il conteggio è forzato a 0
# per ragioni amministrative, indipendentemente dalle condizioni meteo.
# Includerli distorcerebbe il modello: li rimuoviamo.
# Dopo il filtraggio, functioning diventa costante e viene esclusa dal modello.
bike <- bike[bike$functioning == "Yes", ]
cat("Osservazioni dopo il filtraggio:", nrow(bike), "\n")

# --- Rimozione di dew_point (multicollinearità) ---
# La temperatura di rugiada è derivata algebricamente da temperatura e umidità
# (correlazione con temp = 0.91). Includerla causerebbe grave multicollinearità,
# gonfiando gli errori standard e rendendo i coefficienti instabili.
# La rimuoviamo e lasciamo che temp e humidity ne catturino l'informazione.
bike$dew_point <- NULL

# --- Feature Engineering (pre-aggregazione) ---
# Variabili calcolate sull'orario originale, prima di aggregare.
# Queste sono costanti all'interno di ogni blocco di 4 ore e vengono
# ereditate direttamente dall'aggregazione.

# 1. Estrazione del mese dalla data (formato DD/MM/YYYY).
#    Il mese cattura la stagionalità annuale in modo più granulare rispetto
#    alla variabile season, che raggruppa tre mesi insieme.
bike$month <- as.integer(substr(bike$date, 4, 5))

# 2. Indicatore weekend (sabato/domenica).
#    A Seoul il comportamento dei ciclisti nel weekend è radicalmente diverso
#    dai giorni feriali: meno pendolarismo, più leisure. Questo effetto non è
#    catturato da season né da holiday (che copre i festivi coreani, non i weekend).
#    Usiamo %u (1=lunedì ... 6=sabato, 7=domenica) per evitare dipendenze
#    dalla locale di sistema, che su macchine non-coreane restituirebbe
#    i nomi dei giorni in una lingua diversa dal coreano.
bike$is_weekend <- as.integer(
  format(as.Date(bike$date, "%d/%m/%Y"), "%u") %in% c("6", "7")
)

# 3. Dummy esplicite per le stagioni.
#    R crea internamente le dummy quando season è un factor, ma non è possibile
#    referenziarle direttamente nel dataframe (es. bike$seasonSpring non esiste).
#    Crearle esplicitamente permette di usarle in formule personalizzate,
#    testare ipotesi su singoli livelli e costruire interazioni specifiche.
#    La stagione di riferimento (baseline) è Autumn, omessa per evitare
#    la trappola della multicollinearità perfetta (dummy variable trap).
bike$seasonSpring <- as.integer(bike$season == "Spring")
bike$seasonSummer <- as.integer(bike$season == "Summer")
bike$seasonWinter <- as.integer(bike$season == "Winter")

# 4. Blocco orario (0, 4, 8, 12, 16, 20).
#    Aggreghiamo i dati in finestre di 4 ore per due motivi:
#    a) ridurre l'autocorrelazione temporale a breve termine (l'ora t dipende da t-1);
#    b) la somma di più osservazioni indipendenti tende alla gaussiana
#       per il Teorema del Limite Centrale, avvicinandoci all'ipotesi di normalità.
bike$hour_block <- floor(bike$hour / 4) * 4

# --- Aggregazione a blocchi di 4 ore ---
bike$group_key <- paste(bike$date, bike$hour_block)

df <- Reduce(function(a, b) merge(a, b, by = "group_key"), list(
  aggregate(count      ~ group_key, data = bike, FUN = sum),
  aggregate(temp       ~ group_key, data = bike, FUN = mean),
  aggregate(humidity   ~ group_key, data = bike, FUN = mean),
  aggregate(wind       ~ group_key, data = bike, FUN = mean),
  aggregate(visibility ~ group_key, data = bike, FUN = mean),
  aggregate(solar      ~ group_key, data = bike, FUN = mean),
  aggregate(rainfall   ~ group_key, data = bike, FUN = sum),
  aggregate(snowfall   ~ group_key, data = bike, FUN = sum),
  aggregate(cbind(month, hour_block, is_weekend,
                  seasonSpring, seasonSummer, seasonWinter)
            ~ group_key, data = bike, FUN = function(x) x[1]),
  aggregate(season  ~ group_key, data = bike, FUN = function(x) as.character(x[1])),
  aggregate(holiday ~ group_key, data = bike, FUN = function(x) as.character(x[1]))
))

# Riconvertiamo le variabili categoriche in factor dopo l'aggregazione
df$season  <- factor(df$season)
df$holiday <- factor(df$holiday)

cat("Dimensioni dopo aggregazione a 4 ore:", dim(df), "\n")
# ~1460 blocchi (365 giorni x 6 blocchi/giorno)

# --- Feature Engineering (post-aggregazione) ---
# Variabili calcolate sul dataframe aggregato.

# 5. Encoding ciclico del blocco orario (periodo = 24 ore).
#    Il blocco orario è una variabile periodica: il blocco 20-24 è vicino a 0-4.
#    Seno e coseno insieme identificano ogni blocco univocamente sul cerchio unitario.
df$hour_sin <- sin(2 * pi * df$hour_block / 24)
df$hour_cos <- cos(2 * pi * df$hour_block / 24)

# 6. Encoding ciclico del mese (periodo = 12 mesi).
#    Dicembre è vicino a gennaio nel ciclo annuale: seno e coseno risolvono il problema.
df$month_sin <- sin(2 * pi * df$month / 12)
df$month_cos <- cos(2 * pi * df$month / 12)

# 7. Temperatura al quadrato (calcolata sulla media del blocco).
#    La relazione tra temperatura e noleggi non è lineare: poche bici sia
#    con freddo intenso sia con caldo eccessivo, picco nelle temperature miti.
df$temp_sq <- df$temp^2

# 8. Logaritmo della variabile risposta.
#    Anche dopo l'aggregazione la distribuzione di count rimane asimmetrica.
#    Il log stabilizza la varianza e avvicina i residui alla normalità.
#    Non serve +1 perché la somma su 4 ore è sempre > 0 nei giorni operativi.
df$log_count <- log(df$count)

# Confronto visivo tra risposta originale e trasformata
par(mfrow = c(1, 2))
hist(df$count,     breaks = 40, col = "lightblue", main = "count (originale)",  xlab = "Noleggi/4h")
hist(df$log_count, breaks = 40, col = "lightblue", main = "log(count)",          xlab = "log(Noleggi/4h)")
par(mfrow = c(1, 1))

cat("Feature engineering completato. Nuove colonne aggiunte:\n")
cat("  month, hour_block, hour_sin, hour_cos, month_sin, month_cos,\n")
cat("  temp_sq, is_weekend, seasonSpring/Summer/Winter, log_count\n")


##### PROFILO ORARIO PER STAGIONE (Analisi Esplorativa) ######################
# Mostra visivamente perché le interazioni temp:season e hour_sin/cos:temp
# sono necessarie: ogni stagione ha un profilo orario completamente diverso.

library(RColorBrewer)
colori_stagioni <- brewer.pal(4, "Set2")

# Calcolo della media dei noleggi per ogni combinazione (blocco orario, stagione)
profilo <- tapply(df$count, list(df$hour_block, df$season), mean)

# Ordine stagioni per leggibilità
ordine_stagioni <- c("Spring", "Summer", "Autumn", "Winter")
profilo <- profilo[, ordine_stagioni]

# Grafico a linee con un colore per stagione
matplot(rownames(profilo), profilo,
        type = "b", pch = 19, lwd = 2,
        col = colori_stagioni,
        xlab = "Blocco Orario (ora di inizio)",
        ylab = "Media Noleggi per Blocco",
        main = "Profilo Orario dei Noleggi per Stagione",
        xaxt = "n")

axis(1, at = as.numeric(rownames(profilo)),
     labels = paste0(rownames(profilo), ":00"))

legend("topleft",
       legend = ordine_stagioni,
       col    = colori_stagioni,
       lwd    = 2, pch = 19, bty = "n")

abline(v = 8,  lty = 2, col = "gray60")   # linea ore 8  (picco mattina)
abline(v = 16, lty = 2, col = "gray60")   # linea ore 16 (picco pomeriggio)

# Modello di regressione lineare multipla su log(count+1).
# Rispetto al modello base aggiungiamo:
#   - log_count come risposta (distribuzione più simmetrica, varianza più stabile)
#   - is_weekend per distinguere pendolarismo (feriali) da leisure (weekend)
#   - temp:hour_sin e temp:hour_cos: l'effetto della temperatura cambia con l'ora
#     (una mattina fredda scoraggia il pendolare, un pomeriggio caldo lo incoraggia)
#   - humidity:temp: l'afa (caldo + alta umidità) scoraggia più del caldo secco
#   - wind:rainfall: la combinazione pioggia e vento è molto più deterrente
#     di ciascuno dei due fattori da solo
g = lm( log_count ~ temp + temp_sq + humidity + wind + visibility +
          solar + rainfall + snowfall +
          hour_sin + hour_cos + month_sin + month_cos +
          season + holiday + is_weekend +
          temp:season +
          temp:hour_sin + temp:hour_cos +
          humidity:temp +
          wind:rainfall,
        data = df )

summary( g )

gs = summary( g )

names(g)
g$coefficients

X = model.matrix(g)
y_hat_man = X %*% g$coefficients

g$rank


##### 1. Test di Significatività Manuali (F-test e t-test) ####################

### __1.c__ Calcolo manuale del Test F complessivo
# Il test F verifica se esiste almeno un regressore significativo nel modello.
# H0: beta_1 = beta_2 = ... = beta_k = 0  vs  H1: almeno un beta_i != 0

SS_tot = sum( ( df$log_count - mean( df$log_count ) )^2 ) # Somma dei quadrati totale (variabilità totale)
SS_res = sum( g$residuals^2 )                             # Somma dei quadrati dei residui (variabilità non spiegata)

p = g$rank                                                # Rango del modello (numero di parametri stimati, inclusa Intercept)
n = dim(df)[1]                                            # Numero totale di osservazioni dopo l'aggregazione (n = 2117)

# Calcolo della statistica F secondo la formula teorica
f_test = ( ( SS_tot - SS_res ) / (p - 1) ) / ( SS_res / (n - p) )

## Calcolo del p-value (area della coda destra della distribuzione F)
p_value_F = 1 - pf( f_test, p - 1, n - p )

cat("--- TEST F MANUALE ---\n")
cat("Statistica F calcolata manualmente:", f_test, "\n")
cat("P-value del Test F:", p_value_F, "\n\n")


### __1.d__ Verifica manuale della significatività di un singolo parametro (t-test)
# Vogliamo testare l'effetto isolato della temperatura media del blocco orario ('temp').
# H0: beta_temp = 0  vs  H1: beta_temp != 0

X = model.matrix( g )                     # Matrice del disegno (Design Matrix)
sigma2 = sum( g$residuals^2 ) / ( n - p ) # Varianza campionaria stimata dei residui (s^2)

# Calcolo degli standard error tramite la matrice di varianza-covarianza manuale s^2 * (X'X)^-1
se_manuali = sqrt( sigma2 * diag( solve( t( X ) %*% X ) ) )

# Estraiamo i valori specifici per la variabile 'temp'
beta_hat_temp = g$coefficients["temp"]
se_beta_temp  = se_manuali["temp"]

# Calcolo della statistica t sotto l'ipotesi nulla
T.0 = abs( beta_hat_temp / se_beta_temp ) 

# P-value a due code usando la distribuzione t di Student con (n - p) gradi di libertà
p_value_temp = 2 * ( 1 - pt( T.0, n - p ) )

cat("--- T-TEST MANUALE PER 'temp' ---\n")
cat("Coefficiente stimato (beta_hat):", beta_hat_temp, "\n")
cat("Errore standard (SE):", se_beta_temp, "\n")
cat("Statistica t oss:", T.0, "\n")
cat("P-value:", p_value_temp, "\n\n")


##### 2. Intervalli e Regioni di Confidenza ###################################

##### Intervalli di confidenza marginali al 95%

alpha = 0.05
t_alpha2 = qt( 1 - alpha/2, n - p ) # Valore critico della t di Student

### __2.a__ Intervallo di confidenza per 'is_weekend'
# Determina l'impatto sul log(conteggio) nei giorni del fine settimana rispetto ai feriali.
beta_hat_weekend = g$coefficients["is_weekend"]
se_beta_weekend  = summary( g )$coefficients["is_weekend", "Std. Error"]

IC_weekend = c( beta_hat_weekend - t_alpha2 * se_beta_weekend, 
                beta_hat_weekend + t_alpha2 * se_beta_weekend )
cat("IC 95% per 'is_weekend': [", IC_weekend[1], ",", IC_weekend[2], "]\n")
# NOTA: L'intervallo non include lo 0 ed è interamente negativo, indicando un effetto 
# significativo di riduzione dei noleggi medi nei weekend (legato ai pattern di pendolarismo di Seoul).


### __2.b__ Intervallo di confidenza per 'solar' (Radiazione Solare)
beta_hat_solar = g$coefficients["solar"]
se_beta_solar  = summary( g )$coefficients["solar", "Std. Error"]

IC_solar = c( beta_hat_solar - t_alpha2 * se_beta_solar, 
              beta_hat_solar + t_alpha2 * se_beta_solar )
cat("IC 95% per 'solar': [", IC_solar[1], ",", IC_solar[2], "]\n\n")
# NOTA: L'intervallo include lo 0, suggerendo che l'effetto lineare della radiazione solare 
# potrebbe non essere statisticamente significativo a livello del 5% in questo modello saturo.


##### 3. Analisi dei Residui e Validazione delle Ipotesi ######################

### Omocedasticità
### __3.a__ Grafico dei Residui vs Valori Stimati (Fitted Values)
# Serve a verificare se l'assunzione di varianza costante (omocedasticità) è rispettata.
plot( g$fitted.values, g$residuals, 
      xlab = "Valori Stimati (Fitted Values)", ylab = "Residui Grezzi", 
      main = "Diagnostica Varianza: Residui vs Valori Stimati", 
      pch = 16, col = rgb(0, 0, 0.5, 0.2) ) # Usiamo una leggera trasparenza data l'alta densità di punti
abline( h = 0, lwd = 2, lty = 2, col = 'red' )

# In alternativa, plot nativo di R per la linearità e varianza:
# plot(g, which = 1)


### Normalità
### __3.b__ Analisi della distribuzione dei residui (QQ-plot, Istogramma, Test formale)

# 1. Normal QQ-plot
qqnorm( g$residuals, ylab = "Residui Grezzi", main = "QQ-Plot dei Residui del Modello", 
        pch = 16, col = rgb(0, 0, 0.5, 0.2) )
qqline( g$residuals, col = "red", lwd = 2 )

# 2. Istogramma e Boxplot combinati
par(mfrow = c(1, 2))
hist( g$residuals, breaks = 40, probability = TRUE, col = 'lavender', 
      main = 'Distribuzione Residui', xlab = 'Residui' )
lines( density(g$residuals), col = "darkmagenta", lwd = 2 )

boxplot( g$residuals, main = "Boxplot dei Residui", col = 'lavender', pch = 16 )
par(mfrow = c(1, 1))



##### 4. Test di Ipotesi Congiunto: Pendolarismo in Estate #####################

#"Il test congiunto dimostra che l'effetto weekend (calo dei noleggi dovuto alla riduzione 
#del pendolarismo) rimane stabile e robusto. L'ipotesi che l'estate potesse invertire questa 
#tendenza grazie al tempo libero viene respinta: l'interazione estiva non è statisticamente 
#significativa (p>0.10) e mostra una tendenza persino più negativa, verosimilmente legata alle 
#condizioni climatiche proibitive (afa e piogge monsoniche) dell'estate coreana che scoraggiano 
#l'attività ricreativa nel weekend."

# Per capire se l'effetto weekend cambia in estate, dobbiamo stimare l'interazione 
# tra 'is_weekend' e 'season'. Aggiorniamo il modello inserendo 'is_weekend:season'.
g_interact = lm( log_count ~ temp + temp_sq + humidity + wind + visibility +
                   solar + rainfall + snowfall +
                   hour_sin + hour_cos + month_sin + month_cos +
                   season + holiday + is_weekend +
                   temp:season +
                   temp:hour_sin + temp:hour_cos +
                   humidity:temp +
                   wind:rainfall +
                   is_weekend:season, # <-- Nuova interazione fondamentale
                 data = df )

# Vediamo un'anteprima dei coefficienti legati alla nostra ipotesi
summary(g_interact)$coefficients[c("is_weekend", "seasonSummer", "seasonSummer:is_weekend"), ]

# Ora costruiamo la regione di confidenza congiunta (95%) al fine di testare:
# H0: Il coefficiente del weekend (is_weekend) E l'effetto aggiuntivo estivo 
#     (seasonSummer:is_weekend) sono cruciali per spiegare il fenomeno.

# Troviamo gli indici dei coefficienti nel nuovo modello
idx_weekend = which(names(g_interact$coefficients) == "is_weekend")
idx_interact_summer = which(names(g_interact$coefficients) == "seasonSummer:is_weekend")

# Grafico dell'ellisse di confidenza congiunta
plot( ellipse( g_interact, c(idx_weekend, idx_interact_summer) ), 
      type = "l", col = "darkgreen", lwd = 2,
      main = "Regione Congiunta (95%): Effetto Weekend vs Interazione Estiva",
      xlab = "beta (is_weekend - Effetto in Autunno)", 
      ylab = "beta (seasonSummer:is_weekend - Variazione in Estate)" )

# Aggiungiamo l'origine (0,0) -> Ipotesi nulla: nessun effetto weekend in generale 
# e nessuna differenza in estate.
points( 0, 0, col = "red", pch = 4, lwd = 2, cex = 1.2 )

# Aggiungiamo il punto delle stime OLS (il centro dell'ellisse)
points( g_interact$coefficients[idx_weekend], 
        g_interact$coefficients[idx_interact_summer], 
        pch = 18, col = "darkblue", cex = 1.5 )

# Aggiungiamo gli intervalli di confidenza marginali (rettangolo tratteggiato)
t_crit = qt( 1 - 0.05/2, g_interact$df.residual )
se_w = summary(g_interact)$coefficients[idx_weekend, "Std. Error"]
se_i = summary(g_interact)$coefficients[idx_interact_summer, "Std. Error"]

abline( v = c( g_interact$coefficients[idx_weekend] - t_crit * se_w, 
               g_interact$coefficients[idx_weekend] + t_crit * se_w ), lty = 2, col = "gray" )
abline( h = c( g_interact$coefficients[idx_interact_summer] - t_crit * se_i, 
               g_interact$coefficients[idx_interact_summer] + t_crit * se_i ), lty = 2, col = "gray" )


#La croce rossa è fuori dall'ellisse. Questo significa che rigetti H₀ al 5%: non puoi 
#affermare che entrambi gli effetti siano simultaneamente nulli. Il weekend ha un effetto 
#significativo sui noleggi.
#Il diamante blu è lontano dall'origine, tutto nel quadrante negativo — sia β_weekend 
#che β_Summer:weekend sono negativi. Tradotto: nei weekend i noleggi calano rispetto ai 
#feriali, e in estate questo calo non si inverte, anzi tende a peggiorare leggermente.
#L'ellisse è inclinata verso il basso a destra — c'è correlazione negativa tra le due stime. 
#Questo ha senso: se il modello "vede" un effetto weekend più forte (più negativo), 
#tende a compensare riducendo l'interazione estiva, e viceversa. 
##########

##### 5. Analisi dei Noleggi: Temperatura > 25°C vs <= 25°C ####################
#verifico che effettivamente con le temperature calde ci sono mor noleggi
#ho calcolato, e temperatura che eguaglia il numero è 20.5°C circa

totale_sopra_25 <- sum(df$count[df$temp > 25])
totale_sotto_25 <- sum(df$count[df$temp <= 25])

cat("--- NOLEGGI TOTALI ASSOLUTI (SOGLIA 25°C) ---\n")
cat("Bici totali con Temp > 25°C :", totale_sopra_25, "\n")
cat("Bici totali con Temp <= 25°C:", totale_sotto_25, "\n\n")


###############################################################################
##### IMPLEMENTAZIONE LABORATORIO 2: DIAGNOSTICA AVANZATA E COLINEARITÀ #######
###############################################################################

library(corrplot)

# Riprendiamo come riferimento il tuo modello saturo principale 'g'
# g = lm(log_count ~ temp + temp_sq + ..., data = df)

p_rank <- g$rank              # Numero di parametri stimati (inclusa Intercept)
n_obs  <- dim(df)[1]          # Numero di osservazioni aggregate (n = 2117)


##### 2. Diagnostica: Individuazione dei Punti Influenti #####################

cat("=== 2. ANALISI DEI PUNTI INFLUENTI ===\n")

### __2.a__ Punti Leva (Leverages - Elementi diagonali della matrice Hat)
# Regola empirica (Rule of thumb): un punto è di leva se h_ii > 2 * p / n.
#indicano quanti blocchi di 4 ore in cui le variabili X (non Y!!! sennò è outlier) 
#erano molto  fuori dalla media

leverages <- hatvalues(g)
soglia_lev <- 2 * p_rank / n_obs

watchout_ids_lev <- which(leverages > soglia_lev)
cat("Numero di punti leva individuati (h_ii > 2*p/n):", length(watchout_ids_lev), "\n")

# Grafico dei Leverages rispetto ai valori stimati
plot(g$fitted.values, leverages, xlab = "Valori Stimati", ylab = "Leverages",
     main = "Analisi dei Punti Leva (Leverages)", pch = 16, col = "black")
abline(h = soglia_lev, lty = 2, col = "red", lwd = 2)
points(g$fitted.values[watchout_ids_lev], leverages[watchout_ids_lev], col = "red", pch = 16)


### __2.b & 2.c__ Residui Studentizzati
#sostanzialmente trova gli outlier (nelle Y!!)
# Regola empirica: un punto mostra un residuo studentizzato anomalo se |r_i^stud| > 2
#infatti grafico indica valori al di fuori di rette +-2
res_studentizzati <- rstandard(g) # Calcola i residui studentizzati internamente
watchout_ids_stud <- which(abs(res_studentizzati) > 2)
cat("Numero di osservazioni con residui fuori norma (|stud| > 2):", length(watchout_ids_stud), "\n")

# Grafico dei Residui Studentizzati
plot(g$fitted.values, res_studentizzati, xlab = "Valori Stimati", ylab = "Residui Studentizzati",
     main = "Analisi dei Residui Studentizzati", pch = 16, col = rgb(0,0,0,0.3))
abline(h = c(-2, 2), lty = 2, col = "orange", lwd = 2)
points(g$fitted.values[watchout_ids_stud], res_studentizzati[watchout_ids_stud], col = "coral", pch = 16)


### __2.d__ Distanza di Cook
#misura il danno reale, indicando i blocchi orari che hanno stravolto e modificato 
#i coefficienti del modello a causa di un comportamento anomalo dei ciclisti. 
#I punti leva indicano invece solo un pericolo potenziale,  cioè ore con condizioni 
#meteo estreme o isolate (sulle X) che avrebbero la forza geometrica di inclinare 
#la retta, ma non è detto che l'abbiano fatto.
# Unisce l'informazione dei residui e dei leverages per misurare l'impatto reale 
# di ogni singola osservazione sulla stima complessiva dei beta.

# Regola empirica: C_i > 4 / (n - p)
distanza_cook <- cooks.distance(g)
soglia_cook <- 4 / (n_obs - p_rank)

watchout_ids_cook <- which(distanza_cook > soglia_cook)
cat("Numero di punti influenti secondo la Distanza di Cook:", length(watchout_ids_cook), "\n\n")

# Grafico riassuntivo a 3 pannelli (Cook, Studentizzati, Leverages) come in aula
par(mfrow = c(1, 3))
plot(g$fitted.values, distanza_cook, pch = 16, xlab = 'Valori Stimati', ylab = 'Distanza di Cook', main = 'Distanza di Cook', col=rgb(0,0,0,0.3))
points(g$fitted.values[watchout_ids_cook], distanza_cook[watchout_ids_cook], col = 'green', pch = 16)
abline(h = soglia_cook, lty = 2, col = "red")

plot(g$fitted.values, res_studentizzati, pch = 16, xlab = 'Valori Stimati', ylab = 'Residui Studentizzati', main = 'Residui Studentizzati', col=rgb(0,0,0,0.3))
points(g$fitted.values[watchout_ids_stud], res_studentizzati[watchout_ids_stud], col = 'coral', pch = 16)
abline(h = c(-2,2), lty = 2, col = "orange")

plot(g$fitted.values, leverages, pch = 16, xlab = 'Valori Stimati', ylab = 'Leverages', main = 'Leverages', col=rgb(0,0,0,0.3))
points(g$fitted.values[watchout_ids_lev], leverages[watchout_ids_lev], col = 'red', pch = 16)
abline(h = soglia_lev, lty = 2, col = "red")
par(mfrow = c(1, 1))


### __2.e__ Sensibilità del Modello: Ricostruzione senza i punti di Cook
# Esaminiamo se rimuovendo i punti ad alta influenza la regressione cambia marcatura
id_da_mantenere <- !(1:n_obs %in% watchout_ids_cook)

g_depurato <- lm( log_count ~ temp + temp_sq + humidity + wind + visibility +
                    solar + rainfall + snowfall +
                    hour_sin + hour_cos + month_sin + month_cos +
                    season + holiday + is_weekend +
                    temp:season +
                    temp:hour_sin + temp:hour_cos +
                    humidity:temp +
                    wind:rainfall,
                  data = df[id_da_mantenere, ] )

cat("--- CONFRONTO PRESTAZIONI MODELLO DEPURATO ---\n")
cat("R-quadrato Modello Completo:", summary(g)$r.squared, "\n")
cat("R-quadrato Modello Depurato dai punti di Cook:", summary(g_depurato)$r.squared, "\n")

# Calcolo della variazione percentuale dei coefficienti chiave (es. l'effetto weekend)
variazione_percentuale_beta <- abs((g$coefficients - g_depurato$coefficients) / g$coefficients) * 100
cat("Variazione % del coefficiente 'is_weekend' dopo depurazione:", variazione_percentuale_beta["is_weekend"], "%\n\n")

# Valori da confrontare
r2_completo  <- summary(g)$r.squared
r2_depurato  <- summary(g_depurato)$r.squared

beta_weekend_completo  <- g$coefficients["is_weekend"]
beta_weekend_depurato  <- g_depurato$coefficients["is_weekend"]

variazione_perc <- abs((beta_weekend_completo - beta_weekend_depurato) / 
                         beta_weekend_completo) * 100

# Tabella stampata in console
cat("=== CONFRONTO MODELLO COMPLETO VS DEPURATO ===\n\n")
cat(sprintf("%-35s %12s %12s\n", "Metrica", "Completo", "Depurato"))
cat(strrep("-", 60), "\n")
cat(sprintf("%-35s %12.4f %12.4f\n", "R-quadrato", r2_completo, r2_depurato))
cat(sprintf("%-35s %12.4f %12.4f\n", "beta is_weekend", 
            beta_weekend_completo, beta_weekend_depurato))
cat(sprintf("%-35s %12.2f%%\n", "Variazione % beta is_weekend", variazione_perc))
cat(strrep("-", 60), "\n")

##### 3. Diagnostica di Multicollinearità: VIF (Variance Inflation Factor) ####

cat("=== 3. ANALISI DELLA COLLINEARITÀ (VIF) ===\n")

# Il VIF misura quanto la varianza di un coefficiente stimato venga gonfiata 
# a causa della sovrapposizione informativa con altri regressori.
#VIF pari a 1 significa assenza totale di correlazione; valori tra 1 e 5 indicano 
#una collinearità bassa e del tutto innocua; valori superiori a 5 o 10 indicano che 
#le variabili si stanno parzialmente "pestando i piedi"

# Inserendo contemporaneamente nel modello la temperatura, i mesi (tramite seno/coseno) 
#e le stagioni, stai dando informazioni ridondanti: se il modello sa che il mese è gennaio, 
#sa già automaticamente che la stagione è l'inverno e che la temperatura sarà molto bassa. 
#Trattandosi di una ripetizione temporale pianificata, non danneggia la qualità delle
#previsioni del tuo modello.

g_vif_check <- lm(log_count ~ temp + humidity + wind + visibility + solar + 
                    rainfall + snowfall + hour_sin + hour_cos + month_sin + 
                    month_cos + season + holiday + is_weekend, data = df)

cat("Misure VIF per i regressori principali (Modello senza interazioni):\n")
print(vif(g_vif_check))
cat("\n")


##### 4. Validazione della Trasformazione: Box-Cox ###########################

cat("=== 4. VALIDAZIONE DELLA TRASFORMAZIONE DI BOX-COX ===\n")

# L'algoritmo Box-Cox richiede una variabile risposta strettamente POSITIVA (y > 0).
# Nel tuo Feature Engineering, hai aggregato i blocchi di 4 ore escludendo i giorni non operativi. 
# Verifichiamo se ci sono blocchi con count == 0 prima di procedere.
if(any(df$count <= 0)) {
  cat("Attenzione: sono presenti valori nulli nel conteggio. Applico Box-Cox su (count + 1).\n")
  formula_boxcox <- count + 1 ~ temp + temp_sq + humidity + wind + visibility + solar + rainfall + snowfall
} else {
  formula_boxcox <- count ~ temp + temp_sq + humidity + wind + visibility + solar + rainfall + snowfall
}

# Lancio dell'algoritmo Box-Cox (usando solo le variabili principali per stabilità numerica)
ottimizzazione_boxcox <- boxcox(formula_boxcox, data = df, lambda = seq(-0.5, 0.5, by = 0.1))

# Estrazione del Lambda ottimale (Massima Verosimiglianza)
indice_lambda_ottimale <- which.max(ottimizzazione_boxcox$y)
lambda_ottimale <- ottimizzazione_boxcox$x[indice_lambda_ottimale]

cat("Il valore ideale di Lambda determinato da Box-Cox è:", lambda_ottimale, "\n")
# GIUSTIFICAZIONE TEORICA: Se il Lambda ottimale è vicino a 0 (es. compreso tra -0.1 e 0.1), 
# la scelta di applicare il logaritmo (log(count)) fatta originariamente nel tuo codice 
# è matematicamente validata e ottimale per correggere l'eteroschedasticità!
#viene 0.2, quindi facendo 1/0.2=5 la cosa migliore sarebbe usare sqrt5(Y)


###############################################################################
##### IMPLEMENTAZIONE LABORATORIO 3: SELEZIONE VARIABILI E PREDIZIONE #########
###############################################################################

library(corrplot)
library(leaps)

# Nota: Lavoriamo sul tuo modello saturo principale 'g' fittato sul dataframe 'df'
# g = lm(log_count ~ temp + temp_sq + ..., data = df)


##### 1. Selezione delle Variabili: Procedure Stepwise (AIC & BIC) ############

cat("=== 1. SELEZIONE DELLE VARIABILI (STEPWISE) ===\n")

# L'obiettivo è alleggerire il modello rimuovendo i regressori non informativi 
# senza perdere capacità esplicativa.

### __1.a__ Backward Selection basata su AIC (Akaike Information Criterion)
# k = 2 indica la penalizzazione standard dell'AIC
cat("--- Avvio Backward Selection con criterio AIC ---\n")
g_step_AIC = step(g, direction = "backward", k = 2, trace = FALSE)

cat("\nModello selezionato da AIC (formula):\n")
print(g_step_AIC$call)


### __1.b__ Backward Selection basata su BIC (Bayesian Information Criterion)
# Il BIC è più severo dell'AIC nei dataset grandi; penalizza con k = log(n)
n_obs = dim(df)[1]
cat("\n--- Avvio Backward Selection con criterio BIC ---\n")
g_step_BIC = step(g, direction = "backward", k = log(n_obs), trace = FALSE)

cat("\nModello selezionato da BIC (formula):\n")
print(g_step_BIC$call)

# Confronto dei criteri informativi tra modello saturo e modelli ridotti
cat("\n--- CONFRONTO DEI CRITERI INFORMATIVI ---\n")
cat("Modello Saturo   -> AIC:", AIC(g), " | BIC:", BIC(g), "\n")
cat("Modello Ridotto AIC -> AIC:", AIC(g_step_AIC), " | BIC:", BIC(g_step_AIC), "\n")
cat("Modello Ridotto BIC -> AIC:", AIC(g_step_BIC), " | BIC:", BIC(g_step_BIC), "\n\n")

#vedo come vengono ridotti i modelli e noto che sia AIC che BIC hanno eliminato le 
#stesse variabili
#dimostra che la struttura dei tuoi dati è estremamente solida. Le variabili rimosse 
#erano così chiaramente inutili che persino l'AIC, che di solito è più tollerante, 
#ha deciso di scartarle senza esitazione.
#hanno tolto: visibility, solar, e l'interazione wind:rainfall cioe l'effetto deterrente della 
#pioggia e del vento agisce in modo indipendente: se piove la gente non usa la bici, e se c'è 
#vento forte nemmeno, ma l'effetto combinato non aggiunge un "ulteriore crollo" rilevante.


##### 3. Predizione, intervalli e validazione fuori campione ##################
# (PUNTO 8 della presentazione)

cat("=== PUNTO 8: PREDIZIONE E INCERTEZZA ===\n")

# Scenario realistico: pomeriggio estivo (blocco delle 16), feriale, senza pioggia.
# Facciamo variare solo la temperatura per osservare domanda attesa e incertezza.
griglia_temp = seq(15, 35, by = 1)
df_nuovi_scenari = data.frame(
  temp = griglia_temp, temp_sq = griglia_temp^2,
  humidity = 55, wind = 1.5, visibility = 1800, solar = 0.8,
  rainfall = 0, snowfall = 0,
  hour_sin = sin(2*pi*16/24), hour_cos = cos(2*pi*16/24),
  month_sin = sin(2*pi*7/12), month_cos = cos(2*pi*7/12),
  season = factor("Summer", levels = levels(df$season)),
  holiday = factor("No Holiday", levels = levels(df$holiday)),
  is_weekend = 0
)

# Intervallo di CONFIDENZA (incertezza sulla media) e di PREDIZIONE (singolo blocco).
predizione_CI = predict(g, newdata = df_nuovi_scenari, interval = "confidence")
predizione_PI = predict(g, newdata = df_nuovi_scenari, interval = "prediction")

# Grafico sulla SCALA LOGARITMICA: qui gli intervalli sono simmetrici e il rapporto
# tra le ampiezze (PI circa 10x CI) e' ben definito.
matplot(griglia_temp, predizione_PI, type = "l", lty = c(1,2,2), lwd = c(2,1.5,1.5),
        col = c("black","red","red"),
        main = "Previsione e incertezza (scala log) - estate, feriale, ore 16",
        xlab = "Temperatura (C)", ylab = "log(noleggi per blocco di 4h)")
lines(griglia_temp, predizione_CI[,2], col = "blue", lty = 3, lwd = 1.5)
lines(griglia_temp, predizione_CI[,3], col = "blue", lty = 3, lwd = 1.5)
legend("bottomleft", bty = "n",
       legend = c("Previsione","PI 95% (singolo blocco)","CI 95% (media)"),
       col = c("black","red","blue"), lty = c(1,2,3), lwd = 2)
# NOTA: riportando in scala originale con exp() le bande diventano moltiplicative
# e l'estremo alto del PI si dilata oltre i valori osservati -> interpretare in log.

##### 3.b Validazione FUORI CAMPIONE -----------------------------------------
# L'errore misurato sugli stessi dati di addestramento e' ottimista: validiamo
# su dati che il modello non ha visto.

# (i) Errore in-sample (modello su tutti i dati)
rmse_in_log  = sqrt(mean((df$log_count - fitted(g))^2))
rmse_in_bici = sqrt(mean((df$count - exp(fitted(g)))^2))
cat(sprintf("RMSE in-sample      : log=%.3f  noleggi=%.0f\n", rmse_in_log, rmse_in_bici))

# (ii) Cross-validation a 10 fold (sui blocchi)
set.seed(123); k = 10; folds = sample(rep(1:k, length.out = nrow(df))); forma = formula(g)
e_log = c(); e_bici = c()
for (i in 1:k) {
  tr = df[folds != i, ]; te = df[folds == i, ]
  m = lm(forma, data = tr); pl = predict(m, newdata = te)
  e_log = c(e_log, te$log_count - pl); e_bici = c(e_bici, te$count - exp(pl))
}
cat(sprintf("RMSE CV (10-fold)   : log=%.3f  noleggi=%.0f\n",
            sqrt(mean(e_log^2)), sqrt(mean(e_bici^2))))

# (iii) Hold-out per GIORNI INTERI: test piu' severo (nessun blocco dello stesso
#       giorno sta sia in addestramento sia in test). E' il piu' vicino a "dati nuovi".
df$giorno = sub(" [0-9]+$", "", df$group_key)
set.seed(7); giorni = unique(df$giorno); g_test = sample(giorni, floor(length(giorni)*0.2))
te2 = df$giorno %in% g_test
mod_tr = lm(forma, data = df[!te2, ]); pl2 = predict(mod_tr, newdata = df[te2, ])
cat(sprintf("RMSE giorni nuovi   : log=%.3f  noleggi=%.0f\n",
            sqrt(mean((df$log_count[te2]-pl2)^2)), sqrt(mean((df$count[te2]-exp(pl2))^2))))


###############################################################################
##### IMPLEMENTAZIONE LABORATORIO 4: ANALISI DELLA VARIANZA (ANOVA) ###########
###############################################################################


library(RColorBrewer)

# Prima di lanciare un'ANOVA, è fondamentale analizzare graficamente se i gruppi 
# categorici mostrano medie visivamente distanti (dominanza stocastica).

# Scegliamo una palette di colori Set2 come suggerito in aula
colori_stagioni = brewer.pal(length(levels(df$season)), 'Set2')

# mostro le varianze delle diverse stagioni
# Boxplot dei noleggi (in scala logaritmica) per ogni stagione
boxplot(log_count ~ season, data = df, 
        col = colori_stagioni,
        main = "Distribuzione Log-Noleggi per Stagione (Analisi ANOVA)",
        xlab = "Stagione", ylab = "log(Noleggi / 4h)")
abline(h = mean(df$log_count), col = "red", lwd = 2, lty = 2)


# L'ANOVA richiede che la varianza dei residui sia omogenea (uguale) tra i vari 
# gruppi delle variabili categoriche. 

cat("=== VERIFICA OMOSCHEDASTICITÀ TRA GRUPPI ===\n")

### 1. Test di Levene sulla variabile 'season'
# H0: La varianza di log_count è uguale in tutte e 4 le stagioni.
levene_season = leveneTest(log_count ~ season, data = df)
print(levene_season)

### 2. Test di Levene sulla variabile 'holiday'
# H0: La varianza di log_count è uguale tra giorni festivi e feriali.
levene_holiday = leveneTest(log_count ~ holiday, data = df)
print(levene_holiday)
cat("\n")


##### Sezione C. Tabella ANOVA del Modello Multivariato #######################

cat("=== TABELLA ANOVA DEL MODELLO STATISTICO ===\n")

# Il summary mostra i singoli t-test per ogni dummy (es. seasonSpring rispetto all'Autunno).
# La funzione 'anova()' esegue invece un test F di tipo sequenziale (o parziale):
# valuta l'importanza COMPLESSIVA del fattore (es. se la variabile 'season' nel suo insieme
# è significativa, non i singoli mesi).

tabella_anova = anova(g_step_AIC)
print(tabella_anova)



###############################################################################
##### IMPLEMENTAZIONE LABORATORIO 5: REGRESSIONE LOGISTICA E CURVA ROC ########
###############################################################################
# (PUNTO 9 della presentazione: allerta alta domanda + decisione sui costi)

library(pROC)
library(ResourceSelection)

cat("=== PUNTO 9: LOGISTICA, ROC E DECISIONE SUI COSTI ===\n")

# 9.1 Risposta binaria: "alta domanda" = blocco con piu' di 3500 NOLEGGI in 4 ore.
soglia_alta_domanda <- 3500
df$alta_domanda <- ifelse(df$count > soglia_alta_domanda, 1, 0)
cat("Distribuzione 0/1 della variabile 'alta_domanda':\n"); print(table(df$alta_domanda))

# 9.2 Modello logistico. Includiamo temp^2 (la stessa non-linearita' del modello
#     lineare): migliora la discriminazione e fa superare il test di calibrazione.
g_logistico <- glm(alta_domanda ~ temp + I(temp^2) + humidity + wind + rainfall +
                     is_weekend + holiday + season,
                   family = binomial(link = logit), data = df)
summary(g_logistico)
df$prob_alta <- predict(g_logistico, type = "response")

# 9.3 Curva ROC e AUC (capacita' discriminante, indipendente dalla soglia).
roc_obj <- roc(df$alta_domanda, df$prob_alta, quiet = TRUE)
plot(roc_obj, col = "darkblue", lwd = 2,
     main = sprintf("Curva ROC - AUC = %.3f", as.numeric(auc(roc_obj))))
cat(sprintf("AUC = %.3f\n", as.numeric(auc(roc_obj))))

# 9.4 Calibrazione - test di Hosmer-Lemeshow (p-value ALTO = ben calibrato).
print(hoslem.test(df$alta_domanda, df$prob_alta, g = 10))

# 9.5 Accuratezza/sensibilita'/specificita' alla soglia classica 0,5.
pred05 <- as.integer(df$prob_alta > 0.5)
print(table(Reale = df$alta_domanda, Previsto = pred05))
cat(sprintf("Accuratezza @0.5 = %.1f%%   (baseline 'mai picco' = %.1f%%)\n",
            100*mean(pred05 == df$alta_domanda), 100*mean(df$alta_domanda == 0)))

# 9.6 DECISIONE SUI COSTI - soglia tarata sul rapporto dei costi.
#  ATTENZIONE: il dataset NON contiene costi/ricavi. I valori sotto sono ASSUNZIONI,
#  da sostituire con i numeri reali dell'azienda.
C_FP <- 200          # costo falso positivo: rilocazione inutile (EUR)            [ASSUNTO]
C_FN <- 250 * 3 * 1  # costo falso negativo: picco mancato (250 bici x 3 usi x 1) [ASSUNTO]
soglia_costo <- C_FP / (C_FP + C_FN)        # soglia che minimizza il costo atteso
cat(sprintf("Soglia ottimale costo-pesata = %.3f (anziche' 0,5)\n", soglia_costo))
dec <- as.integer(df$prob_alta > soglia_costo)
print(table(Reale = df$alta_domanda, Schierato = dec))
costo_modello <- sum(df$alta_domanda==0 & dec==1)*C_FP + sum(df$alta_domanda==1 & dec==0)*C_FN
costo_sempre  <- sum(df$alta_domanda==0)*C_FP    # politica naive "schiera sempre"
costo_mai     <- sum(df$alta_domanda==1)*C_FN    # politica naive "non schierare mai"
cat(sprintf("Costo modello=%.0f  sempre=%.0f  mai=%.0f  RISPARMIO=%.0f EUR\n",
            costo_modello, costo_sempre, costo_mai, min(costo_sempre,costo_mai)-costo_modello))

# 9.7 Sensitivita': il risparmio resta positivo per ogni rapporto di costo ragionevole.
for (cfp in c(100,200,300,400)) {
  s <- cfp/(cfp+C_FN); d2 <- as.integer(df$prob_alta > s)
  cp <- sum(df$alta_domanda==0 & d2==1)*cfp + sum(df$alta_domanda==1 & d2==0)*C_FN
  cat(sprintf("  C_FP=%d -> soglia=%.2f  risparmio=%.0f EUR\n",
              cfp, s, min(sum(df$alta_domanda==0)*cfp, sum(df$alta_domanda==1)*C_FN)-cp))
}
