# Va eseguito dal progetto stpc-analisi-dati (la working directory deve essere
# la radice del repository)
#
# Dataset per l'esercitazione sui modelli di regressione (modulo 7).
# 100 dipendenti (50 neoassunti, 50 esperti), punteggi da 0 a 100:
#   - autonomia: autonomia percepita nel proprio lavoro
#   - supporto: supporto percepito da parte del supervisore (correlato
#     debolmente con l'autonomia)
#   - engagement: work engagement
#
# Struttura pensata per le domande di ricerca:
#   - engagement ~ autonomia + supporto: entrambi i predittori significativi
#   - engagement ~ autonomia * anzianita: interazione NON significativa,
#     quindi modello parallelo (engagement ~ autonomia + anzianita) con
#     differenza significativa tra neoassunti ed esperti
#   - engagement ~ supporto * anzianita: interazione significativa (il
#     supporto conta molto di piu' per i neoassunti; le rette si incrociano
#     dentro il range dei dati, intorno a supporto = 40)
#
# Valori veri usati nella simulazione:
#   esperti:    engagement = 15 + 0.3 * autonomia + 0.2 * supporto + errore
#   neoassunti: engagement = (15 - 15) + 0.3 * autonomia +
#                            (0.2 + 0.4) * supporto + errore
#   errore ~ N(0, 7)

set.seed(890)

anzianita = rep(c("neoassunto", "esperto"), c(52, 48))

z1 = rnorm(length(anzianita))
z2 = rnorm(length(anzianita))

autonomia = 55 + 15 * z1
supporto = 60 + 15 * (0.3 * z1 + sqrt(1 - 0.3^2) * z2)

autonomia = round(pmin(pmax(autonomia, 0), 100), 1)
supporto = round(pmin(pmax(supporto, 0), 100), 1)

neoassunto = anzianita == "neoassunto"
engagement = 15 + 0.3 * autonomia + 0.2 * supporto +
  neoassunto * (-15 + 0.4 * supporto) +
  rnorm(100, mean = 0, sd = 7)
engagement = round(pmin(pmax(engagement, 0), 100), 1)

dati = data.frame(anzianita, autonomia, supporto, engagement)

dir.create("slides/modulo7/esercitazione-engagement", showWarnings = FALSE)
write.csv2(dati, "engagement.csv",
           row.names = FALSE, fileEncoding = "UTF-8")

# controlli veloci (valori attesi nei commenti)
summary(lm(engagement ~ autonomia + supporto, data = dati))
# autonomia b = 0.21 (p < .001), supporto b = 0.32 (p < .001), R2 = .40
summary(lm(engagement ~ autonomia * anzianita, data = dati))
# interazione b = 0.03, p = .84
summary(lm(engagement ~ autonomia + anzianita, data = dati))
# anzianitaneoassunto b = 6.18, p < .001
summary(lm(engagement ~ supporto * anzianita, data = dati))
# supporto b = 0.25, anzianitaneoassunto b = -16.05, interazione b = 0.40
# (p < .001), R2 = .55
