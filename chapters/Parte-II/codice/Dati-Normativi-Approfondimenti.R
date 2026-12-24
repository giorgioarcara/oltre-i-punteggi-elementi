# Codice R del capitolo "Approfondimenti: dati normativi"
# Oltre i punteggi - Parte II, Approfondimenti tecnici
# https://giorgioarcara.github.io/oip-book
#
# File generato automaticamente da chapters/Parte-II/Dati-Normativi-Approfondimenti.qmd: non modificarlo
# a mano. Le sezioni ("# Titolo ----") seguono i paragrafi del testo e
# sono navigabili in RStudio dal pannello Outline.

# Funzioni per formattare i numeri nel testo
f1 <- function(v) formatC(v, format = "f", digits = 1)
f2 <- function(v) formatC(v, format = "f", digits = 2)
f3 <- function(v) formatC(v, format = "f", digits = 3)


# Funzioni di supporto ----

# Intervallo di confidenza per un percentile con il bootstrap
# type: tipo di quantile (Hyndman e Fan, 1996); 1 = definizione B,
# come la stima puntuale
ci_bootstrap <- function(scores, p, level = 0.95, B = 5000, seed = 2026,
                         type = 1) {
  set.seed(seed)
  alpha <- 1 - level
  # B nuovi campioni estratti con reinserimento dal campione normativo;
  # in ciascuno si stima il percentile
  boot_estimates <- replicate(B, quantile(sample(scores, replace = TRUE),
                                          probs = p, type = type))
  # i limiti sono i quantili alpha/2 e 1 - alpha/2 delle stime bootstrap
  c(lower = as.numeric(quantile(boot_estimates, alpha / 2, type = type)),
    upper = as.numeric(quantile(boot_estimates, 1 - alpha / 2, type = type)))
}

# Media e deviazione standard di una popolazione di punteggi
# distribuiti come max_score * Beta(a, b)
beta_pop_mean_sd <- function(a, b, max_score = 30) {
  c(mean = max_score * a / (a + b),
    sd = max_score * sqrt(a * b / ((a + b)^2 * (a + b + 1))))
}


# Punteggi z ----


## Calcolare i punteggi z ----

# Campione normativo (8 persone) e punteggio della persona da valutare
norm_dat <- c(7, 8, 9, 10, 10, 11, 12, 13)
new_subj <- 7

mean(norm_dat)   # media del campione normativo: 10
sd(norm_dat)     # deviazione standard (con N - 1): 2

# 1. Calcolo "manuale"
z <- (new_subj - mean(norm_dat)) / sd(norm_dat)
z                # -1.5

# 2. Con scale(): applicata al solo campione normativo, standardizza
#    i punteggi del campione stesso (media 0 e deviazione standard 1).
#    Il risultato è una matrice, con media e deviazione standard usate
#    salvate negli attributi "scaled:center" e "scaled:scale".
z_norm_dat <- scale(norm_dat)
z_norm_dat

# 3. Con scale() per la persona da valutare: bisogna indicare
#    la media e la deviazione standard del campione normativo
z_new_subj <- scale(new_subj, center = mean(norm_dat), scale = sd(norm_dat))
as.numeric(z_new_subj)    # -1.5, come nel calcolo manuale

# Percentile corrispondente, SOLO se la distribuzione è normale
pnorm(z) * 100           # circa 6.7
# Punteggio z corrispondente al 5° percentile della distribuzione normale
qnorm(0.05)              # -1.645


## Punti z e percentili non parametrici ----

# Campione normativo simulato di 200 persone, con effetto soffitto
# (stesso campione dell'esempio del Capitolo 3)
set.seed(2026)
norm_dat <- round(30 * rbeta(200, shape1 = 9, shape2 = 1.8))

norm_mean <- mean(norm_dat)
norm_sd <- sd(norm_dat)
round(c(mean = norm_mean, sd = norm_sd), 2)

# Soglia "5%" secondo i punti z
z_cutoff <- norm_mean - 1.645 * norm_sd
round(z_cutoff, 2)

# Percentuale reale di persone del campione con punteggio uguale o inferiore
mean(norm_dat <= z_cutoff) * 100

# 5° percentile osservato (non parametrico, definizione B)
quantile(norm_dat, probs = 0.05, type = 1)

# Una persona che ottiene 19
new_subj <- 19
z <- (new_subj - norm_mean) / norm_sd
round(z, 2)
round(pnorm(z) * 100, 1)          # percentile "secondo la normale": sotto il 5%
mean(norm_dat <= new_subj) * 100   # rango percentile osservato: sopra il 5%


## Campione e popolazione: una popolazione normale ----

# --- 1. La popolazione ------------------------------------------------
# Punteggi con distribuzione normale, media 20 e deviazione standard 3.
# Poiché la popolazione è nota, possiamo calcolare i valori "veri".
mu <- 20
sigma <- 3

# Vero 5° percentile della popolazione
true_p5_normal <- qnorm(0.05, mean = mu, sd = sigma)

# Soglia z "della popolazione": quella che otterremmo con un campione
# infinito, cioè conoscendo esattamente media e deviazione standard
z_cutoff_pop_normal <- mu - 1.645 * sigma

# I due valori coincidono (a meno dell'arrotondamento di 1.645):
# con una distribuzione normale, media - 1.645 DS È il 5° percentile
round(c(true_p5 = true_p5_normal, z_cutoff_pop = z_cutoff_pop_normal), 2)

# --- 2. Un singolo campione, per vedere la forma della distribuzione --
set.seed(2028)
example_dat_normal <- rnorm(1000, mean = mu, sd = sigma)

par(mar = c(4.5, 4.5, 1, 1), cex.lab = 1.3, cex.axis = 1.2)
hist(example_dat_normal, breaks = seq(10, 32, by = 0.5), col = "grey80", border = "grey50",
     main = "", xlab = "Punteggio", ylab = "Numero di persone")
abline(v = true_p5_normal, lwd = 2)                  # vero 5° percentile
abline(v = z_cutoff_pop_normal, lwd = 2, lty = 2)    # soglia z della popolazione
legend("topright", bty = "n", cex = 1.1, lty = c(1, 2), lwd = 2,
       legend = c("vero 5° percentile", "soglia z (popolazione)"))

# --- 3. La simulazione ------------------------------------------------
set.seed(2027)
n_sim <- 2000                    # numero di campioni normativi simulati
sample_sizes <- c(20, 100, 1000)

# Lista che conterrà, per ogni numerosità, le soglie dei 2000 campioni
cutoffs_normal <- list()

for (n in sample_sizes) {
  z_cutoff <- numeric(n_sim)
  np_cutoff <- numeric(n_sim)
  for (i in 1:n_sim) {
    # estraiamo un campione normativo di n persone dalla popolazione
    norm_dat <- rnorm(n, mean = mu, sd = sigma)
    # soglia calcolata con i punti z
    z_cutoff[i] <- mean(norm_dat) - 1.645 * sd(norm_dat)
    # 5° percentile non parametrico (definizione B, type = 1, come nel resto del capitolo)
    np_cutoff[i] <- quantile(norm_dat, probs = 0.05, type = 1)
  }
  cutoffs_normal[[as.character(n)]] <- data.frame(z = z_cutoff, np = np_cutoff)
}

# --- 4. Riassunto: media e deviazione standard delle soglie ----------
summary_tab_normal <- t(sapply(cutoffs_normal, function(d) {
  c(mean_z = mean(d$z), sd_z = sd(d$z),
    mean_np = mean(d$np), sd_np = sd(d$np))
}))
round(summary_tab_normal, 2)

# --- 5. I tre istogrammi, uno sotto l'altro --------------------------
# stesso asse x per tutti i pannelli; spazio in basso per la legenda (oma)
par(mfrow = c(3, 1), mar = c(4.5, 5.5, 3, 1), oma = c(4, 0, 0, 0),
    cex.main = 1.8, cex.lab = 1.6, cex.axis = 1.5)
# stesse classi per tutti i pannelli, estese a tutte le soglie simulate
all_cutoffs <- unlist(cutoffs_normal)
hist_breaks <- seq(floor(min(all_cutoffs)), ceiling(max(all_cutoffs)), by = 0.25)
col_grey <- adjustcolor("grey50", alpha.f = 0.5)
col_blue <- adjustcolor("steelblue", alpha.f = 0.5)

for (n in sample_sizes) {
  d <- cutoffs_normal[[as.character(n)]]
  hist(d$np, breaks = hist_breaks, col = col_grey, border = NA, freq = FALSE,
       xlim = c(10, 20), ylim = c(0, 2.6),
       main = paste("N =", n), xlab = "Soglia", ylab = "Densità")
  hist(d$z, breaks = hist_breaks, col = col_blue, border = NA, freq = FALSE, add = TRUE)
  abline(v = true_p5_normal, lwd = 2)                  # vero 5° percentile
  abline(v = z_cutoff_pop_normal, lwd = 2, lty = 2)    # soglia z della popolazione
}

# Legenda unica, su due righe, sotto i tre pannelli
par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE)
plot.new()
legend("bottom", ncol = 2, bty = "n", cex = 1.2,
       fill = c(col_grey, col_blue, NA, NA), border = NA,
       lty = c(NA, NA, 1, 2), lwd = c(NA, NA, 2, 2),
       legend = c("5° percentile (non parametrico)", "soglia z",
                  "vero 5° percentile", "soglia z (popolazione)"))


## Campione e popolazione: una popolazione con effetto soffitto ----

# --- 1. La popolazione ------------------------------------------------
# Punteggi = 30 * Beta(9, 1.8): un test da 0 a 30 con effetto soffitto.
# Poiché la popolazione è nota, possiamo calcolare i valori "veri".
a <- 9
b <- 1.8

# Vero 5° percentile della popolazione
true_p5 <- 30 * qbeta(0.05, a, b)

# Media e deviazione standard della popolazione (funzione di supporto)
pop <- beta_pop_mean_sd(a, b)

# Soglia z "della popolazione": quella che otterremmo con un campione
# infinito, cioè conoscendo esattamente media e deviazione standard
z_cutoff_pop <- unname(pop["mean"] - 1.645 * pop["sd"])

round(c(true_p5 = true_p5, z_cutoff_pop = z_cutoff_pop), 2)

# --- 2. Un singolo campione, per vedere la forma della distribuzione --
set.seed(2028)
example_dat <- 30 * rbeta(1000, a, b)

par(mar = c(4.5, 4.5, 1, 1), cex.lab = 1.3, cex.axis = 1.2)
hist(example_dat, breaks = seq(0, 30, by = 0.5), col = "grey80", border = "grey50",
     main = "", xlab = "Punteggio", ylab = "Numero di persone")
abline(v = true_p5, lwd = 2)                  # vero 5° percentile
abline(v = z_cutoff_pop, lwd = 2, lty = 2)    # soglia z della popolazione
legend("topleft", bty = "n", cex = 1.1, lty = c(1, 2), lwd = 2,
       legend = c("vero 5° percentile", "soglia z (popolazione)"))

# --- 3. La simulazione ------------------------------------------------
set.seed(2027)
n_sim <- 2000                    # numero di campioni normativi simulati
sample_sizes <- c(20, 100, 1000)

# Lista che conterrà, per ogni numerosità, le soglie dei 2000 campioni
cutoffs <- list()

for (n in sample_sizes) {
  z_cutoff <- numeric(n_sim)
  np_cutoff <- numeric(n_sim)
  for (i in 1:n_sim) {
    # estraiamo un campione normativo di n persone dalla popolazione
    norm_dat <- 30 * rbeta(n, a, b)
    # soglia calcolata con i punti z
    z_cutoff[i] <- mean(norm_dat) - 1.645 * sd(norm_dat)
    # 5° percentile non parametrico (definizione B, type = 1, come nel resto del capitolo)
    np_cutoff[i] <- quantile(norm_dat, probs = 0.05, type = 1)
  }
  cutoffs[[as.character(n)]] <- data.frame(z = z_cutoff, np = np_cutoff)
}

# --- 4. Riassunto: media e deviazione standard delle soglie ----------
summary_tab <- t(sapply(cutoffs, function(d) {
  c(mean_z = mean(d$z), sd_z = sd(d$z),
    mean_np = mean(d$np), sd_np = sd(d$np))
}))
round(summary_tab, 2)

# --- 5. I tre istogrammi, uno sotto l'altro --------------------------
# stesso asse x per tutti i pannelli; spazio in basso per la legenda (oma)
par(mfrow = c(3, 1), mar = c(4.5, 5.5, 3, 1), oma = c(4, 0, 0, 0),
    cex.main = 1.8, cex.lab = 1.6, cex.axis = 1.5)
# stesse classi per tutti i pannelli, estese a tutte le soglie simulate
all_cutoffs <- unlist(cutoffs)
hist_breaks <- seq(floor(min(all_cutoffs)), ceiling(max(all_cutoffs)), by = 0.25)
col_grey <- adjustcolor("grey50", alpha.f = 0.5)
col_blue <- adjustcolor("steelblue", alpha.f = 0.5)

for (n in sample_sizes) {
  d <- cutoffs[[as.character(n)]]
  hist(d$np, breaks = hist_breaks, col = col_grey, border = NA, freq = FALSE,
       xlim = c(12, 24), ylim = c(0, 1.8),
       main = paste("N =", n), xlab = "Soglia", ylab = "Densità")
  hist(d$z, breaks = hist_breaks, col = col_blue, border = NA, freq = FALSE, add = TRUE)
  abline(v = true_p5, lwd = 2)                  # vero 5° percentile
  abline(v = z_cutoff_pop, lwd = 2, lty = 2)    # soglia z della popolazione
}

# Legenda unica, su due righe, sotto i tre pannelli
par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE)
plot.new()
legend("bottom", ncol = 2, bty = "n", cex = 1.2,
       fill = c(col_grey, col_blue, NA, NA), border = NA,
       lty = c(NA, NA, 1, 2), lwd = c(NA, NA, 2, 2),
       legend = c("5° percentile (non parametrico)", "soglia z",
                  "vero 5° percentile", "soglia z (popolazione)"))


# Definizioni di rango percentile ----

# Esempio con 10 punteggi tutti diversi
norm_dat <- c(3, 7, 9, 12, 14, 15, 18, 21, 24, 27)
new_subj <- 12
N <- length(norm_dat)
m <- sum(norm_dat < new_subj)    # persone con punteggio inferiore
k <- sum(norm_dat == new_subj)   # persone con lo stesso punteggio

c(A = m / N * 100,               # 30
  B = (m + k) / N * 100,         # 40
  C = (m + 0.5 * k) / N * 100)   # 35

# Esempio con i ties: 100 persone, 8 ottengono 0
norm_dat_ties <- rep(0:10, times = c(8, 4, 6, 9, 12, 15, 14, 12, 10, 6, 4))
new_subj <- 0
N <- length(norm_dat_ties)
m <- sum(norm_dat_ties < new_subj)
k <- sum(norm_dat_ties == new_subj)

c(A = m / N * 100,               # 0
  B = (m + k) / N * 100,         # 8
  C = (m + 0.5 * k) / N * 100)   # 4

# Il calcolo inverso: il 25° percentile dei 10 punteggi
# secondo i nove metodi descritti da Hyndman e Fan (1996)
sapply(1:9, function(method) quantile(norm_dat, probs = 0.25, type = method))


# Intervallo di confidenza intorno al percentile ----


## Metodo binomiale e bootstrap ----

# Stesso campione simulato del Capitolo 3 (punteggi già corretti, effetto soffitto)
n_ic <- 120
set.seed(79)
scores_ic <- 30 * rbeta(n_ic, 9, 1.8)
sorted_ic <- sort(scores_ic)

# Metodo binomiale: Y = numero di osservazioni sotto il vero percentile, Y ~ Bin(n, p)
ci_binomial <- function(sorted_scores, p, level = 0.95) {
  n <- length(sorted_scores)
  alpha <- 1 - level
  y_inf <- qbinom(alpha / 2, n, p)
  y_sup <- qbinom(1 - alpha / 2, n, p)
  pos <- max(1, ceiling(p * n))
  list(p = p, pos = pos, y_inf = y_inf, y_sup = y_sup,
       estimate = sorted_scores[pos],
       lower = sorted_scores[max(1, y_inf)],
       upper = sorted_scores[min(n, y_sup + 1)],
       coverage = pbinom(y_sup, n, p) - pbinom(y_inf - 1, n, p))
}

ci5 <- ci_binomial(sorted_ic, 0.05)
ci50 <- ci_binomial(sorted_ic, 0.50)
ci5_boot <- ci_bootstrap(scores_ic, 0.05)

# Campione normativo simulato di 120 persone (stesso campione del Capitolo 3)
set.seed(79)
N <- 120
norm_dat <- 30 * rbeta(N, 9, 1.8)
norm_sorted <- sort(norm_dat)
p <- 0.05

# Distribuzione di Y ~ Bin(N, p) e quantili 0.025 e 0.975
y_inf <- qbinom(0.025, N, p)
y_sup <- qbinom(0.975, N, p)
y_vals <- 0:20
prob_y <- dbinom(y_vals, N, p)
in_ci <- y_vals >= y_inf & y_vals <= y_sup

# Probabilità nelle due code e copertura effettiva
tail_low <- pbinom(y_inf - 1, N, p)
tail_high <- 1 - pbinom(y_sup, N, p)
coverage <- 1 - tail_low - tail_high

# Intervallo e stima puntuale nel campione (definizione B)
ci_low <- norm_sorted[y_inf]
ci_high <- norm_sorted[y_sup + 1]
estimate <- quantile(norm_dat, probs = p, type = 1)

# --- Pannello principale: la distribuzione di Y -----------------------
par(mar = c(6, 4.5, 2, 1), cex = 1.1)
bar_pos <- barplot(prob_y, names.arg = y_vals, space = 0.15,
                   col = ifelse(in_ci, "steelblue", "grey75"), border = NA,
                   xlim = c(0, 37), ylim = c(0, 0.2),
                   xlab = "", ylab = "Probabilità",
                   main = "")
mtext("Y = persone con un punteggio inferiore al vero 5° percentile",
      side = 1, line = 4.5, cex = 1.1)
# osservazione ordinata corrispondente a ciascun limite
lim_pos <- bar_pos[y_vals %in% c(y_inf, y_sup)]
mtext(c(paste0("x(", y_inf, ")"), paste0("x(", y_sup + 1, ")")),
      side = 1, at = lim_pos, line = 2.6, col = "steelblue", font = 2,
      cex = 1.1)
# probabilità nelle code e copertura
text(mean(bar_pos[1:y_inf]), 0.03,
     paste0(round(100 * tail_low, 1), "%"), col = "grey40")
text(mean(bar_pos[y_vals > y_sup]), 0.03,
     paste0(round(100 * tail_high, 1), "%"), col = "grey40")
text(mean(lim_pos), 0.19, paste0(round(100 * coverage, 1), "%"),
     col = "steelblue", font = 2)

# --- Riquadro: i dati, con l'intervallo -------------------------------
par(fig = c(0.58, 0.98, 0.28, 0.80), new = TRUE,
    mar = c(3, 1, 1.5, 0.5), cex = 0.8)
hist(norm_dat, breaks = seq(12, 30, by = 1), col = "grey85", border = "white",
     main = "Campione normativo", xlab = "", ylab = "", yaxt = "n",
     cex.main = 0.95, font.main = 1)
usr <- par("usr")
rect(ci_low, usr[3], ci_high, usr[4],
     col = adjustcolor("steelblue", 0.35), border = NA)
abline(v = estimate, col = "black", lwd = 2)
box(col = "grey60")

# Campione normativo simulato di 120 persone (stesso campione del Capitolo 3)
set.seed(79)
N <- 120
norm_dat <- 30 * rbeta(N, 9, 1.8)
p <- 0.05

# Stime bootstrap: stesso codice, stesso seme e stesso tipo di quantile
# della funzione di supporto ci_bootstrap()
set.seed(2026)
boot_estimates <- replicate(5000, quantile(sample(norm_dat, replace = TRUE),
                                           probs = p, type = 1))
boot_ci <- quantile(boot_estimates, c(0.025, 0.975), type = 1)
# controllo: stessi limiti di ci_bootstrap()
all.equal(as.numeric(boot_ci), as.numeric(ci_bootstrap(norm_dat, p = p)))

estimate <- quantile(norm_dat, probs = p, type = 1)

# --- Pannello principale: la distribuzione delle stime bootstrap ------
# ogni stima è un punteggio osservato: una barra per ciascun valore
boot_tab <- table(boot_estimates)
boot_vals <- as.numeric(names(boot_tab))
boot_prop <- as.numeric(boot_tab) / length(boot_estimates)
in_ci <- boot_vals >= boot_ci[1] & boot_vals <= boot_ci[2]

par(mar = c(4.5, 4.5, 2, 1), cex = 1.1)
plot(boot_vals, boot_prop, type = "h", lwd = 6, lend = 1,
     col = ifelse(in_ci, "steelblue", "grey70"),
     xlim = c(min(boot_vals) - 0.3, max(boot_vals) + 4.5),
     ylim = c(0, max(boot_prop) * 1.25),
     xlab = "5° percentile stimato nel campione bootstrap",
     ylab = "Proporzione delle stime", bty = "l")
abline(v = boot_ci, col = "steelblue", lty = 2, lwd = 1.5)
text(boot_ci, max(boot_prop) * 1.2,
     c(paste0("quantile 0.025\n", round(boot_ci[1], 2)),
       paste0("quantile 0.975\n", round(boot_ci[2], 2))),
     col = "steelblue", cex = 0.85, pos = c(2, 4))

# --- Riquadro: i dati, con l'intervallo -------------------------------
par(fig = c(0.58, 0.98, 0.28, 0.80), new = TRUE,
    mar = c(3, 1, 1.5, 0.5), cex = 0.8)
hist(norm_dat, breaks = seq(12, 30, by = 1), col = "grey85", border = "white",
     main = "Campione normativo", xlab = "", ylab = "", yaxt = "n",
     cex.main = 0.95, font.main = 1)
usr <- par("usr")
rect(boot_ci[1], usr[3], boot_ci[2], usr[4],
     col = adjustcolor("steelblue", 0.35), border = NA)
abline(v = estimate, col = "black", lwd = 2)
box(col = "grey60")

# Campione normativo simulato di 120 persone (stesso campione del Capitolo 3)
set.seed(79)
N <- 120
norm_dat <- 30 * rbeta(N, 9, 1.8)
norm_sorted <- sort(norm_dat)
p <- 0.05

# Stima puntuale: il punteggio più basso del campione il cui rango percentile
# (definizione B: proporzione di persone con punteggio uguale o inferiore)
# raggiunge il 5%
rank_B <- sapply(norm_sorted, function(s) sum(norm_dat <= s) / N)
pos <- min(which(rank_B >= p))
pos                  # posizione nell'ordinamento: 6ª osservazione
norm_sorted[pos]     # 5° percentile stimato
# Stesso risultato con quantile() e il metodo 1 di Hyndman e Fan (1996)
quantile(norm_dat, probs = p, type = 1)

# --- Metodo binomiale -------------------------------------------------
# Y = numero di osservazioni sotto il vero 5° percentile, Y ~ Bin(N, p)
y_inf <- qbinom(0.025, N, p)    # 2
y_sup <- qbinom(0.975, N, p)    # 11

# Per ogni valore plausibile di Y, il percentile sta tra la Y-esima
# e la (Y+1)-esima osservazione ordinata
y <- y_inf:y_sup
data.frame(Y = y, lower_obs = y, upper_obs = y + 1)

# L'intervallo copre tutti questi casi: dalla 2ª alla 12ª osservazione
c(norm_sorted[y_inf], norm_sorted[y_sup + 1])

# Copertura effettiva: probabilità che Y sia compreso tra y_inf e y_sup
pbinom(y_sup, N, p) - pbinom(y_inf - 1, N, p)

# --- Bootstrap (5000 ricampionamenti), con la funzione di supporto ----
ci_bootstrap(norm_dat, p = 0.05)


## Confronto tra metodi e tra percentili ----

library(ggplot2)

bands <- data.frame(
  stat = c("5° percentile", "mediana"),
  lower = c(ci5$lower, ci50$lower),
  upper = c(ci5$upper, ci50$upper),
  estimate = c(ci5$estimate, ci50$estimate)
)

ggplot(data.frame(score = scores_ic), aes(x = score)) +
  geom_rect(data = bands, aes(xmin = lower, xmax = upper, ymin = -Inf, ymax = Inf, fill = stat),
            inherit.aes = FALSE, alpha = 0.3) +
  geom_histogram(binwidth = 1, boundary = 0, fill = "grey80", colour = "grey45") +
  geom_vline(data = bands, aes(xintercept = estimate, colour = stat), linewidth = 0.9) +
  geom_text(data = bands, aes(x = estimate, y = Inf, colour = stat,
                              label = paste0(stat, "\nIC 95%: ", f1(lower), " - ", f1(upper))),
            vjust = 1.3, hjust = 1.05, size = 3.2, fontface = "italic", lineheight = 0.9) +
  scale_fill_manual(values = c(`5° percentile` = "steelblue", mediana = "grey40"), guide = "none") +
  scale_colour_manual(values = c(`5° percentile` = "steelblue", mediana = "grey20"), guide = "none") +
  scale_x_continuous(breaks = seq(0, 30, 5)) +
  coord_cartesian(xlim = c(8, 30.5)) +
  labs(x = "Punteggio (corretto)", y = "Numero di persone") +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank())


## Intervalli di confidenza e limiti di tolleranza ----

N_cl <- 200
p_cl <- 0.05
r_cl <- 1:N_cl
prob_outer_cl <- pbeta(p_cl, r_cl, N_cl - r_cl + 1)
prob_inner_cl <- pbeta(1 - p_cl, N_cl - r_cl + 1, r_cl)
outer_cl <- max(r_cl[prob_outer_cl >= 0.95])
inner_cl <- min(r_cl[prob_inner_cl >= 0.95])
# posizioni intorno ai due limiti (le stesse della tabella di Capitani e Laiacona)
around_outer_cl <- (outer_cl - 2):(outer_cl + 1)
around_inner_cl <- (inner_cl - 1):(inner_cl + 1)
y_inf_cl <- qbinom(0.025, N_cl, p_cl)
y_sup_cl <- qbinom(0.975, N_cl, p_cl)
f3 <- function(v) formatC(v, format = "f", digits = 3)

# Esempio di Capitani e Laiacona (2017): campione normativo di 200 persone
N <- 200
p <- 0.05
r <- 1:N    # posizione delle osservazioni ordinate

# --- Limiti di tolleranza (calcolo con la distribuzione Beta) ---------
# Probabilità che sotto la r-esima osservazione ci sia AL PIÙ il 5% della popolazione
prob_outer <- pbeta(p, r, N - r + 1)
# limite esterno: l'osservazione più alta con probabilità >= 0.95
outer_rank <- max(r[prob_outer >= 0.95])
outer_rank                                   # 5ª osservazione

# Probabilità che sotto la r-esima osservazione ci sia ALMENO il 5% della popolazione
prob_inner <- pbeta(1 - p, N - r + 1, r)
# limite interno: l'osservazione più bassa con probabilità >= 0.95
inner_rank <- min(r[prob_inner >= 0.95])
inner_rank                                   # 16ª osservazione

# Le probabilità per le posizioni intorno ai due limiti (le stesse
# riportate nella tabella di Capitani e Laiacona): la probabilità
# supera 0.95 fino al limite esterno e a partire dal limite interno
around_outer <- (outer_rank - 2):(outer_rank + 1)   # posizioni 3-6
data.frame(r = around_outer, prob_outer = round(prob_outer[around_outer], 3))
around_inner <- (inner_rank - 1):(inner_rank + 1)   # posizioni 15-17
data.frame(r = around_inner, prob_inner = round(prob_inner[around_inner], 3))

# --- Gli stessi limiti come intervallo di confidenza (binomiale) -----
# Y = numero di osservazioni sotto il vero 5° percentile, Y ~ Bin(N, p)
# P(Y >= r): la r-esima osservazione è sotto il vero 5° percentile
prob_below <- 1 - pbinom(r - 1, N, p)
# P(Y <= r - 1): la r-esima osservazione è sopra il vero 5° percentile
prob_above <- pbinom(r - 1, N, p)

all.equal(prob_outer, prob_below)        # TRUE: stesse probabilità
all.equal(prob_inner, prob_above)        # TRUE: stesse probabilità

max(r[prob_below >= 0.95])               # limite inferiore unilaterale al 95%: 5
min(r[prob_above >= 0.95])               # limite superiore unilaterale al 95%: 16

# --- Confronto con l'intervallo bilaterale al 95% ---------------------
y_inf <- qbinom(0.025, N, p)
y_sup <- qbinom(0.975, N, p)
c(y_inf, y_sup + 1)                      # dalla 4ª alla 17ª osservazione

# --- Intervalli di confidenza: metodo binomiale (qbinom) --------------
# Y = numero di osservazioni sotto il vero 5° percentile, Y ~ Bin(N, p).
# Stesso calcolo del metodo binomiale; cambia solo il livello.
# IC bilaterale al 95%: quantili 0.025 e 0.975 di Y
ci95_pos <- c(qbinom(0.025, N, p), qbinom(0.975, N, p) + 1)
# IC bilaterale al 90% (= due limiti unilaterali al 95%): quantili 0.05 e 0.95
ci90_pos <- c(qbinom(0.05, N, p), qbinom(0.95, N, p) + 1)

# --- Limiti di tolleranza: metodo di Capitani e Laiacona (pbeta) -----
# outer_rank e inner_rank sono stati calcolati nel blocco precedente
# con pbeta(), senza usare la distribuzione binomiale
tol_pos <- c(outer_rank, inner_rank)

# --- Confronto: le posizioni coincidono (è un risultato, non un'ipotesi)
rbind(ci95 = ci95_pos, ci90 = ci90_pos, tolerance = tol_pos)
all(ci90_pos == tol_pos)     # TRUE: stesse posizioni

# --- La figura, su un campione simulato di N persone -----------------
# Le posizioni dipendono solo da N e da p, non dai punteggi
set.seed(2029)
norm_dat <- 30 * rbeta(N, 9, 1.8)
norm_sorted <- sort(norm_dat)

# punteggi corrispondenti alle posizioni
ci95 <- norm_sorted[ci95_pos]
ci90 <- norm_sorted[ci90_pos]
tol <- norm_sorted[tol_pos]

# spazio in basso per la legenda (oma)
par(mar = c(4.5, 4.5, 2.5, 1), oma = c(3, 0, 0, 0), cex.lab = 1.3, cex.axis = 1.2)
x_lim <- c(12, 24)    # coda sinistra della distribuzione
h <- hist(norm_dat, breaks = seq(0, 30, by = 0.5), plot = FALSE)
y_max <- max(h$counts[h$mids < x_lim[2]]) * 1.25
plot(h, col = "grey85", border = "grey55", xlim = x_lim, ylim = c(0, y_max),
     main = "", xlab = "Punteggio", ylab = "Numero di persone")
rug(norm_sorted[1:20])                        # le 20 osservazioni più basse

# intervalli di confidenza: linee verticali
abline(v = ci95, lty = 2, lwd = 2, col = "grey40")
abline(v = ci90, lty = 1, lwd = 2, col = "steelblue")

# limiti di tolleranza: triangoli in cima al grafico, con etichetta
y_top <- par("usr")[4]
points(tol, rep(y_top, 2), pch = 25, cex = 2.2, bg = "black", xpd = TRUE)
text(tol, rep(y_top, 2), labels = c("E", "I"), pos = 3, offset = 0.9,
     xpd = TRUE, cex = 1.1, font = 2)

# Legenda unica, sotto il grafico
par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE)
plot.new()
legend("bottom", ncol = 2, bty = "n", cex = 1,
       lty = c(2, 1, NA), lwd = c(2, 2, NA), pch = c(NA, NA, 25),
       pt.cex = 1.6, pt.bg = "black", col = c("grey40", "steelblue", "black"),
       legend = c("IC bilaterale 95% (4ª e 17ª)",
                  "IC bilaterale 90% (5ª e 16ª)",
                  "limiti di tolleranza (E = esterno, I = interno)"))


# Intervallo di confidenza intorno al rango percentile ----


## Metodo di Clopper-Pearson e varianti ----

N_cr <- 80
m_cr <- 10
k_cr <- 4
x_cr <- m_cr + 0.5 * k_cr
rank_cr <- 100 * x_cr / N_cr
ci_cr <- 100 * binom.test(x_cr, N_cr)$conf.int
lower_cr <- ci_cr[1]
upper_cr <- ci_cr[2]

# Intervalli di credibilità bayesiani (prior di Jeffreys)
cred_cr <- 100 * qbeta(c(0.025, 0.975), 0.5 + x_cr, 0.5 + N_cr - x_cr)
i_cr <- 0:k_cr
mix_cdf_cr <- function(q) mean(pbeta(q, 0.5 + m_cr + i_cr, 0.5 + N_cr - m_cr - i_cr))
cred_mix_cr <- 100 * c(
  uniroot(function(q) mix_cdf_cr(q) - 0.025, c(0, 1), tol = 1e-10)$root,
  uniroot(function(q) mix_cdf_cr(q) - 0.975, c(0, 1), tol = 1e-10)$root)

# Esempio di Crawford et al. (2009)
N <- 80    # numerosità del campione normativo
m <- 10    # persone con un punteggio inferiore a quello della persona da valutare
k <- 4     # persone con lo stesso punteggio

x <- m + 0.5 * k          # "successi" secondo la definizione C
x / N * 100               # rango percentile: 15

# Intervallo di confidenza al 95% (Clopper-Pearson) con binom.test().
# binom.test() accetta solo un numero intero di "successi": con un numero
# dispari di persone con lo stesso punteggio (k), x non è intero e serve
# la procedura di ricerca descritta da Crawford et al. (2009, Appendice A.4)
ci_cp <- binom.test(x, N)$conf.int * 100
round(as.numeric(ci_cp), 2)   # 8.00 e 24.74


## Intervallo di credibilità bayesiano ----

# --- Intervallo di credibilità bayesiano (Crawford et al., 2009) -------
# Prior di Jeffreys Beta(0.5, 0.5): la distribuzione a posteriori è
# Beta(0.5 + x, 0.5 + N - x); i limiti sono i suoi quantili 0.025 e 0.975
cred_jeffreys <- qbeta(c(0.025, 0.975), 0.5 + x, 0.5 + N - x) * 100
round(cred_jeffreys, 2)   # 8.47 e 24.01

# Limiti di Clopper-Pearson scritti come quantili Beta (Lyles et al., 2020):
# coincidono con quelli di binom.test()
cp_beta <- c(qbeta(0.025, x, N - x + 1), qbeta(0.975, x + 1, N - x)) * 100
round(cp_beta, 2)         # 8.00 e 24.74

# --- Versione per i ties: media di k + 1 distribuzioni Beta ------------
# x = m + i, con i = 0, 1, ..., k ugualmente probabili
i <- 0:k
# probabilità cumulata della distribuzione a posteriori (media delle k + 1 Beta)
mixture_cdf <- function(q) mean(pbeta(q, 0.5 + m + i, 0.5 + N - m - i))
# i limiti sono i valori di q in cui questa probabilità vale 0.025 e 0.975;
# uniroot() trova il valore di q che azzera la differenza
lower_mix <- uniroot(function(q) mixture_cdf(q) - 0.025, c(0, 1), tol = 1e-10)$root
upper_mix <- uniroot(function(q) mixture_cdf(q) - 0.975, c(0, 1), tol = 1e-10)$root
round(c(lower_mix, upper_mix) * 100, 2)   # 7.86 e 24.76


# Percentili e ranghi percentili: due facce della stessa medaglia ----

# Stesso esempio di Capitani e Laiacona (N_cl = 200, p_cl = 0.05)
m_df <- 0:N_cl
# limiti unilaterali al 95% di Clopper-Pearson per m "successi" su N_cl
upper_df <- qbeta(0.95, m_df + 1, N_cl - m_df)
lower_df <- qbeta(0.05, m_df, N_cl - m_df + 1)
m_max_df <- max(m_df[upper_df <= p_cl])   # ultimo m con intervallo tutto sotto il 5%
m_min_df <- min(m_df[lower_df >= p_cl])   # primo m con intervallo tutto sopra il 5%

# Esempio di Capitani e Laiacona (2017): campione normativo di 200 persone
N <- 200
p <- 0.05
r <- 1:N    # posizione delle osservazioni ordinate

# --- Limiti di tolleranza (come nella sezione precedente) -------------
outer_rank <- max(r[pbeta(p, r, N - r + 1) >= 0.95])       # 5ª osservazione
inner_rank <- min(r[pbeta(1 - p, N - r + 1, r) >= 0.95])   # 16ª osservazione

# --- Intervallo di Clopper-Pearson intorno al rango percentile -------
# m = persone del campione con un punteggio inferiore a quello della
# persona da valutare (punteggio diverso da tutti quelli del campione)
m <- 0:N
upper_cp <- qbeta(0.95, m + 1, N - m)   # limite superiore unilaterale al 95%
lower_cp <- qbeta(0.05, m, N - m + 1)   # limite inferiore unilaterale al 95%

# Valori intorno ai due limiti di tolleranza
data.frame(m = 3:6, upper_cp = round(upper_cp[3:6 + 1], 4))
data.frame(m = 14:17, lower_cp = round(lower_cp[14:17 + 1], 4))

# Intervallo tutto sotto il 5% se m <= 4, cioè se il punteggio è
# inferiore alla 5ª osservazione ordinata (limite di tolleranza esterno)
max(m[upper_cp <= p]) + 1 == outer_rank    # TRUE

# Intervallo tutto sopra il 5% se m >= 16, cioè se il punteggio è
# superiore alla 16ª osservazione ordinata (limite di tolleranza interno)
min(m[lower_cp >= p]) == inner_rank        # TRUE


## Punteggi z e test t di Crawford e Howell: quando convergono ----

# --- 1. Con le formule -----------------------------------------------
n_grid <- 5:500                 # numerosità del campione normativo
z_obs <- qnorm(0.05)            # -1.645: persona sulla soglia del 5% (p_z = 0.05)

# p unilaterale del test di Crawford e Howell per la stessa persona
p_crawford <- pt(z_obs / sqrt((n_grid + 1) / n_grid), df = n_grid - 1)

# punteggio z corrispondente alla soglia del 5% secondo il test di Crawford e Howell
z_crit_crawford <- qt(0.05, df = n_grid - 1) * sqrt((n_grid + 1) / n_grid)

# Alcuni valori
n_show <- c(5, 10, 20, 30, 50, 100, 200, 300, 500)
round(data.frame(N = n_show,
                 p_z = pnorm(z_obs),
                 p_t = p_crawford[n_grid %in% n_show],
                 z_soglia = z_crit_crawford[n_grid %in% n_show]), 3)

# Prima numerosità con p_t entro 0.005 da p_z (cioè p_t <= 0.055)
n_conv <- n_grid[which(p_crawford <= 0.055)[1]]
n_conv

# --- 2. Con una simulazione ------------------------------------------
# Campione normativo e persona da valutare estratti dalla stessa
# popolazione normale (media 20 e deviazione standard 3, come sopra)
set.seed(2029)
n_sim <- 20000
sample_sizes_crawford <- c(5, 10, 20, 30, 50, 100, 200, 300, 500)

sim_crawford <- t(sapply(sample_sizes_crawford, function(n) {
  below_z <- logical(n_sim)
  below_t <- logical(n_sim)
  for (i in 1:n_sim) {
    norm_dat <- rnorm(n, mean = mu, sd = sigma)   # campione normativo
    new_subj <- rnorm(1, mean = mu, sd = sigma)   # persona della stessa popolazione
    z <- (new_subj - mean(norm_dat)) / sd(norm_dat)
    t_ch <- z / sqrt((n + 1) / n)
    below_z[i] <- pnorm(z) < 0.05                 # sotto la soglia, punti z
    below_t[i] <- pt(t_ch, df = n - 1) < 0.05     # sotto la soglia, Crawford e Howell
  }
  c(N = n, z = mean(below_z), crawford = mean(below_t))
}))

# Proporzione di persone classificate sotto la soglia del 5%,
# accanto al valore previsto dalla formula per i punti z
round(cbind(sim_crawford,
            formula_z = p_crawford[n_grid %in% sample_sizes_crawford]), 3)

# --- 3. La figura ----------------------------------------------------
# spazio in basso per la legenda (oma)
par(mar = c(4.5, 4.5, 1, 1), oma = c(3, 0, 0, 0), cex.lab = 1.3, cex.axis = 1.2)
plot(n_grid, p_crawford, type = "l", lwd = 2, log = "x", xaxt = "n",
     ylim = c(0, 0.11), xlab = "Numerosità del campione normativo (N)",
     ylab = "Probabilità")
axis(1, at = sample_sizes_crawford)
abline(h = 0.05, lwd = 2, lty = 2)
points(sim_crawford[, "N"], sim_crawford[, "z"], pch = 19, cex = 1.4, col = "steelblue")
points(sim_crawford[, "N"], sim_crawford[, "crawford"], pch = 19, cex = 1.4, col = "grey50")

# Legenda unica, sotto il grafico
par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE)
plot.new()
legend("bottom", ncol = 2, bty = "n", cex = 1.1,
       lty = c(1, 2, NA, NA), lwd = c(2, 2, NA, NA), pch = c(NA, NA, 19, 19),
       col = c("black", "black", "steelblue", "grey50"),
       legend = c("formula (z = -1.645)", "0.05",
                  "simulazione: punti z", "simulazione: Crawford e Howell"))

