# Bayesiansk-linj-r-regression
# ===== UPPGIFT 1a =====
load("/Users/jryzr/Downloads/Data_Moment2.RData")
library(ggplot2)
library(kableExtra)
library(dplyr)

# mtn fördelsedag
set.seed(970120)

# Skapa y
y <- rnorm(n = 50, A, B)

# skala om y
y <- y / 1000

# standardisera respektive variabler
x_std <- scale(X[, 1:4])

# 6. Plocka ut dummyvariablerna
x5 <- X[, 5]
x6 <- X[, 6]

# antalet värdet som ska skapa
N_prior <- 1e4

# mu ~ N(4, 9)
mu_prior <- rnorm(N_prior, mean = 4, sd = 3)

# log(sigma) ~ N(0, 1^2)
log_sigma_prior <- rnorm(N_prior, mean = 0, sd = 1)

# Omvandla till sigma
sigma_prior <- exp(log_sigma_prior)
y_prior <- rnorm(N_prior, mean = mu_prior, sd = sigma_prior)

# skapa plott för y
dens(y_prior,
     xlab = "y (miljoner)",
     main = "Prior predictive for y")

# ===== UPPGIFT 1b =====
# skapa modell
dat1 <- list(y = y)

m1 <- quap(
  alist(
    y ~ dnorm(mu, sigma),
    mu ~ dnorm(4, 3),
    log_sigma ~ dnorm(0, 1),
    sigma <- exp(log_sigma)
  ),
  data = dat1
)

# ta dragning
post1 <- extract.samples(m1, n = 1e4)

# skapa plottar av prior vs posterior för mu
par(mfrow = c(1,2))
dens(mu_prior,
     col = "royalblue",
     xlab = expression(mu),
     main = "Prior för mu")

dens(post1$mu,
     col = "firebrick",
     xlab = expression(mu),
     main = "Posterior för mu")

# Skapa posterior för sigma
sigma_post <- exp(post1$log_sigma)

# prior vs posterior för sigma
par(mfrow = c(1,2))
dens(sigma_prior,
     col = "royalblue",
     xlab = expression(sigma),
     main = "Prior för sigma")

dens(sigma_post,
     col = "firebrick",
     xlab = expression(sigma),
     main = "Posterior för sigma")

# ===== UPPGIFT 1c =====
# (Tabeller skapades manuellt, inget kodblock för tabell 1)

# ===== UPPGIFT 1d =====
# posterior predictive
set.seed(970120)
y_rep <- sim(m1, n = 1e4)
y_rep_flat <- as.vector(y_rep)

# priorfördelningen för y
par(mfrow = c(1,3))
dens(y_prior,
     main = "Prior för y")

# posterior prediktiva fördelningen p(y|y)
dens(y_rep_flat,
     main = "Posterior för y")

# fördelningen för de faktiska värdena på y
dens(y,
     main = "fördelning för y")

# ===== UPPGIFT 1e =====
set.seed(970120)

# uniform prior mu
N_prior2 <- 1e4
mu_prior2 <- runif(N_prior2, min = -20, max = 20)

# uniform prior log_sigma
log_sigma_prior2 <- runif(N_prior2, min = -5, max = 5)
sigma_prior2 <- exp(log_sigma_prior2)

# prior predictive
y_prior2 <- rnorm(N_prior2, mean = mu_prior2, sd = sigma_prior2)

# plotta priorfördelningen
dens(y_prior2,
     col = "purple",
     main = "Priorfördelning för y med uniform prior på mu och ln(sigma)")

# ===== UPPGIFT 1f =====
# include para
n <- length(y)
ybar <- mean(y)
s2 <- var(y)

N_samp <- 1e4

# 1) Sampla sigma^2 från posterior
# (n-1)*s^2/sigma^2 ~ Chi^2_(n-1)
sigma2_samp <- (n - 1) * s2 / rchisq(N_samp, df = n - 1)
sigma_samp <- sqrt(sigma2_samp)

# 2) Sampla mu betingat på sigma^2
mu_samp <- rnorm(N_samp, mean = ybar, sd = sqrt(sigma2_samp / n))

# 3) Plotta posteriorerna
par(mfrow = c(1,2))
dens(mu_samp,
     xlab = "mu", col = "purple", main = "Posterior för mu")
dens(sigma_samp,
     xlab = "sigma", col = "purple", main = "Posterior för sigma")

# ===== UPPGIFT 2a =====
# beräkna korrelationer mellan y och de 4 standardiserade x-variablerna
cors <- sapply(1:4, function(j) cor(y, x_std[, j]))
cors

# utvald förklarande variabel
x <- x_std[, 1]

# skapa modell
dat2 <- list(
  y = y,
  x = x
)

m2 <- quap(
  alist(
    y ~ dnorm(mu, sigma),
    mu <- a + b * x,
    a ~ dnorm(4, 3),
    b ~ dnorm(0, 3),
    log_sigma ~ dnorm(0, 1),
    sigma <- exp(log_sigma)
  ),
  data = dat2
)

# posteriorsannolikhet
post2 <- extract.samples(m2, n = 1e4)
prob_b_pos <- mean(post2$b > 0)
prob_b_pos

# ===== UPPGIFT 2b =====
# skapa grid
x_seq <- seq(from = min(x), to = max(x), length.out = 1e4)

# för linjen och skugga
mu_linje <- sapply(x_seq, function(z) post2$a + post2$b * z)
mu_PI <- apply(mu_linje, 2, PI, prob = 0.909)

# plottar
plot(x, y,
     col = "purple",
     main = "90.9 %-iga kredibilitetsintervall för mu")

# medelvärdet av mu(x) vid varje x_seq
lines(x_seq, apply(mu_linje, 2, mean))

# skuggan för 90.9-procentiga intervallet
shade(mu_PI, x_seq)

# ===== UPPGIFT 2c =====
# sigma dragning
sigma_post2 <- exp(post2$log_sigma)

# y_pred funktion
y_pred <- sapply(
  x_seq,
  function(z) rnorm(
    n = length(post2$a),
    mean = post2$a + post2$b * z,
    sd = sigma_post2
  )
)

# för skugga
y_PI <- apply(y_pred, 2, PI, prob = 0.952)

plot(x, y, col = "purple",
     main = "95.2%-iga prediktionsintervall för y")

# för linjen
lines(x_seq, apply(mu_linje, 2, mean))

# skugga
shade(y_PI, x_seq)

# ===== UPPGIFT 2d =====
# bygga funktion
bayes_R2 <- function(model, data, n = 1000) {
  
  # posterior dragningar
  post <- extract.samples(model, n = n)
  
  # Bygg upp mu_tj för varje dragning j och observation t
  mu_mat <- sapply(data$x, function(z) post$a + post$b * z)
  
  # Var_t(mu_tj) för varje dragning j
  var_mu <- apply(mu_mat, 1, var)
  
  # sigma för varje dragning
  sigma <- exp(post$log_sigma)
  sigma2 <- sigma^2
  
  # beräkna R_j
  R2 <- var_mu / (var_mu + sigma2)
  
  return(R2)
}

R2_m2 <- bayes_R2(m2, dat2, n = 1000)

# Plotta posteriorfördelningen för R
dens(R2_m2,
     col = "purple",
     main = "posteriorfördelningen för förklaringsgrad")

# ===== UPPGIFT 3a =====
# skap modellen
dat3 <- list(
  y = y,
  x1 = x_std[, 1],
  x2 = x_std[, 2],
  x3 = x_std[, 3],
  x4 = x_std[, 4],
  x5 = x5,
  x6 = x6
)

m3 <- quap(
  alist(
    y ~ dnorm(mu, sigma),
    mu <- inter +
      beta_1 * x1 +
      beta_2 * x2 +
      beta_3 * x3 +
      beta_4 * x4 +
      beta_5 * x5 +
      beta_6 * x6,
    
    inter ~ dnorm(4, 3),
    beta_1 ~ dnorm(0, 3),
    beta_2 ~ dnorm(0, 3),
    beta_3 ~ dnorm(0, 3),
    beta_4 ~ dnorm(0, 3),
    beta_5 ~ dnorm(0, 3),
    beta_6 ~ dnorm(0, 3),
    log_sigma ~ dnorm(0, 1),
    sigma <- exp(log_sigma)
  ),
  data = dat3
)

# posterior dragging
post3 <- extract.samples(m3, n = 1e4)

# ta fram sannolikhet för parametrar
prob_pos <- c(
  mean(post3$beta_1 > 0),
  mean(post3$beta_2 > 0),
  mean(post3$beta_3 > 0),
  mean(post3$beta_4 > 0),
  mean(post3$beta_5 > 0),
  mean(post3$beta_6 > 0)
)

# beräkna odds
odds_pos <- prob_pos / (1 - prob_pos)

tab_3a <- data.frame(
  beta = paste0("beta_", 1:6),
  probPos = prob_pos,
  oddsPos = odds_pos
)

# skapa tabell
tab_3a %>%
  kable() %>%
  kable_styling("striped")

# ===== UPPGIFT 3b =====
# 90.9%-iga kredibilitetsintervall för alla parametrar
precis_3b <- precis(m3, prob = 0.909)
precis_3b

# ===== UPPGIFT 3c =====
set.seed(970120)

# simulera nya dataset från modellen
N_samp <- 1000
y_sim <- sim(m3, data = dat3, n = N_samp)

# max-värdet varje simulerat dataset
y_max <- apply(y_sim, 1, max)

# observerat maxvärde
y_max_obs <- max(y)
y_max_obs

# plotta för ymax
dens(y_max,
     col = "purple",
     main = "posterior predictive fördelningen för ymax,j")

