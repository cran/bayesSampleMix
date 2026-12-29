## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 6, fig.height = 4)

## ----setup--------------------------------------------------------------------
library(bayesSampleMix)

## ----data---------------------------------------------------------------------
d <- simulate_mixture_data("gaussian", n_prob = 150, n_nonprob = 300,
                           contamination = 0.3, beta = c(2, 5),
                           x_shift = 1.5, seed = 2026)
head(d$nonprob)
table(d$nonprob$contaminated)

## ----overlap------------------------------------------------------------------
overlap_diagnostics(d$prob["x1"], d$nonprob["x1"])

## ----fit----------------------------------------------------------------------
fit <- mixture_fit(y ~ x1, prob_data = d$prob, nonprob_data = d$nonprob,
                   family = "gaussian", n_iter = 3000, burnin = 1000, seed = 1)
prob_only <- baseline_fit(y ~ x1, d$prob, n_iter = 2000, burnin = 1000, seed = 1)
pooled <- baseline_fit(y ~ x1, rbind(d$prob, d$nonprob[names(d$prob)]),
                       n_iter = 2000, burnin = 1000, seed = 1)
rbind(truth = c(2, 5), prob_only = coef(prob_only), naive_pooled = coef(pooled),
      mixture = coef(fit))

## ----precision----------------------------------------------------------------
rbind(prob_only = apply(as.matrix(prob_only)[, 1:2], 2, sd),
      mixture = apply(as.matrix(fit)[, 1:2], 2, sd))

## ----summary------------------------------------------------------------------
summary(fit)

## ----scores-------------------------------------------------------------------
s <- filter_scores(fit)
tapply(s, d$nonprob$contaminated, summary)
filter_auc(1 - d$nonprob$contaminated, s)   # known labels: simulation only
plot(fit, type = "scores")

## ----trace, fig.height = 5----------------------------------------------------
plot(fit, type = "trace")

