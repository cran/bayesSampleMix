## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 6, fig.height = 4)

## ----setup--------------------------------------------------------------------
library(bayesSampleMix)

## ----data---------------------------------------------------------------------
d <- simulate_mixture_data("gaussian", n_prob = 100, n_nonprob = 200,
                           contamination = 0.5, beta = c(2, 5),
                           bad_beta = c(-50, 0), x_shift = 10, seed = 123)
plot(y ~ x1, data = d$nonprob, col = ifelse(contaminated == 1, "firebrick", "grey40"),
     pch = 19, cex = 0.6, main = "NP sample (red = contaminated)")
points(y ~ x1, data = d$prob, col = "steelblue", pch = 3, cex = 0.6)

## ----fits---------------------------------------------------------------------
fits <- lapply(c(M0 = "M0", Mjoint = "Mjoint", M1 = "M1"), function(m)
  mixture_fit(y ~ x1, d$prob, d$nonprob, model = m,
              n_iter = 2000, burnin = 1000, seed = 1))
pooled <- baseline_fit(y ~ x1, rbind(d$prob, d$nonprob[names(d$prob)]),
                       n_iter = 2000, burnin = 1000, seed = 1)
rbind(truth = c(2, 5), naive_pooled = coef(pooled), t(sapply(fits, coef)))
sapply(fits, contamination)

## ----scores-------------------------------------------------------------------
s <- filter_scores(fits$Mjoint)
range(s[d$nonprob$contaminated == 1])
range(s[d$nonprob$contaminated == 0])
plot(fits$Mjoint, type = "contamination")

## ----realized-----------------------------------------------------------------
summary(fits$Mjoint)$contamination

## ----leverage-----------------------------------------------------------------
d2 <- simulate_mixture_data("gaussian", n_prob = 150, n_nonprob = 300,
                            contamination = 0.3, beta = c(2, 5),
                            bad_beta = c(4, 3), x_shift = 2, seed = 7)
f0 <- mixture_fit(y ~ x1, d2$prob, d2$nonprob, model = "M0",
                  n_iter = 2000, burnin = 1000, seed = 1)
fj <- mixture_fit(y ~ x1, d2$prob, d2$nonprob, model = "Mjoint",
                  n_iter = 2000, burnin = 1000, seed = 1)
labels <- 1 - d2$nonprob$contaminated
c(M0 = filter_auc(labels, filter_scores(f0)),
  Mjoint = filter_auc(labels, filter_scores(fj)))
rbind(truth = c(2, 5), M0 = coef(f0), Mjoint = coef(fj))

