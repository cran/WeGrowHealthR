## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 7, fig.height = 5, dpi = 80)

## -----------------------------------------------------------------------------
library(WeGrowHealthR)
sim <- wgh_simulate(20000, seed = 2026)
sim

## -----------------------------------------------------------------------------
names(sim)
head(sim$visits)

## -----------------------------------------------------------------------------
head(wgh_targets)
rr <- wgh_resemblance_report(sim)
rr

## ----fig.alt = "Position of each simulated statistic within its acceptable band", fig.height = 6----
plot(rr, base_size = 9)

## -----------------------------------------------------------------------------
s <- wgh_preset("wgh_like")
s$beta_tempo_adiposity
s$beta_tempo_adiposity <- c(Male = 0, Female = 0)     # adiposity no longer changes timing
alt <- wgh_simulate(5000, preset = s, seed = 1)
cor(alt$truth_child$u_adip, alt$truth_child$b_tempo)
cor(sim$truth_child$u_adip, sim$truth_child$b_tempo)

## -----------------------------------------------------------------------------
head(sim$truth_child)

## ----eval = FALSE-------------------------------------------------------------
# boys <- sim$visits[sim$visits$sex == "Male", ]
# fit <- wgh_fit_sitar(boys, df = 5, age_range = c(6, 18))
# eff <- wgh_sitar_effects(fit)
# eff$pid <- eff$id
# wgh_truth_check(eff, sim$truth_child, est_col = "aphv", truth_col = "aphv_true")

## -----------------------------------------------------------------------------
small <- wgh_download(url = NULL, n_children = 500)
attr(small, "provenance")[c("source", "n_children", "seed", "preset", "package_version")]

