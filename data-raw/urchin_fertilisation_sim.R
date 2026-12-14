# Build urchin_fertilisation_sim: counts of fertilised sea urchin eggs
# simulated on the design of the Stomopneustes variolaris fertilisation test of
# Negri et al. (2021). Documented in R/data.R. Run from the package source root.
#
# The design and the parameters are written out below; the script reads no
# observation of the test. The parameters are the posterior medians of
# ecxwb1p3 fitted to the test's data with the beta-binomial family and the
# control at its coded 0.1:
# suc | trials(tot) ~ crf(log(tah), model = "ecxwb1p3").

# Nominal concentration (per cent WAF), measured concentration (ug/L TAH, the
# control coded as 0.1, as in the test's workbook) and the number of vials, each
# of 100 eggs.
design <- data.frame(
  nominal = c(0, 0.2, 0.4, 0.8, 1.6, 3.125, 6.25, 12.5, 25, 50, 100),
  tah = c(0.1, 15.9, 31.8, 63.7, 127, 249, 498, 995, 1991, 3981, 7962),
  vials = c(12L, rep(8L, 10))
)
eggs <- 100L

# ec50 is on the log(tah) scale; phi is the beta-binomial precision.
pars <- c(top = 0.96119, beta = 0.36475, ec50 = 7.7029, phi = 60.015)

ecxwb1p3 <- function(x, top, beta, ec50) {
  top * exp(-exp(exp(beta) * (x - ec50)))
}

urchin_fertilisation_sim <- design[rep(seq_len(nrow(design)), design$vials),
                                   c("nominal", "tah")]
urchin_fertilisation_sim$rep <- sequence(design$vials)
mu <- ecxwb1p3(log(urchin_fertilisation_sim$tah), pars[["top"]],
               pars[["beta"]], pars[["ec50"]])

set.seed(333, kind = "Mersenne-Twister", normal.kind = "Inversion",
         sample.kind = "Rejection")
urchin_fertilisation_sim$suc <- as.integer(
  brms::rbeta_binomial(nrow(urchin_fertilisation_sim), size = eggs, mu = mu,
                       phi = pars[["phi"]])
)
urchin_fertilisation_sim$tot <- eggs
urchin_fertilisation_sim$prop <- urchin_fertilisation_sim$suc /
  urchin_fertilisation_sim$tot
rownames(urchin_fertilisation_sim) <- NULL

# The counts are drawn at the coded control concentration of 0.1; the dataset
# records the control as 0.
urchin_fertilisation_sim$tah[urchin_fertilisation_sim$tah == 0.1] <- 0

stopifnot(nrow(urchin_fertilisation_sim) == 92,
          sum(urchin_fertilisation_sim$tah == 0) == 12,
          all(urchin_fertilisation_sim$suc <= urchin_fertilisation_sim$tot))

# Pooled Pearson dispersion: within each concentration, the squared Pearson
# residuals about the pooled proportion, summed over concentrations and divided
# by the pooled degrees of freedom. A concentration with no fertilised egg, or
# none unfertilised, has no residual variation and is left out of both.
pooled_pearson <- function(suc, tot, group) {
  parts <- lapply(split(data.frame(suc, tot), group), function(d) {
    p <- sum(d$suc) / sum(d$tot)
    if (p == 0 || p == 1) return(c(chisq = 0, df = 0))
    c(chisq = sum((d$suc - d$tot * p)^2 / (d$tot * p * (1 - p))),
      df = nrow(d) - 1)
  })
  total <- Reduce(`+`, parts)
  c(dispersion = total[["chisq"]] / total[["df"]], df = total[["df"]])
}
print(with(urchin_fertilisation_sim, pooled_pearson(suc, tot, tah)))

path <- "data/urchin_fertilisation_sim.rda"
save(urchin_fertilisation_sim, file = path, version = 3)
tools::resaveRdaFiles(path, compress = "auto", version = 3)
print(tools::checkRdaFiles(path))
