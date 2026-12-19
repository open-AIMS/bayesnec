# Build the daphnia_reproduction dataset: total offspring and days alive of
# each of the 60 Daphnia magna of Manar et al. (2009), from the chlordan data of
# the morse package. Documented in R/data.R. Run from the package source root.
#
# The values are taken from morse 3.3.1, the last release licensed GPL (>= 2).
# They are unchanged in 3.6.1, which is MIT. Do not take them from morseDR,
# which is GPL (>= 3) and so cannot be distributed with a GPL-2 package.

tarball <- "ignore/morse/morse_3.3.1.tar.gz"
if (!file.exists(tarball)) {
  dir.create(dirname(tarball), recursive = TRUE, showWarnings = FALSE)
  utils::download.file(paste0("https://cran.r-project.org/src/contrib/",
                              "Archive/morse/morse_3.3.1.tar.gz"),
                       tarball, mode = "wb")
}
exdir <- tempfile("morse")
utils::untar(tarball, files = "morse/data/chlordan.rda", exdir = exdir)
source_env <- new.env()
load(file.path(exdir, "morse/data/chlordan.rda"), envir = source_env)
chlordan <- as.data.frame(source_env$chlordan)

stopifnot(
  nrow(chlordan) == 1320,
  # 60 daphnids, each at one concentration, each recorded on days 0 to 21
  length(unique(chlordan$replicate)) == 60,
  all(tapply(chlordan$conc, chlordan$replicate, function(z) length(unique(z))) == 1),
  all(table(chlordan$replicate) == 22),
  # one daphnid per replicate, alive at the start, with no offspring at day 0
  all(chlordan$Nsurv %in% c(0, 1)),
  all(chlordan$Nsurv[chlordan$time == 0] == 1),
  all(chlordan$Nrepro[chlordan$time == 0] == 0)
)

chlordan <- chlordan[order(chlordan$replicate, chlordan$time), ]

# Days alive is the integral of the survival record by the trapezoidal rule, so
# a daphnid found dead at a census is taken to have died halfway through the
# interval before it (Delignette-Muller et al. 2014). Offspring include those
# released in the interval in which the parent died.
per_daphnid <- function(r) {
  stopifnot(!any(diff(r$Nsurv) > 0),
            !any(r$Nrepro[-1] > 0 & utils::head(r$Nsurv, -1) == 0))
  data.frame(
    conc = r$conc[1],
    replicate = as.integer(r$replicate[1]),
    offspring = as.integer(sum(r$Nrepro)),
    days_alive = sum((utils::head(r$Nsurv, -1) + utils::tail(r$Nsurv, -1)) /
                       2 * diff(r$time))
  )
}
daphnia_reproduction <- do.call(rbind, lapply(split(chlordan,
                                                    chlordan$replicate),
                                              per_daphnid))
daphnia_reproduction <- daphnia_reproduction[
  order(daphnia_reproduction$conc, daphnia_reproduction$replicate), ]
rownames(daphnia_reproduction) <- NULL

stopifnot(
  nrow(daphnia_reproduction) == 60,
  identical(sort(unique(daphnia_reproduction$conc)),
            c(0, 0.18, 0.73, 1.82, 2.9, 7)),
  all(table(daphnia_reproduction$conc) == 10),
  is.double(daphnia_reproduction$conc),
  min(daphnia_reproduction$days_alive) == 2.5,
  max(daphnia_reproduction$days_alive) == 21,
  sum(daphnia_reproduction$days_alive == 21) == 42
)

print(aggregate(cbind(offspring, days_alive) ~ conc, daphnia_reproduction,
                function(z) round(mean(z), 1)))

path <- "data/daphnia_reproduction.rda"
save(daphnia_reproduction, file = path, version = 3)
tools::resaveRdaFiles(path, compress = "auto", version = 3)
print(tools::checkRdaFiles(path))
