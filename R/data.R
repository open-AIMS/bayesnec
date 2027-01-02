#' Example data of non-linear decay
#'
#' A simulated dataset containing a series of response
#' measurements as a function of a concentration axis.
#' Data simulated by Diego Barneche.
#'
#' @format A data frame with 100 rows and two variables:
#' \itemize{
#'    \item x: Concentration (predictor) axis.
#'    \item y: Response.
#' }
#' @name nec_data
#' @docType data
NULL

#' Example bayesmanecfit object
#'
#' @format An object of class \code{\link{bayesmanecfit}}, used in examples
#' and tests so that they need not fit a model. It was fitted by
#' \code{\link{bnec}} to the logit-transformed response of
#' \code{\link{nec_data}}, with the equations \code{nec4param} and
#' \code{ecx4param}. Each of two chains ran 500 warmup iterations and 1200
#' post-warmup iterations, with seed 10. The number of draws is kept small to
#' limit the size of the package, and both equations pass
#' \code{\link{screen_models}} at its defaults.
#'
#' @source Code used to generate these models can be downloaded from \url{https://github.com/open-AIMS/bayesnec/blob/master/data-raw/manec_example.R}
#'
#' @name manec_example
#' @docType data
NULL

#' Herbicide phytotoxicity data
#'
#' Effective quantum yield of photosystem II in the symbiotic dinoflagellates
#' of the coral \emph{Seriatopora hystrix}, after a 10-hour exposure to one of
#' seven photosystem II herbicides, from Jones and Kerswell (2003).
#'
#' Fragments of \emph{S. hystrix} 1–2 cm long were exposed in static 24-hour
#' tests, in 200 mL of filtered seawater at 25 °C under low artificial light,
#' with acetone as the carrier. Effective quantum yield
#' (\eqn{\Delta F / F_m'}{DeltaF/Fm'}), which Jones and Kerswell (2003) call
#' the maximum effective quantum yield, was measured with a DIVING-PAM
#' fluorometer (Walz) on the illuminated fragments at the end of the 10-hour
#' light period. These are the readings summarised in Figure 1 of the paper.
#' The tests also recorded the maximum quantum yield of dark-adapted fragments
#' (\eqn{F_v / F_m}{Fv/Fm}) at 24 hours, which is not included. Despite its
#' name, the column \code{fvfm} contains the effective quantum yield.
#'
#' The herbicides are Irgarol 1051, diuron, ametryn, hexazinone, atrazine,
#' simazine and tebuthiuron. The paper also tested ioxynil, which is omitted
#' because yield at its highest concentration, 1000 \eqn{\mu}{u}g/L, was still
#' 95 per cent of the control. Each herbicide was tested at a control and at
#' five to eight concentrations, from 0.3 \eqn{\mu}{u}g/L (1 \eqn{\mu}{u}g/L
#' for atrazine and 3 \eqn{\mu}{u}g/L for simazine) up to between 30 and 1000
#' \eqn{\mu}{u}g/L. Three replicate containers of four fragments were used at
#' each concentration, giving 12 readings, except for hexazinone, with 11
#' readings in the control and five at 100 \eqn{\mu}{u}g/L. The container is
#' not recorded.
#'
#' The control (seawater with the carrier and no herbicide) is stored as a
#' concentration of 0.1 \eqn{\mu}{u}g/L, not 0, which is where the paper plots
#' the control on the logarithmic axis of its Figure 1. No fragment was exposed
#' to 0.1 \eqn{\mu}{u}g/L. On a log scale this value places the control a
#' factor of three below the lowest concentration of five of the herbicides, a
#' factor of 10 below that of atrazine and a factor of 30 below that of
#' simazine, so the distance between the control and the lowest concentration
#' is set by the stored value and not by the design. For Irgarol 1051, ametryn
#' and diuron, mean yield at 0.3 \eqn{\mu}{u}g/L was already 8.5–26 per cent
#' below the control, so a no-effect concentration or a low ECx estimated on a
#' log scale is between the control and 0.3 \eqn{\mu}{u}g/L and depends on the
#' value stored for the control. The default priors on \code{nec} and
#' \code{ec50} are also bounded below by the lowest value of the predictor. To
#' treat the control differently, set \code{concentration} to 0 where it is 0.1
#' before applying the chosen treatment.
#'
#' Twenty-three readings of \code{fvfm} are 0. Each is a yield below the
#' recording step of 0.01 that was rounded down (see \emph{Zeros from rounding}
#' in the article
#' \href{https://open-aims.github.io/bayesnec/articles/example6.html#zeros-from-rounding}{\emph{Hurdle
#' and zero-inflated concentration–response models}}).
#'
#' @name herbicide
#' @docType data
#' @format A \code{data.frame} with 580 rows and three columns:
#' \describe{
#'   \item{herbicide}{The herbicide, in lower case (chr). \code{"irgarol"} is
#'     Irgarol 1051.}
#'   \item{concentration}{The herbicide concentration in \eqn{\mu}{u}g/L (dbl).
#'     The control is stored as 0.1.}
#'   \item{fvfm}{Effective quantum yield of photosystem II,
#'     \eqn{\Delta F / F_m'}{DeltaF/Fm'} (dbl), a proportion recorded to two
#'     decimal places.}
#' }
#' @keywords datasets
#' @examples
#' head(herbicide)
#'
#' @references
#' Jones RJ, Kerswell AP (2003) Phytotoxicity of Photosystem II (PSII)
#' herbicides to coral. Marine Ecology Progress Series, 261: 149–159.
#' doi: 10.3354/meps261149.
#'
NULL

#' Chronic snail toxicity data with mortality
#'
#' Growth and survival of the tropical marine snail \emph{Nassarius dorsatus}
#' in four chronic toxicity tests, with one row for each snail that entered
#' the experiment. The tests followed the method of Trenfield et al. (2016),
#' but the data are not from that publication. Unpublished data from the
#' Australian Institute of Marine Science.
#'
#' Exposure both reduced growth in the snails that survived and killed others.
#' The data are used to demonstrate \code{\link{factorised_hurdle}} fits in the
#' article
#' \href{https://open-aims.github.io/bayesnec/articles/example6.html}{\emph{Hurdle
#' and zero-inflated concentration–response models}}.
#'
#' A snail that died has \code{alive = 0} and \code{growth = 0}. The source
#' records did not code deaths in that way. Each death appeared there in one of
#' four forms: a sentinel value far below the real data, a blank position in a
#' row of the file, a row missing from a treatment that ran, or a treatment
#' missing from the file because no snail in it survived. The column
#' \code{record} gives the form of each death.
#'
#' Growth is given as measured, including four slightly negative values among
#' the survivors. The assay is destructive, so the growth of each snail is
#' calculated from the mean size of a baseline sample, not from its own
#' starting size, and the error in that baseline can make the growth of a
#' strongly affected snail negative. The negative values are not set to zero,
#' and a fit with a \code{Gamma} likelihood must handle them explicitly. The
#' same article discusses setting such values to zero, under
#' \emph{Zeros from flooring}.
#'
#' Contaminant B caused the highest mortality: 63 of its 284 snails survived,
#' none of them at a dose above 0.1, the third of its 13 exposure
#' concentrations. The treatments above 0.1 are absent from the source records,
#' and are reinstated here at the doses tested for contaminant C. An analysis
#' of the survivors alone would therefore include only four of the 14 doses of
#' contaminant B, the control among them.
#'
#' The source file lists the snails of each treatment in rows of up to seven,
#' labelled as tanks. The snails were mixed before they were recorded, so a row
#' is not the tank a snail was held in. Summing the snails in each row gives
#' valid binomial counts, but the data contain no information about variation
#' between tanks, and a group-level term on \code{tank} does not describe the
#' design.
#'
#' The contaminants are anonymised and the dose units are not stated. Dose
#' values are the tested nominal concentrations on an undisclosed scale, so
#' their relative spacing – and therefore every toxicity estimate derived
#' from them – is preserved.
#'
#' The columns are as follows:
#'
#' \describe{
#' \item{contaminant}{The test, anonymised as A–D (fct).}
#' \item{dose}{Nominal exposure concentration, undisclosed units (dbl).}
#' \item{tank}{Row of the source file within a treatment, unique within
#'   contaminant (chr). It does not identify the tank a snail was held in.}
#' \item{alive}{1 if the snail survived and was measured, 0 if it died (int).}
#' \item{growth}{Growth over the exposure, 0 for snails that died (dbl).}
#' \item{record}{How this snail's fate was established (fct), one of
#'   \code{"measured"}, \code{"sentinel_code"}, \code{"blank_rep"},
#'   \code{"absent_tank"} or \code{"absent_dose"}. The last two are snails that
#'   do not appear in the source records at all (a missing row, or a missing
#'   treatment) and were reinstated from the test design.}
#' }
#'
#' Between 79% and 95% of the deaths in each test are of the two
#' \code{"absent_"} kinds, so most of the mortality was reinstated from the
#' test design. \code{record} allows a fit to be repeated without the
#' reinstated rows. The article named above describes the effect of omitting
#' them, under \emph{Deaths recorded by omission}.
#'
#' @source Unpublished data from the Australian Institute of Marine Science,
#' licensed under Creative Commons Attribution 4.0 International (CC BY 4.0,
#' \url{https://creativecommons.org/licenses/by/4.0/}) for distribution with
#' this package.
#'
#' @name nassarius
#' @docType data
#' @format An object of class `data.frame` with 1208 rows and six columns.
#' @keywords datasets
#' @examples
#' head(nassarius)
#' with(nassarius, table(contaminant, alive))
#'
#' @references
#' Trenfield MA, van Dam JW, Harford AJ, Parry D, Streten C, Gibb K,
#' van Dam RA (2016) A chronic toxicity test for the tropical marine snail
#' Nassarius dorsatus to assess the toxicity of copper, aluminium, gallium,
#' and molybdenum. Environmental Toxicology and Chemistry, 35(7): 1788–1795.
#' doi: 10.1002/etc.3331.
#'
NULL

#' Marine microalgal growth inhibition data with censored cell counts
#'
#' Final cell density and average specific growth rate for two marine
#' microalgae, each exposed to two contaminants, from four growth inhibition
#' tests. The species are the symbiotic dinoflagellate
#' \emph{Cladocopium proliferum} (\code{"c_proliferum"}) and the cryptophyte
#' \emph{Rhodomonas salina} (\code{"r_salina"}). Each test ran a dilution
#' series with five replicate cultures at each exposure concentration, and 20
#' (contaminant A) or 10 (contaminant B) unexposed control cultures. The tests
#' followed the methods of Thomas et al. (2020) for \emph{R. salina} and
#' Marzonie et al. (2021) for \emph{C. proliferum}. Those papers are cited for
#' the methods only, and the data are not from either of them.
#'
#' The four tests are the worked case studies of the article
#' \href{https://open-aims.github.io/bayesnec/articles/example7.html}{\emph{Modelling
#' growth data and other potentially negative response values}}, which
#' compares treatments of negative growth rates and of counts below the
#' counting resolution.
#'
#' Cell density is counted to a resolution of 10, so a recorded density of
#' \code{0} means fewer than 10 cells, not no cells. The growth rate of such a
#' culture is below the rate implied by a density of 10, and can be treated as
#' left-censored at that rate.
#'
#' Where density was recorded as \code{0}, the source set the growth rate to
#' \code{0}, and \code{sgr_source} marks these values as
#' \code{"substituted"}. A growth rate of \code{0} means no change in density,
#' and it is above every negative growth rate measured in the same test, so a
#' culture that was lost entirely is recorded as less affected than one that
#' declined. The values are given as supplied, and the article cited above
#' replaces them with the growth rate implied by a density of 10.
#'
#' \emph{C. proliferum} divides more slowly than \emph{R. salina}, and the two
#' were exposed for 7 and 3 days respectively. Over the exposure, mean control
#' density increased about 2–3-fold for \emph{C. proliferum} and about
#' 17–73-fold for \emph{R. salina}, and mean control growth rates differ by
#' roughly an order of magnitude between the species. Only \emph{R. salina}
#' fell below the counting resolution, in 16 of its 85 cultures under
#' contaminant A and 4 of its 70 under contaminant B.
#'
#' Wherever a density was measured, the growth rate satisfies
#' \code{sgr = (log(density) - log(density_initial)) / days}. The relation is
#' exact for contaminant A. For contaminant B the source rounded growth rates
#' to three decimal places, and the relation holds to within 0.001.
#' \code{density_initial} and \code{days} are supplied so that growth rates
#' can be recalculated and the censoring bound derived.
#'
#' The contaminants are anonymised and the exposure units are not stated. Dose
#' values are the tested nominal concentrations on an undisclosed scale, so
#' their relative spacing – and therefore every toxicity estimate derived
#' from them – is preserved. The two contaminants are on different undisclosed
#' scales, so their dose values cannot be compared with each other.
#'
#' The columns are as follows:
#'
#' \describe{
#' \item{species}{Test species (fct), \code{"c_proliferum"}
#'   (\emph{Cladocopium proliferum}) or \code{"r_salina"}
#'   (\emph{Rhodomonas salina}).}
#' \item{contaminant}{The contaminant, anonymised as A or B (fct).}
#' \item{dose}{Nominal exposure concentration, undisclosed units; 14 levels
#'   including the control for contaminant A, 13 for contaminant B (dbl).}
#' \item{dose_measured}{Measured exposure concentration, undisclosed units.
#'   Recorded for contaminant B only; \code{NA} throughout contaminant A
#'   (dbl).}
#' \item{density}{Final cell density, counted to a resolution of 10. A
#'   \code{0} means the count fell below that resolution (int).}
#' \item{sgr}{Average specific growth rate per day, as supplied, with a
#'   substituted \code{0} wherever \code{density} is \code{0} (dbl).}
#' \item{sgr_source}{How \code{sgr} arose (fct), either \code{"measured"} or
#'   \code{"substituted"}.}
#' \item{days}{Exposure duration in days (int).}
#' \item{density_initial}{Cell density at the start of the exposure (dbl).}
#' }
#'
#' @source Unpublished data from the Australian Institute of Marine Science,
#' licensed under Creative Commons Attribution 4.0 International (CC BY 4.0,
#' \url{https://creativecommons.org/licenses/by/4.0/}) for distribution with
#' this package.
#'
#' @name alga
#' @docType data
#' @format An object of class `data.frame` with 310 rows and nine columns.
#' @keywords datasets
#' @examples
#' head(alga)
#' with(alga, table(species, contaminant, sgr_source))
#'
#' @references
#' Marzonie M, Flores F, Sadoun N, Thomas MC, Valada-Mennuni A, Kaserzon S,
#' Mueller JF, Negri AP (2021) Toxicity thresholds of nine herbicides to coral
#' symbionts (Symbiodiniaceae). Scientific Reports, 11: 21636.
#' doi: 10.1038/s41598-021-00921-3.
#'
#' Thomas MC, Flores F, Kaserzon S, Fisher R, Negri AP (2020) Toxicity of ten
#' herbicides to the tropical marine microalgae \emph{Rhodomonas salina}.
#' Scientific Reports, 10: 7612. doi: 10.1038/s41598-020-64116-y.
#'
NULL

#' Bioluminescent bacterial toxicity data with floored luminescence readings
#'
#' Raw luminescence of the marine bacterium Lum-31 exposed to dissolved copper
#' or zinc, from the acute toxicity tests of Luter et al. (2025). The assay
#' measures the light emitted by a bacterial suspension in a microplate well.
#' Light output falls as the cells are inhibited, so luminescence is the
#' response and no separate endpoint is scored. The analysis code accompanying
#' the paper is at \url{https://github.com/open-AIMS/Lum31-tox-assays}.
#'
#' The data are used to demonstrate group-level terms in the article
#' \href{https://open-aims.github.io/bayesnec/articles/example8.html}{\emph{Grouping
#' and factor covariates}}.
#' Replication is at three nested scales: four wells at each concentration on
#' a plate (\code{conc_group}), 33 plates each with a complete dilution series
#' (\code{plate}), and two toxicants each read at two exposure times. The data
#' therefore support a group-level term within a concentration, one spanning
#' concentrations, and a factor covariate.
#'
#' The tests were run in five dated batches, each with two to five plates of
#' each toxicant. Each plate is a complete test: 11 measured concentrations,
#' with four replicate wells at each, read at 15 and 30 minutes. Each row of
#' the dataset is one well at one exposure time, and \code{well} identifies the
#' physical well, so the two rows with the same \code{well} level are two
#' readings of the same suspension.
#'
#' Concentrations are measured dissolved metal, not nominal, and each batch was
#' dosed and assayed separately, so the concentrations differ between batches.
#' The dataset has 53 distinct copper concentrations and 54 zinc
#' concentrations, but only 11 on any one plate, so plates cannot be compared
#' at matching concentrations.
#'
#' Readings were blank-corrected against wells of artificial seawater, so a
#' well emitting less light than the blank gave a negative value. The source
#' records replaced such values by zero, and 386 of the 2904 readings are zero
#' for that reason; one further reading was not replaced and is recorded as
#' \code{-123}. \code{rlu} contains every reading as recorded, including that
#' negative value. A zero is therefore a negative reading set to zero, not an
#' absence of light, and \code{censoring} and \code{rlu_cens} treat such
#' readings as left-censored.
#'
#' These two columns give the censored response in the form
#' \code{\link[brms]{brm}} expects, \code{rlu_cens | cens(censoring)}. A
#' \code{Gamma} likelihood requires a strictly positive response, so the
#' censoring bound cannot be zero. The bound is the smallest positive reading
#' on the same plate, over both exposure times. It is set for each plate
#' because the plate reader applies an auto-scale gain adjustment, and the two
#' exposure times of one plate share a gain setting. No detection limit is
#' recorded for the
#' instrument, so the bound is inferred from the readings. Estimates depend
#' more on it where more readings are at the floor: 28 per cent of the copper
#' readings at 30 minutes are zero or negative, against 0.9 per cent of the
#' zinc readings at 15 minutes.
#'
#' Because of the auto-scale gain, absolute luminescence is not comparable
#' between plates: median control luminescence differs up to 2.8-fold between
#' plates read on the same day. The article
#' \href{https://open-aims.github.io/bayesnec/articles/example8.html}{\emph{Grouping
#' and factor covariates}}
#' compares the published analysis, which divides each plate by the median of
#' its four control wells, with a group-level term on the control parameter.
#'
#' The columns are as follows:
#'
#' \describe{
#' \item{toxicant}{The metal tested (fct), \code{"Cu"} or \code{"Zn"}.}
#' \item{batch}{Date of the batch of assays (fct), five levels.}
#' \item{plate}{Plate identifier, unique across the dataset (fct), 16 copper
#'   plates and 17 zinc. Plate labels repeat between batches in the source
#'   workbooks, so the level combines toxicant, batch and plate label.}
#' \item{conc_group}{The four wells at one concentration on one plate (fct),
#'   numbered in ascending concentration within the plate. Each level is at a
#'   single concentration, so it has no concentration–response curve of its
#'   own. Under the default \code{loo_controls} of \code{\link{bnec}}, the
#'   model weights of a set fitted with a term on \code{conc_group} are
#'   calculated by leaving out one level at a time.}
#' \item{well}{Replicate well identifier, unique within plate (fct). Each level
#'   appears twice, once per exposure time. Within one toxicant-by-exposure-time
#'   subset a level has a single observation, so a group-level term on
#'   \code{well} there is an observation-level term, not a grouping.}
#' \item{minutes}{Exposure time in minutes at which the plate was read (int),
#'   15 or 30. The source workbooks also include a 5 minute reading, which the
#'   published analysis did not use and which is not included here.}
#' \item{conc}{Measured dissolved metal concentration in mg/L (dbl).}
#' \item{rlu}{Raw luminescence in relative light units, as recorded (dbl).
#'   Zero where a blank-corrected negative was replaced by zero, and
#'   \code{-123} in the one case where it was not.}
#' \item{censoring}{Censoring indicator (chr), \code{"left"} where \code{rlu}
#'   is zero or negative and \code{"none"} otherwise.}
#' \item{rlu_cens}{\code{rlu}, with every non-positive reading replaced by the
#'   smallest positive reading on the same plate (dbl). Strictly positive
#'   throughout, and the response to fit with \code{censoring}.}
#' }
#'
#' @source Australian Institute of Marine Science (2025) A bioluminescent
#' bacterial toxicity assay for tropical marine environments. AIMS data record,
#' \url{https://apps.aims.gov.au/metadata/view/6aae0b3b-fe15-47cc-9a11-9fb669479f61}.
#' The data are licensed under Creative Commons Attribution 3.0 Australia
#' (CC BY 3.0 AU, \url{https://creativecommons.org/licenses/by/3.0/au/}) and
#' remain under that licence in this package. They were changed as follows. The
#' acute copper and zinc workbooks were combined; the 5 minute reads were
#' omitted; the 15 and 30 minute reads were reshaped to one row per well and
#' exposure time; the \code{batch}, \code{plate}, \code{well} and
#' \code{conc_group} identifiers were constructed; and \code{censoring} and
#' \code{rlu_cens} were added. The readings in \code{rlu} and the
#' concentrations in \code{conc} are unchanged.
#'
#' @name lum31
#' @docType data
#' @format An object of class `data.frame` with 2904 rows and 10 columns.
#' @keywords datasets
#' @examples
#' head(lum31)
#' with(lum31, table(toxicant, minutes, censoring))
#'
#' @references
#' Luter HM, Damjanovic K, Thomas MC, Fisher R, Hoj L, Negri AP (2025) A
#' bioluminescent bacterial toxicity assay for tropical marine environments.
#' Environmental Toxicology. doi: 10.1002/tox.70003.
#'
NULL

#' Coral colour score under diuron and three climate scenarios
#'
#' Colour score of the reef-building coral \emph{Acropora millepora} after a
#' 14-day exposure to the photosystem II herbicide diuron, crossed with three
#' climate scenarios, from Flores et al. (2021). The scenarios are the
#' temperature and partial pressure of carbon dioxide projected for 2018, 2050
#' and 2100.
#'
#' The design is three climate scenarios by five diuron concentrations by three
#' chambers, with four coral fragments in each chamber: 45 chambers and 180
#' fragments. 171 fragments have a colour score: all 12 at each combination of
#' scenario and concentration, except at 9.6 \eqn{\mu}g/L, where 10 have one
#' under 2050 and 5 under 2100. \code{\link{coral_pam}} has a sixth concentration, 29
#' \eqn{\mu}g/L, at which the corals died before they could be photographed.
#'
#' Each chamber is at one concentration, so a group-level term on
#' \code{chamber} describes variation within a concentration and not part of
#' the concentration–response curve. The article
#' \href{https://open-aims.github.io/bayesnec/articles/example8.html}{\emph{Grouping
#' and factor covariates}} describes such terms, and the article
#' \href{https://open-aims.github.io/bayesnec/articles/example4.html}{\emph{Comparisons
#' and exceedance probabilities}} fits
#' these data with \code{ogl(chamber)}. Under the default \code{loo_controls}
#' of \code{\link{bnec}}, the model weights of a set fitted with that term are
#' calculated by leaving out one chamber at a time. With five concentrations,
#' equations with four curve parameters can produce divergent transitions
#' where equations with three do not; the second article describes this.
#'
#' Colour was scored from image pixel intensity before and after the exposure,
#' given here as \code{t0_pixel} and \code{t14_pixel}. \code{intensity} is
#' \code{t14_pixel} rescaled to the unit interval by the smallest and largest
#' values in the two pixel columns together, and \code{proportion} is exactly
#' its complement. The fragment with the largest value therefore has an
#' \code{intensity} of 1 and a \code{proportion} of 0, a value on the boundary
#' that a \code{Beta} likelihood cannot represent. The article
#' \href{https://open-aims.github.io/bayesnec/articles/example6.html}{\emph{Hurdle
#' and zero-inflated concentration–response models}}
#' describes treatments of a value on a boundary.
#'
#' The control concentration is recorded as \code{0}, so \code{\link{bnec}}
#' refuses \code{crf(log(diuron))}. The source file also contains a column
#' that substitutes \code{0.1} for the control so that a log predictor can be
#' taken. That column is not included, and the article
#' \href{https://open-aims.github.io/bayesnec/articles/example4.html}{\emph{Comparisons
#' and exceedance probabilities}} makes
#' the substitution before fitting on a log scale.
#'
#' The columns are as follows:
#'
#' \describe{
#' \item{climate}{Climate scenario (fct), \code{"2018"}, \code{"2050"} or
#'   \code{"2100"}.}
#' \item{diuron}{Diuron concentration in \eqn{\mu}g/L (dbl), one of 0, 0.29,
#'   0.96, 2.9 and 9.6.}
#' \item{chamber}{Exposure chamber (fct), 45 levels, each at one climate
#'   scenario and one concentration, numbered as in the experiment. The
#'   numbers of the nine 29 \eqn{\mu}g/L chambers are absent.}
#' \item{fragment}{Coral fragment within chamber (int), 1 to 4.}
#' \item{t0_pixel}{Mean image pixel intensity at the start of the exposure
#'   (dbl).}
#' \item{t14_pixel}{Mean image pixel intensity after 14 days (dbl).}
#' \item{intensity}{Derived colour intensity on the unit interval (dbl).
#'   Exactly one observation is 1.}
#' \item{proportion}{\code{1 - intensity} (dbl), the response used in
#'   the article
#'   \href{https://open-aims.github.io/bayesnec/articles/example4.html}{\emph{Comparisons
#'   and exceedance probabilities}}. Exactly one observation is 0.}
#' }
#'
#' @source The experiment of Flores et al. (2021), \doi{10.1016/j.marpolbul.2021.112582}.
#' The colour scores have no public data record, unlike the photosynthetic
#' yield data of \code{\link{coral_pam}}. Where the source files and the
#' paper differ, the paper is followed. The colour scores are data of the
#' Australian Institute of Marine Science, licensed under Creative Commons
#' Attribution 4.0 International (CC BY 4.0,
#' \url{https://creativecommons.org/licenses/by/4.0/}) for distribution with
#' this package.
#'
#' @name coral_colour
#' @docType data
#' @format An object of class `data.frame` with 171 rows and eight columns.
#' @keywords datasets
#' @examples
#' head(coral_colour)
#' with(coral_colour, table(climate, diuron))
#'
#' @references
#' Flores F, Marques JA, Uthicke S, Fisher R, Patel F, Kaserzon S, Negri AP
#' (2021) Combined effects of climate change and the herbicide diuron on the
#' coral Acropora millepora. Marine Pollution Bulletin, 169: 112582.
#' doi: 10.1016/j.marpolbul.2021.112582.
#'
NULL

#' Coral photosynthetic yield under diuron and three climate scenarios
#'
#' Effective quantum yield of photosystem II in the reef-building coral
#' \emph{Acropora millepora} exposed to the herbicide diuron, crossed with
#' three climate scenarios, from the same experiment as
#' \code{\link{coral_colour}}. Yield was measured after 7 days of exposure.
#'
#' The design is three climate scenarios by six diuron concentrations by three
#' chambers: 54 chambers. Yield was measured repeatedly on the fragments in
#' each chamber, giving six to eight readings per chamber, so the rows are not
#' balanced. As in \code{\link{coral_colour}}, each chamber is at one
#' concentration; with more chambers, and more readings in each, these data
#' give more information on an \code{ogl(chamber)} term than
#' \code{\link{coral_colour}} does.
#'
#' Chamber was numbered 1 to 3 within each climate-by-concentration cell in the
#' source records, not across the experiment, so \code{chamber} here combines
#' the three to give a unique identifier.
#'
#' Yield is a proportion and 63 of the 414 readings are exactly 0, all of them
#' at 9.6 and 29 \eqn{\mu}g/L. They are readings at the floor of the
#' fluorometer: no reading is between 0 and the smallest positive value,
#' 0.007, and a fragment measured twice can give one 0 and one positive
#' reading. A \code{Beta} likelihood cannot represent a 0, so the article
#' \href{https://open-aims.github.io/bayesnec/articles/example4.html}{\emph{Comparisons
#' and exceedance probabilities}} treats
#' these readings as left-censored at the smallest positive value.
#'
#' The control concentration is recorded as \code{0}, and the substitute value
#' that the source file gives for it is not included (see
#' \code{\link{coral_colour}}).
#'
#' The columns are as follows:
#'
#' \describe{
#' \item{climate}{Climate scenario (fct), \code{"2018"}, \code{"2050"} or
#'   \code{"2100"}.}
#' \item{diuron}{Diuron concentration in \eqn{\mu}g/L (dbl), one of 0, 0.29,
#'   0.96, 2.9, 9.6 and 29.}
#' \item{chamber}{Exposure chamber (fct), 54 levels, each at one climate
#'   scenario and one concentration.}
#' \item{fragment}{Coral fragment within chamber (int).}
#' \item{yield}{Effective quantum yield of photosystem II (dbl), a proportion.
#'   63 readings are exactly 0.}
#' }
#'
#' @source Flores F, Uthicke S, Patel F, Negri A, Marques J, Sarit K (2020)
#' Combined effects of climate change and the herbicide diuron on the coral
#' \emph{Acropora millepora} (NESP 2.1.6 and NESP TWQ 5.2, AIMS). eAtlas,
#' Dataset, \doi{10.25909/mnt4-g127}. The data are licensed under Creative
#' Commons Attribution 3.0 Australia (CC BY 3.0 AU,
#' \url{https://creativecommons.org/licenses/by/3.0/au/}) and remain under that
#' licence in this package. They were changed as follows. The day 7 yield
#' readings were reshaped to one row per reading; \code{chamber} was rebuilt
#' from climate, concentration and the chamber number within that combination;
#' and the substitute control concentration was dropped.
#'
#' @name coral_pam
#' @docType data
#' @format An object of class `data.frame` with 414 rows and five columns.
#' @keywords datasets
#' @examples
#' head(coral_pam)
#' with(coral_pam, table(climate, diuron))
#'
#' @references
#' Flores F, Marques JA, Uthicke S, Fisher R, Patel F, Kaserzon S, Negri AP
#' (2021) Combined effects of climate change and the herbicide diuron on the
#' coral Acropora millepora. Marine Pollution Bulletin, 169: 112582.
#' doi: 10.1016/j.marpolbul.2021.112582.
#'
NULL

#' Gas condensate toxicity data for eight tropical marine species
#'
#' Observations from the toxicity tests of Negri et al. (2021), in which eight
#' tropical marine species were exposed to dilutions of the water-accommodated
#' fraction (WAF) of Ichthys gas condensate, weathered by 40 per cent (w/w).
#' Each of the nine datasets is one table of the experimental data workbook
#' that the Australian Institute of Marine Science (AIMS) publishes with the
#' paper (AIMS 2020).
#'
#' The measured concentration, \code{tah}, is the total aromatic hydrocarbons
#' (TAH) of the WAF in \eqn{\mu}{u}g/L, and the nominal concentration,
#' \code{nominal}, is the per cent WAF. The workbook records the measured
#' concentration of the controls as 0 for five of the species, but codes it as
#' 0.1 \eqn{\mu}{u}g/L for the sea urchin (\code{urchin_fertilisation}) and as
#' 1 \eqn{\mu}{u}g/L for the two microalgae (\code{cryptophyte_growth} and
#' \code{symbiont_growth}). These datasets record every control
#' concentration as 0.
#'
#' The workbook has one sheet for each species. The adult coral sheet
#' contains two tables of different lengths whose rows do not correspond, so
#' they are shipped separately, as \code{muricata_mortality} and
#' \code{muricata_colour}. Empty columns and the workbook's column of
#' column descriptions were dropped, the columns were renamed to snake case
#' (the workbook name of each is given below), and counts and identifiers are
#' stored as integers. Apart from the control concentrations, no value was
#' changed. The script
#' \code{data-raw/condensate.R} in the GitHub repository
#' (\url{https://github.com/open-AIMS/bayesnec}) builds the datasets from the
#' workbook.
#'
#' The tables and their columns are as follows, with the descriptions of the
#' workbook.
#'
#' \code{millepora_metamorphosis}: larval settlement and metamorphosis of the
#' coral \emph{Acropora millepora} after 48 hours, with 12 replicate wells in
#' the control and six at each of nine concentrations (66 rows).
#' \describe{
#'   \item{rep}{Replicate well (int). Workbook column \code{rep}.}
#'   \item{nominal}{Nominal concentration, per cent WAF (dbl). Workbook column
#'     \code{nominal}.}
#'   \item{tah}{Measured concentration, \eqn{\mu}{u}g/L TAH (dbl). Workbook
#'     column \code{raw.x}.}
#'   \item{suc}{Number of larvae settled in the well (int). Workbook column
#'     \code{suc}.}
#'   \item{tot}{Number of larvae placed in the well (int). Workbook column
#'     \code{tot}.}
#' }
#'
#' \code{muricata_mortality}: tissue mortality of the adult coral
#' \emph{Acropora muricata} after 96 hours, with 12 corals in the control and
#' at each of five concentrations (72 rows).
#' \describe{
#'   \item{chamber}{Experimental chamber (int). Workbook column \code{ID}.}
#'   \item{nominal}{Nominal concentration, per cent WAF (dbl). Workbook column
#'     \code{Treatment}.}
#'   \item{tah}{Measured concentration, \eqn{\mu}{u}g/L TAH (dbl). Workbook
#'     column \code{TAH}.}
#'   \item{rep}{Replicate coral in the chamber (int). Workbook column
#'     \code{Replicate}.}
#'   \item{tile}{Colour of the tile that identifies the coral genotype (chr).
#'     Workbook column \code{Tile}.}
#'   \item{area_tissue_loss}{Area of dead coral tissue, mm² (dbl). Workbook
#'     column \code{AreaTissueLoss}.}
#'   \item{mortality_pct}{Tissue mortality, per cent (dbl). Workbook column
#'     \code{PercMortality}.}
#' }
#'
#' \code{muricata_colour}: colour of the corals in the
#' \emph{Acropora muricata} test, measured at the start and end of the exposure
#' as an indicator of bleaching, with 24 measurements in the control and at
#' each of five concentrations (144 rows).
#' \describe{
#'   \item{tah}{Measured concentration, \eqn{\mu}{u}g/L TAH (dbl). Workbook
#'     column \code{Treatment_Colour}.}
#'   \item{rep}{Replicate coral in the chamber (chr). Workbook column
#'     \code{Replicate_Colour}.}
#'   \item{day}{Day of the test, 0 at the start and 4 at the end (int).
#'     Workbook column \code{Day_Colour}.}
#'   \item{mean_grey}{Mean grey value of the coral, measured with ImageJ (dbl).
#'     Workbook column \code{MeanGrey}.}
#' }
#'
#' \code{sponge_metamorphosis}: larval settlement and metamorphosis of the
#' sponge \emph{Phyllospongia foliascens} after 48 hours, with 12 replicates in
#' the control and four to eight at each of seven concentrations (56 rows).
#' \describe{
#'   \item{nominal}{Nominal concentration, per cent WAF (dbl). Workbook column
#'     \code{Tr}.}
#'   \item{rep}{Replicate (int). Workbook column \code{Rep}.}
#'   \item{suc}{Number of larvae settled (int). Workbook column
#'     \code{No.settled}.}
#'   \item{tot}{Number of larvae placed in the container (int). Workbook column
#'     \code{Total}.}
#'   \item{settled_pct}{Larvae settled, per cent (\code{suc / tot * 100})
#'     (dbl). Workbook column \code{p.settled}.}
#'   \item{tah}{Measured concentration, \eqn{\mu}{u}g/L TAH (dbl). Workbook
#'     column \code{TPAH}.}
#' }
#'
#' \code{urchin_fertilisation}: fertilisation of the sea urchin
#' \emph{Stomopneustes variolaris}, to at least the first cleavage, in
#' 150 minutes, with 12 replicate vials in the control and eight at each of 10
#' concentrations (92 rows).
#' \describe{
#'   \item{nominal}{Nominal concentration, per cent WAF (dbl). Workbook column
#'     \code{Nominal}.}
#'   \item{tah}{Measured concentration, \eqn{\mu}{u}g/L TAH, with the control
#'     recorded as 0, which the workbook codes as 0.1 (dbl). Workbook column
#'     \code{raw.x}.}
#'   \item{rep}{Replicate vial (int). Workbook column \code{rep}.}
#'   \item{suc}{Number of fertilised eggs counted (int). Workbook column
#'     \code{suc}.}
#'   \item{tot}{Number of eggs placed in the vial (int). Workbook column
#'     \code{tot}.}
#'   \item{prop}{Proportion of eggs fertilised (\code{suc / tot}) (dbl).
#'     Workbook column \code{prop}.}
#' }
#'
#' \code{cryptophyte_growth}: specific growth rate of the cryptophyte
#' microalga \emph{Rhodomonas salina} over 72 hours, with 10 cultures in the
#' control and six at each of 11 concentrations (76 rows).
#' \describe{
#'   \item{tah}{Measured concentration, \eqn{\mu}{u}g/L TAH, with the control
#'     recorded as 0, which the workbook codes as 1 (dbl). Workbook column
#'     \code{raw.x}.}
#'   \item{sgr}{Specific growth rate, the logarithmic increase in cell density
#'     from day 0 to day 3 (dbl). Workbook column \code{SGR}.}
#' }
#'
#' \code{symbiont_growth}: specific growth rate of the coral symbiont
#' \emph{Cladocopium goreaui} over 7 days, with 10 cultures in the control and
#' five at each of 11 concentrations (65 rows).
#' \describe{
#'   \item{tah}{Measured concentration, \eqn{\mu}{u}g/L TAH, with the control
#'     recorded as 0, which the workbook codes as 1 (dbl). Workbook column
#'     \code{raw.x}.}
#'   \item{sgr}{Specific growth rate, the logarithmic increase in cell density
#'     from day 0 to day 7 (dbl). Workbook column \code{SGR}.}
#' }
#'
#' \code{snail_growth}: larval growth and survival of the snail
#' \emph{Nassarius dorsatus} over 4 days, with five chambers of six larvae in
#' the control and at each of nine concentrations (50 rows).
#' \describe{
#'   \item{chamber}{Experimental chamber (chr). Workbook column \code{ID}.}
#'   \item{nominal}{Nominal concentration, per cent WAF (dbl). Workbook column
#'     \code{Treatment}.}
#'   \item{tah}{Measured concentration, \eqn{\mu}{u}g/L TAH (dbl). Workbook
#'     column \code{TAH}.}
#'   \item{size_day0}{Average size of the larvae at the start of the test,
#'     \eqn{\mu}{u}m (dbl). Workbook column \code{Avg size day 0}.}
#'   \item{size_day4}{Average size of the larvae at the end of the test, after
#'     96 hours, \eqn{\mu}{u}m (dbl). Workbook column \code{Size day 4}.}
#'   \item{dgr}{Average daily growth of the larvae, \eqn{\mu}{u}m (dbl).
#'     Workbook column \code{DGR}.}
#'   \item{survival}{Fraction of the larvae in the chamber that survived (dbl).
#'     Workbook column \code{Survival}.}
#' }
#'
#' \code{barnacle_metamorphosis}: survival and metamorphosis of the barnacle
#' \emph{Amphibalanus amphitrite} over 4 days, with five chambers of 25 nauplii
#' in the control and at each of nine concentrations (50 rows).
#' \describe{
#'   \item{chamber}{Experimental chamber (chr). Workbook column \code{ID}.}
#'   \item{nominal}{Nominal concentration, per cent WAF (dbl). Workbook column
#'     \code{Treatment}.}
#'   \item{tah}{Measured concentration, \eqn{\mu}{u}g/L TAH (dbl). Workbook
#'     column \code{TAH}.}
#'   \item{surv_24h, surv_48h, surv_72h, surv_96h}{Number of individuals
#'     surviving after 24, 48, 72 and 96 hours of exposure (int). Workbook
#'     columns \code{Surv 24h}, \code{Surv 48h}, \code{Surv 72h} and
#'     \code{Surv 96h}.}
#'   \item{nauplii_96h}{Number of live nauplii after 96 hours (int). Workbook
#'     column \code{Naups 96h}.}
#'   \item{cyprids_96h}{Number of live cyprids after 96 hours (int). Workbook
#'     column \code{Cyps 96 h}.}
#'   \item{trans}{Fraction of the nauplii that metamorphosed to cyprids in
#'     96 hours (dbl). Workbook column \code{\% trans}.}
#' }
#'
#' @source Australian Institute of Marine Science (2020) Condensate toxicity
#' testing. AIMS data record,
#' \url{https://apps.aims.gov.au/metadata/view/615e208d-f6c7-4b2f-b99e-d4fc50614e48}.
#' The data are licensed under Creative Commons Attribution 3.0 Australia
#' (CC BY 3.0 AU, \url{https://creativecommons.org/licenses/by/3.0/au/}) and
#' remain under that licence in this package. The changes made to them are
#' given in Details.
#'
#' @name condensate
#' @aliases millepora_metamorphosis muricata_mortality muricata_colour
#' @aliases sponge_metamorphosis urchin_fertilisation cryptophyte_growth
#' @aliases symbiont_growth snail_growth barnacle_metamorphosis
#' @docType data
#' @format Nine objects of class \code{data.frame}, one for each table of the
#'   workbook, with the rows and columns given in Details.
#' @keywords datasets
#' @examples
#' head(urchin_fertilisation)
#' with(urchin_fertilisation, tapply(suc / tot, tah, mean))
#'
#' @references
#' Negri AP, Brinkman DL, Flores F, van Dam J, Luter HM, Thomas MC, Fisher R,
#' Stapp LS, Kurtenbach P, Severati A, Parkerton TF, Jones R (2021) Derivation
#' of toxicity thresholds for gas condensate oils protective of tropical species
#' using experimental and modelling approaches. Marine Pollution Bulletin, 172:
#' 112899. doi: 10.1016/j.marpolbul.2021.112899.
#'
NULL

#' Reproduction and survival of Daphnia magna exposed to chlordane
#'
#' Total offspring and days alive of each of 60 \emph{Daphnia magna} in a
#' 21-day chronic reproduction test with the organochlorine insecticide
#' chlordane, from Manar et al. (2009). The daphnids were held individually,
#' ten at each of six concentrations including the control, and the survival
#' and offspring of each were recorded daily from day 0 to day 21. These are
#' the \code{chlordan} data of the \code{morse} package (Baudrot and Charles
#' 2021) summarised to one row per daphnid. Delignette-Muller et al. (2014)
#' used the same data as the worked example of their model of reproduction
#' over individual-days.
#'
#' \code{offspring} is the number of offspring released over the 21 days,
#' including any released in the interval in which the parent died.
#' \code{days_alive} is the integral of the survival record by the trapezoidal
#' rule, so a daphnid found dead at a census is taken to have died halfway
#' through the interval before it, as in Delignette-Muller et al. (2014) and
#' \code{morse}. With \code{days_alive} as the exposure
#' (\code{offspring | rate(days_alive)} in the formula of \code{\link{bnec}}),
#' the fitted response is offspring per day alive, which Delignette-Muller et
#' al. (2014) proposed so that reproduction can be modelled separately from
#' mortality without discarding the offspring of daphnids that died.
#'
#' Forty-two of the 60 daphnids lived for all 21 days. Seven died at
#' 2.9 \eqn{\mu}{u}g/L, all on days 19–21, and eight at 7 \eqn{\mu}{u}g/L, the
#' first by day 3, so \code{days_alive} varies most at the highest
#' concentration (2.5 to 21 days). One daphnid died at each of 0.18, 0.73 and
#' 1.82 \eqn{\mu}{u}g/L. The concentrations are measured: Manar et al. (2009)
#' analysed chlordane by gas chromatography once a week in freshly prepared test
#' media, which were renewed every two days, and report means of 0.18, 0.73,
#' 1.82, 2.9 and 7.0 \eqn{\mu}{u}g/L, with standard deviations of 0.05, 0.15,
#' 0.16, 0.5 and 3.5 \eqn{\mu}{u}g/L.
#'
#' @format A \code{data.frame} with 60 rows and four columns:
#' \describe{
#'   \item{conc}{Mean measured chlordane concentration in \eqn{\mu}{u}g/L
#'     (dbl), one of 0,
#'     0.18, 0.73, 1.82, 2.9 and 7.}
#'   \item{replicate}{The daphnid, numbered 1 to 60 as in \code{morse} (int).}
#'   \item{offspring}{Total offspring released from day 0 to day 21 (int).}
#'   \item{days_alive}{Days the daphnid was alive between day 0 and day 21
#'     (dbl).}
#' }
#'
#' @source The \code{chlordan} data of the \code{morse} package, version 3.3.1
#' (\url{https://cran.r-project.org/src/contrib/Archive/morse/morse_3.3.1.tar.gz}),
#' licensed GPL (>= 2). The values are unchanged in \code{morse} 3.6.1. The
#' script \code{data-raw/daphnia_reproduction.R} in the GitHub repository
#' (\url{https://github.com/open-AIMS/bayesnec}) computes \code{offspring} and
#' \code{days_alive} from the daily records.
#'
#' @name daphnia_reproduction
#' @docType data
#' @keywords datasets
#' @examples
#' head(daphnia_reproduction)
#' aggregate(cbind(offspring, days_alive) ~ conc, daphnia_reproduction, mean)
#'
#' @references
#' Manar R, Bessi H, Vasseur P (2009) Reproductive effects and bioaccumulation
#' of chlordane in \emph{Daphnia magna}. Environmental Toxicology and Chemistry,
#' 28(10): 2150–2159. doi: 10.1897/08-564.1.
#'
#' Delignette-Muller ML, Lopes C, Veber P, Charles S (2014) Statistical
#' handling of reproduction data for exposure-response modeling. Environmental
#' Science & Technology, 48(13): 7544–7551. doi: 10.1021/es502009r.
#'
#' Baudrot V, Charles S (2021) morse: an R-package to analyse toxicity test
#' data. Journal of Open Source Software, 6(68): 3200.
#' doi: 10.21105/joss.03200.
#'
NULL
