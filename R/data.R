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
#' @format An object of class \code{\link{bayesmanecfit}}, created to reduce
#' run time in examples and tests and to give the user an example to toy with.
#' It was fitted to the logit-transformed response of the \code{\link{bayesnec}}
#' built-in mock dataset (see ?\code{\link{nec_data}}), using the equations
#' \code{nec4param} and \code{ecx4param}. Each of the two chains ran 500 warmup
#' iterations and 1200 post-warmup draws, with seed 10. Both equations pass
#' \code{\link{screen_models}} at its defaults, with an effective sample size
#' of at least 700. The draws are few, to keep the package small. See help files
#' for function \code{\link{bnec}} and class \code{\link{bayesmanecfit}} for details.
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
#' concentration of 0.1 \eqn{\mu}{u}g/L, not 0, which is where the paper draws
#' the control on the logarithmic axis of its Figure 1. No fragment was exposed
#' to 0.1 \eqn{\mu}{u}g/L. On a log scale this value places the control a
#' factor of three below the lowest concentration of five of the herbicides, a
#' factor of 10 below that of atrazine and a factor of 30 below that of
#' simazine, so the distance between the control and the lowest concentration
#' is set by the stored value and not by the design. For Irgarol 1051, ametryn
#' and diuron, yield had already declined by 9–26 per cent at
#' 0.3 \eqn{\mu}{u}g/L, so a no-effect concentration or a low ECx estimated on
#' a log scale is between the control and 0.3 \eqn{\mu}{u}g/L and depends on
#' the value stored for the control. The default priors on \code{nec} and
#' \code{ec50} are also bounded below by the lowest value of the predictor. To
#' treat the control differently, set \code{concentration} to 0 where it is 0.1
#' before applying the chosen treatment.
#'
#' Twenty-three readings of \code{fvfm} are 0. Each is a yield below the
#' recording step of 0.01 that was rounded down (see \emph{Zeros from rounding}
#' in the article \emph{Hurdle and zero-inflated concentration–response
#' models}, \url{https://open-aims.github.io/bayesnec/articles/example6.html}).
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
#' in four chronic toxicity tests, reconstructed to one row per individual
#' snail that entered the experiment. The test method follows Trenfield et al.
#' (2016), although that publication does not describe the mortality scenario
#' these data are used to illustrate. Unpublished data from the Australian
#' Institute of Marine Science.
#'
#' This dataset exists to demonstrate the hurdle concentration–response models
#' (see \code{\link{bnec_hurdle}} and the article
#' \emph{Hurdle and zero-inflated concentration–response models}
#' at \url{https://open-aims.github.io/bayesnec/articles/example6.html}).
#' Exposure both suppresses growth in the snails that live and kills others, so an
#' analysis of the survivors alone silently conditions on survival.
#'
#' \bold{Mortality is recorded as a zero growth value}, with \code{alive}
#' giving the same information as an explicit indicator. In the source records
#' deaths were not coded that way: they appeared as one of four traces – a
#' sentinel value far below the real data, a blank position in a row of the
#' file, a row missing from a treatment that ran, or a treatment missing from
#' the file entirely because nothing in it survived. Reconstructing them is
#' part of the worked example.
#'
#' \bold{Growth is reported exactly as measured}, including four slightly
#' negative values among survivors. The assay is destructive, so growth is
#' obtained by referencing each individual to a baseline mean rather than to
#' its own starting size, and that referencing carries enough error to put a
#' strongly suppressed individual below zero. They are retained rather than
#' floored because flooring is the practice that the article
#' \emph{Hurdle and zero-inflated concentration–response models}
#' (\url{https://open-aims.github.io/bayesnec/articles/example6.html}) argues
#' against; a Gamma fit requires handling them explicitly.
#'
#' \bold{Contaminant B is the most severely affected test.} Only 63 of the 284
#' snails exposed survived, and none at all above the third of its fourteen
#' doses; the treatments above that are absent from the source records rather
#' than recorded as total mortality, and are reinstated here on the dose ladder
#' shared with contaminant C. Because a dose at which nothing survived
#' contributes no rows, a survivors-only analysis of B would contain just four
#' of its fourteen doses and would not register that the contaminant is lethal
#' beyond them. It is the clearest case in these data for modelling the exposed
#' cohort rather than the survivors.
#'
#' The source file lists the snails of each treatment in rows of six or seven,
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
#' Between 79% and 95% of the deaths in each test fall into the two
#' \code{"absent_"} categories, so most of the mortality is reinstated rather
#' than read off the source file. This is a recording convention rather than a
#' defect: a treatment in which nothing survived was simply not written down,
#' and reinstating it recovers information rather than inventing it. Omitting
#' those rows biases survival thresholds low, because the last dose the records
#' do contain is one where some animals were still alive.
#'
#' \code{record} is retained so that the distinction stays visible and a fit
#' can be repeated without the reinstated rows.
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
#' microalgae exposed to each of two contaminants, consolidated from four
#' growth inhibition tests. The species are the symbiotic dinoflagellate
#' \emph{Cladocopium proliferum} (\code{"c_proliferum"}) and the cryptophyte
#' \emph{Rhodomonas salina} (\code{"r_salina"}). Each test ran a dilution
#' series against an unexposed control with five replicate cultures per
#' exposure level, and twice that at the control. The tests followed the
#' methods of Thomas et al. (2020) for \emph{R. salina} and Marzonie et al.
#' (2021) for \emph{C. proliferum}. Those papers are cited for the methods
#' only, and the data are not from either of them.
#'
#' This dataset exists to demonstrate two data-preparation problems that arise
#' before any model is fitted: what a response owes to the control mean it is
#' referenced against, and what to do with counts that fell below the
#' resolution the method could record.
#'
#' \bold{Cell density is counted to a resolution of 10.} A recorded density of
#' \code{0} therefore means "fewer than 10 cells", not "no cells". The growth
#' rate such a culture implies is bounded rather than undefined, and
#' left-censoring at the growth rate implied by a density of 10 is the
#' treatment the recording process actually justifies.
#'
#' \bold{Growth rate is reported exactly as supplied,} including substituted
#' values, with \code{sgr_source} marking them. Where density was recorded as
#' \code{0} the source set the growth rate to \code{0}. That substitution
#' repays a look: a growth rate of \code{0} means "no change", and it sits in
#' the middle of the observed range – above every genuinely negative value in
#' the same test – so a culture that was lost entirely is recorded as
#' \emph{less} affected than one that was merely declining. Correcting it in
#' the shipped data would remove the example, and substitution at a boundary is
#' the practice that the article
#' \emph{Hurdle and zero-inflated concentration–response models}
#' (\url{https://open-aims.github.io/bayesnec/articles/example6.html}) argues
#' against.
#'
#' \bold{The two species grow on very different scales,} which is why they were
#' run over different exposure durations – seven days for
#' \emph{C. proliferum} against three for \emph{R. salina}. Symbiodiniaceae
#' divide slowly, and control cultures multiplied only about 2–3 fold over the
#' whole exposure, against about 17–73 fold for \emph{R. salina}; control
#' growth rates differ by roughly an order of magnitude between them. Only
#' \emph{R. salina} was driven below the counting resolution, in 16 of its 85
#' cultures under contaminant A and 4 of its 70 under contaminant B;
#' \emph{C. proliferum} never was.
#'
#' The contrast is useful in itself: a slow grower gives a small dynamic range
#' between control and complete inhibition, so the same absolute error in a
#' count is a much larger error in growth rate.
#'
#' Wherever a density was measured, the growth rate satisfies
#' \code{sgr = (log(density) - log(density_initial)) / days}. That holds
#' exactly for contaminant A, and to the three decimals the source rounded to
#' for contaminant B – itself a milder instance of the same recording
#' problem. \code{density_initial} and \code{days} are supplied so that growth
#' rates can be recomputed and the censoring bound derived.
#'
#' The contaminants are anonymised and the exposure units are not stated. Dose
#' values are the tested nominal concentrations on an undisclosed scale, so
#' their relative spacing – and therefore every toxicity estimate derived
#' from them – is preserved. \bold{The two contaminants are on different
#' undisclosed scales and their dose values are not comparable with each
#' other.}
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
#' \item{sgr}{Average specific growth rate per day, exactly as supplied. A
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
#' reads light output from a bacterial suspension in a microplate well; light
#' falls as the cells are inhibited, so luminescence is the response and no
#' separate endpoint is scored. The analysis code accompanying the paper is at
#' \url{https://github.com/open-AIMS/Lum31-tox-assays}.
#'
#' This dataset exists to demonstrate group-level terms (see the article
#' \emph{Grouping and factor covariates}
#' at \url{https://open-aims.github.io/bayesnec/articles/example8.html}).
#' Its design supplies replication at three
#' nested scales – four wells within a concentration (\code{conc_group}), 33
#' plates each spanning a whole dilution series (\code{plate}), and two
#' toxicants read at two exposure times – so the same data support a
#' within-concentration group term, an across-concentration one, and a factor
#' covariate.
#'
#' The tests were run in five dated batches. A batch holds two to five plates,
#' each of which is a complete test: 11 measured concentrations, four replicate
#' wells at each, read at 15 and 30 minutes. Each row of the dataset is one
#' well at one exposure time, and \code{well} identifies the physical well, so
#' the two rows sharing a \code{well} level are the same suspension read twice.
#'
#' Concentrations are measured dissolved metal rather than nominal, and each
#' batch was dosed and assayed separately, so the concentration values differ
#' between batches. There are 53 distinct copper concentrations and 54 zinc
#' concentrations across the whole dataset but only 11 within any one plate,
#' and plates cannot be compared point by point.
#'
#' Readings were blank-corrected against wells of artificial seawater, so a
#' well emitting less light than the blank gives a negative value. Such a value
#' was replaced by zero in the source records, and 386 of the 2904 readings are
#' zero on that account; one further reading escaped the replacement and is
#' recorded as \code{-123}. \code{rlu} reports every reading as it stands in
#' the source, negative value included, because it is the direct evidence that
#' a zero here is a floored negative rather than an absence of light. The
#' generating process at the floor is measurement noise about a small positive
#' value, which makes these readings left-censored rather than the product of a
#' distinct zero-generating process.
#'
#' \code{censoring} and \code{rlu_cens} give that treatment in the form
#' \code{\link[brms]{brm}} expects, as \code{rlu_cens | cens(censoring)}. A
#' Gamma likelihood requires a strictly positive response and \code{brms}
#' refuses the fit at data validation otherwise, so the censoring bound cannot
#' be zero. The bound used is the smallest positive reading on the plate. It is
#' a plate property because the plate reader applies auto-scale gain
#' adjustment, and it is pooled over the two exposure times because the two
#' reads of one plate share a gain setting. No detection limit is recorded for
#' the instrument, so the bound is an inference from the readings rather than a
#' stated resolution, and estimates are more sensitive to it in the arms where
#' more readings reach the floor – 28 per cent for copper at 30 minutes,
#' against 0.9 per cent for zinc at 15.
#'
#' Auto-scale gain also means absolute luminescence is not comparable between
#' plates. Median control-well luminescence differs by up to 2.8-fold between
#' plates read on the same day, and the October batch sits 4.6-fold below the
#' March batches. The published analysis removes this by dividing each plate by
#' the median of its four control wells; a group-level term on the control
#' parameter estimates the same per-plate factor and propagates its
#' uncertainty, which is what the article
#' \emph{Grouping and factor covariates}
#' (\url{https://open-aims.github.io/bayesnec/articles/example8.html}) compares.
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
#'   numbered in ascending concentration within the plate. This is the
#'   within-concentration grouping factor: every level sits at a single
#'   concentration, so it cannot have a concentration–response curve of its
#'   own. The model weights of a set fitted with a term on it leave out each
#'   level whole; see the \code{loo_controls} argument of \code{\link{bnec}}.}
#' \item{well}{Replicate well identifier, unique within plate (fct). Each level
#'   appears twice, once per exposure time. Within one toxicant-by-exposure-time
#'   subset a level has a single observation, so a group-level term on
#'   \code{well} there is an observation-level term rather than a grouping.}
#' \item{minutes}{Exposure time in minutes at which the plate was read (int),
#'   15 or 30. The source workbooks also hold a 5 minute read, which the
#'   published analysis did not use and which is not included here.}
#' \item{conc}{Measured dissolved metal concentration in mg/L (dbl).}
#' \item{rlu}{Raw luminescence in relative light units, exactly as recorded
#'   (dbl). Zero where a blank-corrected negative was replaced by zero, and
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
#' A chamber sits at one concentration, so it spans no part of the
#' concentration–response curve and admits only a displacement – the
#' within-concentration structure that the article
#' \emph{Grouping and factor covariates}
#' (\url{https://open-aims.github.io/bayesnec/articles/example8.html}) demonstrates. The article
#' \emph{Comparisons and exceedance probabilities}
#' (\url{https://open-aims.github.io/bayesnec/articles/example4.html}) fits it
#' with \code{ogl(chamber)}. The model weights of a set fitted with that term leave
#' out each chamber whole; see the \code{loo_controls} argument of
#' \code{\link{bnec}}.
#'
#' Five concentrations is at the conventional minimum for a
#' concentration–response design, and this dataset exists partly to show what
#' that limit does. Equations of four curve parameters do not sample reliably
#' against five concentrations while equations of three do, and the failure
#' appears as divergent transitions rather than as an error.
#'
#' Colour was scored from image pixel intensity before and after the exposure,
#' reported here as \code{t0_pixel} and \code{t14_pixel}. \code{intensity} is
#' \code{t14_pixel} rescaled to the unit interval by the smallest and largest
#' values in the two pixel columns together, and \code{proportion} is exactly
#' its complement. The fragment that sets the largest value therefore has an
#' \code{intensity} of 1 and a \code{proportion} of 0, a boundary a
#' \code{Beta} likelihood cannot represent. See the article
#' \emph{Hurdle and zero-inflated concentration–response models}
#' (\url{https://open-aims.github.io/bayesnec/articles/example6.html}) for what to
#' do with a value on a boundary.
#'
#' The control concentration is reported as \code{0}. The source file also
#' holds a column substituting \code{0.1} for it so that a log predictor can be
#' taken; that substitution is not shipped, because substituting at a boundary
#' is the practice that the article
#' \emph{Hurdle and zero-inflated concentration–response models}
#' (\url{https://open-aims.github.io/bayesnec/articles/example6.html}) argues
#' against, and a user who
#' wants it can make it and say so.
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
#'   the article \emph{Comparisons and exceedance probabilities}
#'   (\url{https://open-aims.github.io/bayesnec/articles/example4.html}).
#'   Exactly one observation is 0.}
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
#' \code{\link{coral_colour}}. Yield was read after 7 days of exposure.
#'
#' The design is three climate scenarios by six diuron concentrations by three
#' chambers: 54 chambers. Yield was read repeatedly on the fragments in each
#' chamber, so the chambers hold six to eight readings each and the rows are
#' not balanced. As with \code{\link{coral_colour}} a chamber sits at one
#' concentration and admits only a displacement, and 54 chambers of several
#' readings is the better conditioned of the two for a
#' \code{ogl(chamber)} term. The model weights leave out each chamber whole,
#' as for \code{\link{coral_colour}}.
#'
#' Chamber was numbered 1 to 3 within each climate-by-concentration cell in the
#' source records rather than across the experiment, so \code{chamber} here
#' combines the three to give a unique identifier.
#'
#' Yield is a proportion and 63 of the 414 readings are exactly 0, all of them
#' at 9.6 and 29 \eqn{\mu}g/L. They are readings at the floor of the
#' fluorometer: no reading lies between 0 and the smallest positive value,
#' 0.007, and a fragment read twice can give one 0 and one positive reading. A
#' \code{Beta} likelihood cannot represent a 0, so the article
#' \emph{Comparisons and exceedance probabilities}
#' (\url{https://open-aims.github.io/bayesnec/articles/example4.html}) treats
#' these readings as left-censored at the smallest positive value.
#'
#' The control concentration is reported as \code{0}, and the substitution the
#' source file holds for it is not shipped, for the reason given under
#' \code{\link{coral_colour}}.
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
#' concentration as 0, for the reason given under \code{\link{coral_colour}}.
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
