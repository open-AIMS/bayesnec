#' @noRd
pred_neclin <- function(b_slope, b_nec, b_top, x) {
  b_top - exp(b_slope) * (x - b_nec) * ifelse(x - b_nec < 0, 0, 1)
}

#' @noRd
pred_nec3param <- function(b_beta, b_nec, b_top, x) {
  b_top * exp(-exp(b_beta) * (x - b_nec) *
    ifelse(x - b_nec < 0, 0, 1))
}

#' @noRd
pred_nec4param <- function(b_beta, b_bot, b_nec, b_top, x) {
  b_bot + (b_top - b_bot) * exp(-exp(b_beta) * (x - b_nec) *
    ifelse(x - b_nec < 0, 0, 1))
}

#' @noRd
pred_nechorme <- function(b_top, b_slope, b_beta, b_nec, x) {
  (b_top + exp(b_slope) * x) * exp(-exp(b_beta) * (x - b_nec) *
    ifelse(x - b_nec < 0, 0, 1))
}

#' @noRd
pred_neclinhorme <- function(b_top, b_slope, b_beta, b_nec, x) {
  (b_top + exp(b_slope) * x) - exp(b_beta) * (x - b_nec) *
    ifelse(x - b_nec < 0, 0, 1)
}

#' @noRd
pred_nechorme4 <- function(b_beta, b_bot, b_slope, b_nec, b_top, x) {
  b_bot + ((b_top + exp(b_slope) * x) - b_bot) * exp(-exp(b_beta) *
    (x - b_nec) * ifelse(x - b_nec < 0, 0, 1))
}

#' @noRd
pred_necsigm <- function(b_beta, b_top, b_nec, b_d, x) {
  b_top * exp(-exp(b_beta) * ifelse(x - b_nec < 0, 0, (x - b_nec)^exp(b_d)) *
    ifelse(x - b_nec < 0, 0, 1))
}

#' @noRd
pred_ecxlin <- function(b_top, b_slope, x) {
  b_top - exp(b_slope) * x
}

#' @noRd
pred_ecxflat <- function(b_top, x) {
  # rep_len() rather than b_top alone, so that the initial-value search, which
  # reads the curve over the predictor, is given one value per concentration.
  # A draw arrives with a dim attribute of 1, which as.numeric() drops.
  rep_len(as.numeric(b_top), length(x))
}

#' @noRd
pred_ecxexp <- function(b_top, b_beta, x) {
  b_top * exp(-exp(b_beta) * x)
}

#' @noRd
pred_ecxsigm <- function(b_top, b_beta, b_d, x) {
  b_top * exp(-exp(b_beta) * x^exp(b_d))
}

#' @noRd
pred_ecx4param <- function(b_top, b_bot, b_ec50, b_beta, x) {
  b_top + (b_bot - b_top) * stats::plogis((x - b_ec50) * exp(b_beta))
}

# exp(-exp(7)) already rounds to zero. Cap the inner argument so the
# initial-value search never rejects a curve for overflow that Stan avoids.
#' @noRd
pred_ecxwb1 <- function(b_bot, b_top, b_beta, b_ec50, x) {
  b_bot + (b_top - b_bot) *
    exp(-exp(pmin(exp(b_beta) * (x - b_ec50), 7)))
}

#' @noRd
pred_ecxwb2 <- function(b_bot, b_top, b_beta, b_ec50, x) {
  b_bot - (b_top - b_bot) *
    expm1(-exp(pmin(-exp(b_beta) * (x - b_ec50), 7)))
}

#' @noRd
pred_ecxwb1p3 <- function(b_top, b_beta, b_ec50, x) {
  0 + (b_top - 0) *
    exp(-exp(pmin(exp(b_beta) * (x - b_ec50), 7)))
}

#' @noRd
pred_ecxwb2p3 <- function(b_top, b_beta, b_ec50, x) {
  -b_top * expm1(-exp(pmin(-exp(b_beta) * (x - b_ec50), 7)))
}

#' @noRd
pred_ecxll5 <- function(b_bot, b_top, b_beta, b_ec50, b_f, x) {
  z <- exp(b_beta) * (x - b_ec50)
  # log1p(exp(z)) is Inf above z = 709.78, which gives 0 here although a small
  # exp(b_f) leaves the curve well above b_bot. This form stays finite.
  log1p_exp_z <- pmax(z, 0) + log1p(exp(-abs(z)))
  b_bot + (b_top - b_bot) * exp(-exp(b_f) * log1p_exp_z)
}

#' @noRd
pred_ecxll4 <- function(b_bot, b_top, b_beta, b_ec50, x) {
  b_bot + (b_top - b_bot) * stats::plogis(-exp(b_beta) * (x - b_ec50))
}

#' @noRd
pred_ecxll3 <- function(b_top, b_beta, b_ec50, x) {
  0 + (b_top - 0) * stats::plogis(-exp(b_beta) * (x - b_ec50))
}

#' @noRd
pred_ecxhormebc5 <- function(b_bot, b_top, b_beta, b_ec50, b_slope, x) {
  b_bot + (b_top - b_bot + exp(b_slope) * x) *
    stats::plogis(-exp(b_beta) * (x - b_ec50))
}

#' @noRd
pred_ecxhormebc4 <- function(b_top, b_beta, b_ec50, b_slope, x) {
  0 + (b_top - 0 + exp(b_slope) * x) *
    stats::plogis(-exp(b_beta) * (x - b_ec50))
}

#' @noRd
pred_nechormepwr <- function(b_top, b_slope, b_beta, b_nec, x) {
  (b_top + x ^ (1 / (1 + exp(b_slope)))) *
    exp(-exp(b_beta) * (x - b_nec) * ifelse(x - b_nec < 0, 0, 1))
}

#' @noRd
pred_nechorme4pwr <- function(b_beta, b_bot, b_slope, b_nec, b_top, x) {
  b_bot + ((b_top + x ^ (1 / (1 + exp(b_slope)))) - b_bot) *
    exp(-exp(b_beta) * (x - b_nec) * ifelse(x - b_nec < 0, 0, 1))
}

#' @noRd
pred_nechormepwr01 <- function(b_top, b_slope, b_beta, b_nec, x) {
  (1 / (1 + ((1 / b_top) - 1) * exp(-exp(b_slope) * x))) * exp(-exp(b_beta) *
    (x - b_nec) * ifelse(x - b_nec < 0, 0, 1))
}
