# Build the nine datasets of the Negri et al. (2021) gas condensate tests: one
# data frame for each table of the experimental data workbook, documented
# together on ?condensate (R/data.R). Run from the package source root.
#
# AIMS publishes the workbook under CC BY-NC 3.0 AU and has been asked for
# CC BY. Do not release these datasets until AIMS has granted a licence that
# permits their distribution with a GPL-2 package.
#
# Each sheet is one table, except the adult coral sheet, which holds two tables
# of 72 and 144 rows side by side; their rows do not correspond, so they become
# muricata_mortality and muricata_colour. Wholly empty columns are dropped. Each
# sheet ends with a column of column descriptions, which is not shipped;
# ?condensate reproduces it. Columns are renamed to snake case (the renaming is
# listed below and on the help page), counts and identifiers are stored as
# integers, and the only values changed are the coded control concentrations,
# which are recorded as 0 (see below).
#
# readxl is used only by this script. data-raw is not built or checked, so it is
# not added to DESCRIPTION.

if (!requireNamespace("readxl", quietly = TRUE)) {
  stop("Install readxl to import the Negri et al. (2021) workbook.")
}
source_url <- paste0(
  "https://data.aims.gov.au/data-download/",
  "615e208d-f6c7-4b2f-b99e-d4fc50614e48/",
  "Negri_etal_2021_Experimental-data_Toxicity-thresholds-gas-condensate-oils.xlsx"
)
dir.create("ignore/hormesis_data", recursive = TRUE, showWarnings = FALSE)
workbook <- file.path("ignore/hormesis_data", "Negri_2021_condensate.xlsx")
if (!file.exists(workbook)) {
  utils::download.file(source_url, workbook, mode = "wb")
}

# Dataset name and the shipped name of each workbook column, by sheet.
tables <- list(
  millepora_metamorphosis = list(
    sheet = "Amillepora(coral larvae)",
    cols = c(rep = "rep", nominal = "nominal", raw.x = "tah", suc = "suc",
             tot = "tot")),
  muricata_mortality = list(
    sheet = "Amuricata(adult coral)",
    cols = c(ID = "chamber", Treatment = "nominal", TAH = "tah",
             Replicate = "rep", Tile = "tile",
             AreaTissueLoss = "area_tissue_loss",
             PercMortality = "mortality_pct")),
  muricata_colour = list(
    sheet = "Amuricata(adult coral)",
    cols = c(Treatment_Colour = "tah", Replicate_Colour = "rep",
             Day_Colour = "day", MeanGrey = "mean_grey")),
  sponge_metamorphosis = list(
    sheet = "Pfoliascens(sponge)",
    cols = c(Tr = "nominal", Rep = "rep", No.settled = "suc", Total = "tot",
             p.settled = "settled_pct", TPAH = "tah")),
  urchin_fertilisation = list(
    sheet = "Svariolaris(sea urchin)",
    cols = c(Nominal = "nominal", raw.x = "tah", rep = "rep", suc = "suc",
             tot = "tot", prop = "prop")),
  cryptophyte_growth = list(
    sheet = "Rsalina(cryptophyte)",
    cols = c(raw.x = "tah", SGR = "sgr")),
  symbiont_growth = list(
    sheet = "Cgoreaui(zoox)",
    cols = c(raw.x = "tah", SGR = "sgr")),
  snail_growth = list(
    sheet = "Ndorsatus(snail)",
    cols = c(ID = "chamber", Treatment = "nominal", TAH = "tah",
             `Avg size day 0` = "size_day0", `Size day 4` = "size_day4",
             DGR = "dgr", Survival = "survival")),
  barnacle_metamorphosis = list(
    sheet = "Aamphitrite(barnacle)",
    cols = c(ID = "chamber", Treatment = "nominal", TAH = "tah",
             `Surv 24h` = "surv_24h", `Surv 48h` = "surv_48h",
             `Surv 72h` = "surv_72h", `Surv 96h` = "surv_96h",
             `Naups 96h` = "nauplii_96h", `Cyps 96 h` = "cyprids_96h",
             `% trans` = "trans"))
)
stopifnot(setequal(readxl::excel_sheets(workbook),
                   unique(vapply(tables, `[[`, "", "sheet"))))

# Counts and identifiers are stored as integers. Concentrations stay double
# even where every value is whole, because bnec() refuses an integer predictor.
integer_cols <- c("rep", "suc", "tot", "day", "surv_24h", "surv_48h",
                  "surv_72h", "surv_96h", "nauplii_96h", "cyprids_96h")

has_values <- function(v) any(!is.na(v))

read_sheet <- function(sheet) {
  x <- as.data.frame(readxl::read_excel(workbook, sheet = sheet,
                                        .name_repair = "minimal"))
  unnamed <- names(x) == ""
  # exactly one unnamed column holds values: the column descriptions
  stopifnot(sum(unnamed & vapply(x, has_values, TRUE)) == 1)
  x <- x[!unnamed]
  x[vapply(x, has_values, TRUE)]
}

build <- function(spec) {
  x <- read_sheet(spec$sheet)
  stopifnot(all(names(spec$cols) %in% names(x)))
  x <- x[names(spec$cols)]
  # The mortality table ends 72 rows before the colour table beside it.
  keep <- !is.na(x[[1]])
  stopifnot(all(keep[seq_len(sum(keep))]))
  x <- x[keep, , drop = FALSE]
  stopifnot(!anyNA(x))
  names(x) <- unname(spec$cols)
  for (col in intersect(names(x), c(integer_cols, "chamber"))) {
    if (is.numeric(x[[col]])) {
      stopifnot(all(x[[col]] == round(x[[col]])))
      x[[col]] <- as.integer(x[[col]])
    }
  }
  rownames(x) <- NULL
  x
}

for (name in names(tables)) {
  assign(name, build(tables[[name]]))
}

stopifnot(
  nrow(millepora_metamorphosis) == 66,
  nrow(muricata_mortality) == 72,
  nrow(muricata_colour) == 144,
  nrow(sponge_metamorphosis) == 56,
  nrow(urchin_fertilisation) == 92,
  nrow(cryptophyte_growth) == 76,
  nrow(symbiont_growth) == 65,
  nrow(snail_growth) == 50,
  nrow(barnacle_metamorphosis) == 50,
  # The workbook codes the control concentration as 0.1 for the sea urchin and
  # as 1 for the two microalgae, and as 0 for the other species.
  sum(urchin_fertilisation$tah == 0.1) == 12,
  all(urchin_fertilisation$nominal[urchin_fertilisation$tah == 0.1] == 0),
  sum(cryptophyte_growth$tah == 1) == 10,
  sum(symbiont_growth$tah == 1) == 10
)

# Record every control concentration as 0, as the other six tables do.
urchin_fertilisation$tah[urchin_fertilisation$tah == 0.1] <- 0
cryptophyte_growth$tah[cryptophyte_growth$tah == 1] <- 0
symbiont_growth$tah[symbiont_growth$tah == 1] <- 0

paths <- file.path("data", paste0(names(tables), ".rda"))
for (i in seq_along(paths)) {
  save(list = names(tables)[i], file = paths[i], version = 3)
}
tools::resaveRdaFiles(paths, compress = "auto", version = 3)
print(tools::checkRdaFiles(paths))
