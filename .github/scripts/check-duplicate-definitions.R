# Report any name the package assigns at the top level of more than one place.
# R keeps only the definition it reads last, so a repeated name silently
# discards the earlier one, and R CMD check does not look for this.
files <- list.files("R", pattern = "[.][Rr]$", full.names = TRUE)
rows <- lapply(files, function(f) {
  nm <- vapply(parse(f, keep.source = FALSE), function(e) {
    assigns <- is.call(e) && as.character(e[[1]])[1] %in% c("<-", "=")
    if (assigns && is.name(e[[2]])) as.character(e[[2]]) else NA_character_
  }, character(1))
  nm <- nm[!is.na(nm)]
  if (length(nm)) data.frame(name = nm, file = basename(f))
})
defs <- do.call(rbind, rows)
repeated <- sort(names(which(table(defs$name) > 1)))
if (length(repeated)) {
  for (n in repeated) {
    message(n, " is defined in ", paste(defs$file[defs$name == n],
                                        collapse = ", "))
  }
  stop(length(repeated), " name(s) defined more than once. R keeps the last ",
       "definition read, so rename or remove the others.", call. = FALSE)
}
message("No name is defined twice (", nrow(defs), " top-level assignments).")
