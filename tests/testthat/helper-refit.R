# Replace the brms::update() call of a refit with `update`, for the calling
# test. refit_failing() also edits formulas through the same binding while it
# draws new initial values, so pass every formula on to stats::update().
local_refit_update <- function(update, ..., .package = "bayesnec",
                               .env = parent.frame()) {
  replacement <- update
  local_mocked_bindings(
    update = function(object, ...) {
      if (inherits(object, "formula")) return(stats::update(object, ...))
      replacement(object, ...)
    },
    ...,
    .package = .package, .env = .env
  )
}
