# Internal helper — not exported.
# Downloads ZCTA shapefiles from the Census Bureau via tigris, with local
# caching to avoid repeated network requests.

fetch_zctas <- function(state, year = 2010) {
  options(tigris_use_cache = TRUE)
  sf_data <- tigris::zctas(state = state, year = year, progress_bar = FALSE)

  # The ZCTA code column name varies by year (e.g. ZCTA5CE20, ZCTA5CE10).
  # Normalise it to a stable "zcta" column so callers don't have to care.
  zcta_col <- grep("^ZCTA5CE", names(sf_data), value = TRUE)
  if (length(zcta_col) == 0) {
    rlang::abort(
      "Could not find ZCTA code column in tigris output. ",
      "Try a different `year` value."
    )
  }
  sf_data[["zcta"]] <- sf_data[[zcta_col[1]]]
  sf_data
}
