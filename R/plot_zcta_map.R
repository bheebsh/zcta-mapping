#' Plot a map of ZIP Code Tabulation Areas
#'
#' Downloads ZCTA boundaries for one or more states and renders a ggplot2 map.
#' Named groups of ZCTAs are highlighted with distinct colors; all remaining
#' ZCTAs are shown as a neutral grey outline for geographic context.
#'
#' @param state Character. One or more US state abbreviations (e.g. `"NC"`) or
#'   FIPS codes. Passed directly to [tigris::zctas()].
#' @param highlights Named list of character vectors. Each element is a group
#'   of ZCTA codes to highlight. Names become the legend labels.
#'   Example: `list("Duke" = c("27701", "27703"), "UNC" = c("27514"))`.
#'   An empty list (the default) renders all ZCTAs with the background fill.
#' @param colors Optional named or unnamed character vector of colors, one per
#'   group in `highlights`. If `NULL` (the default), colors are chosen
#'   automatically from a qualitative palette.
#' @param bg_fill Fill color for ZCTAs not in any highlight group. Default
#'   `"grey90"`.
#' @param border_color Color for ZCTA boundary lines. Default `"white"`.
#' @param border_size Line width for ZCTA boundaries. Default `0.2`.
#' @param title Optional map title string. `NULL` (the default) omits the title.
#' @param year Integer. ZCTA vintage year passed to [tigris::zctas()]. Default
#'   `2020`.
#' @param alpha Numeric in \[0, 1\]. Fill transparency for highlighted ZCTAs.
#'   Default `0.7`.
#'
#' @return A [ggplot2::ggplot] object. You can further customise it with
#'   standard ggplot2 calls (e.g. `+ theme(...)`, `+ coord_sf(...)`) or save
#'   it with [ggplot2::ggsave()].
#'
#' @examples
#' \dontrun{
#' # Single highlight group
#' plot_zcta_map("NC", highlights = list("Patients" = c("27701", "27703")))
#'
#' # Two hospital catchment areas
#' plot_zcta_map(
#'   state = "NC",
#'   highlights = list(
#'     "Duke"  = c("27701", "27703", "27705"),
#'     "UNC"   = c("27514", "27516", "27517")
#'   ),
#'   colors = c("Duke" = "#003087", "UNC" = "#4B9CD3"),
#'   title  = "Triangle Hospital Catchment Areas"
#' )
#' }
#'
#' @export
plot_zcta_map <- function(
    state,
    highlights   = list(),
    colors       = NULL,
    bg_fill      = "grey90",
    border_color = "white",
    border_size  = 0.2,
    title        = NULL,
    year         = 2024,
    alpha        = 0.7
) {
  # --- Validate highlights ---------------------------------------------------
  if (!is.list(highlights)) {
    rlang::abort("`highlights` must be a named list of character vectors.")
  }
  if (length(highlights) > 0) {
    if (is.null(names(highlights)) || any(names(highlights) == "")) {
      rlang::abort("Every element of `highlights` must have a non-empty name.")
    }
    if (anyDuplicated(names(highlights))) {
      rlang::abort("Names in `highlights` must be unique.")
    }
  }

  # --- Validate / build colors -----------------------------------------------
  group_names <- names(highlights)
  n_groups    <- length(group_names)

  if (n_groups > 0) {
    if (is.null(colors)) {
      # Default qualitative palette — works for up to 8 groups cleanly.
      default_palette <- c(
        "#E41A1C", "#377EB8", "#4DAF4A", "#984EA3",
        "#FF7F00", "#A65628", "#F781BF", "#999999"
      )
      if (n_groups > length(default_palette)) {
        rlang::abort(
          paste0(
            "More than ", length(default_palette), " highlight groups require ",
            "explicit `colors`."
          )
        )
      }
      group_colors           <- default_palette[seq_len(n_groups)]
      names(group_colors)    <- group_names
    } else {
      # User-supplied colors: accept named or unnamed vector.
      if (is.null(names(colors))) {
        if (length(colors) < n_groups) {
          rlang::abort(
            "`colors` must have at least as many entries as `highlights` groups."
          )
        }
        group_colors        <- colors[seq_len(n_groups)]
        names(group_colors) <- group_names
      } else {
        missing <- setdiff(group_names, names(colors))
        if (length(missing) > 0) {
          rlang::abort(
            paste0(
              "The following highlight groups have no color entry: ",
              paste(missing, collapse = ", "), "."
            )
          )
        }
        group_colors <- colors[group_names]
      }
    }
  } else {
    group_colors <- character(0)
  }

  # --- Fetch ZCTA boundaries --------------------------------------------------
  zcta_sf <- fetch_zctas(state = state, year = year)

  # --- Assign highlight groups ------------------------------------------------
  # Build a lookup: zcta code -> group name.
  if (n_groups > 0) {
    lookup <- lapply(seq_len(n_groups), function(i) {
      data.frame(
        zcta  = as.character(highlights[[i]]),
        group = group_names[i],
        stringsAsFactors = FALSE
      )
    })
    lookup_df <- do.call(rbind, lookup)

    # Warn if any ZCTA appears in more than one group.
    dupes <- lookup_df$zcta[duplicated(lookup_df$zcta)]
    if (length(dupes) > 0) {
      rlang::warn(
        paste0(
          "The following ZCTAs appear in multiple highlight groups and will be ",
          "assigned to the last group listed: ",
          paste(unique(dupes), collapse = ", "), "."
        )
      )
      # Keep last occurrence for each duplicated ZCTA.
      lookup_df <- lookup_df[!duplicated(lookup_df$zcta, fromLast = FALSE) |
                               !duplicated(lookup_df$zcta, fromLast = TRUE), ]
      lookup_df <- lookup_df[!duplicated(lookup_df$zcta, fromLast = FALSE), ]
    }
  } else {
    lookup_df <- data.frame(zcta = character(0), group = character(0),
                            stringsAsFactors = FALSE)
  }

  # Join group assignments onto the spatial data.
  zcta_sf <- dplyr::left_join(
    zcta_sf,
    lookup_df,
    by = "zcta"
  )

  # Make `group` an ordered factor so ggplot2 legend order matches input order.
  if (n_groups > 0) {
    zcta_sf$group <- factor(zcta_sf$group, levels = group_names)
  }

  # --- Build fill scale -------------------------------------------------------
  fill_values <- c(group_colors)

  # --- Plot -------------------------------------------------------------------
  p <- ggplot2::ggplot(zcta_sf) +
    ggplot2::geom_sf(
      ggplot2::aes(fill = group),
      color    = border_color,
      linewidth = border_size,
      alpha    = ifelse(is.na(zcta_sf$group), 1, alpha)
    ) +
    ggplot2::scale_fill_manual(
      values   = fill_values,
      na.value = bg_fill,
      name     = NULL,
      drop     = FALSE
    ) +
    ggplot2::theme_void() +
    ggplot2::labs(title = title)

  if (!is.null(title)) {
    p <- p + ggplot2::theme(
      plot.title = ggplot2::element_text(hjust = 0.5, size = 14, face = "bold")
    )
  }

  p
}
