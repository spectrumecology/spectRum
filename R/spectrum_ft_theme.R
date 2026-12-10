#' Spectrum flextable Formatting
#'
#' Applies consistent Spectrum Ecology formatting to flextable tables,
#' including header colours, font styling, text size, spacing and borders.
#'
#' Uses the Segoe UI Light font for consistent typography and applies
#' a green header background with white, bold text.
#'
#' @param ft A flextable object to format.
#'
#' @return A formatted flextable object.
#'
#' @seealso [flextable::flextable()], [flextable::theme_vanilla()]
#'
#' @importFrom flextable theme_vanilla bg color bold font fontsize
#'   line_spacing padding border_outer border_inner
#' @importFrom officer fp_border
#'
#' @export

spectrum_ft_theme <- function(ft) {
  
  ft |>
    flextable::theme_vanilla() |>
    flextable::bg(
      part = "header",
      bg = grDevices::rgb(92, 139, 128, maxColorValue = 255)
    ) |>
    flextable::color(part = "header", color = "white") |>
    flextable::bold(part = "header", bold = TRUE) |>
    flextable::font(part = "all", fontname = "Segoe UI Light") |>
    flextable::fontsize(size = 11, part = "all") |>
    flextable::line_spacing(part = "all", space = 1) |>
    flextable::padding(part = "body", padding = 1) |>
    flextable::border_outer(
      border = officer::fp_border(
        color = grDevices::rgb(191, 191, 191, maxColorValue = 255),
        width = 0.5
      )
    ) |>
    flextable::border_inner(
      border = officer::fp_border(
        color = grDevices::rgb(191, 191, 191, maxColorValue = 255),
        width = 0.5
      )
    )
  
}
