#' Spectrum ggplot2 Theme
#'
#' Applies the standard Spectrum Ecology formatting to ggplot2 plots,
#' including consistent panel formatting, axis text, legends and facet
#' labels.
#'
#' Uses ggtext to support Markdown formatting in plot text elements and
#' the Segoe UI Light font for consistent typography.
#'
#' The Segoe UI Light font is registered automatically if it is not
#' already registered. Font registration uses Windows font file paths,
#' so the custom font formatting is Windows-specific.
#'
#' @return A ggplot2 theme object that can be added to a ggplot using `+`.
#'
#' @seealso [ggplot2::theme()], [ggtext::element_markdown()]
#'
#' @importFrom systemfonts register_font system_fonts
#' @importFrom ggplot2 theme element_blank element_rect
#' @importFrom grid unit
#'
#' @export

spectrum_gg_theme <- function() {
  
  font_files <- c(
    "C:/Windows/Fonts/segoeuil.ttf",
    "C:/Windows/Fonts/segoeuisl.ttf",
    "C:/Windows/Fonts/seguili.ttf",
    "C:/Windows/Fonts/seguisli.ttf"
  )
  
  # Default font
  font_family <- "Arial"
  
  # Register Segoe UI Light if all font files are available
  if (all(file.exists(font_files))) {
    
    tryCatch({
      
      if (!("Segoe UI Light" %in% systemfonts::system_fonts()$family)) {
        
        systemfonts::register_font(
          name       = "Segoe UI Light",
          plain      = font_files[1],
          bold       = font_files[2],
          italic     = font_files[3],
          bolditalic = font_files[4]
        )
      }
      
      font_family <- "Segoe UI Light"
      
    }, error = function(e) {
      message("Unable to register Segoe UI Light. Using Arial instead.")
    })
    
  } else {
    
    message("Segoe UI Light font files not found. Using Arial instead.")
    
  }
  
  ggplot2::theme(plot.background = element_blank(),
        panel.background = ggplot2::element_blank(),
        panel.border = ggplot2::element_rect(color = "black", fill = NA),
        panel.spacing = grid::unit(0.5, "lines"),
        axis.line = ggplot2::element_blank(),
        panel.grid = ggplot2::element_blank(),
        strip.placement = 'outside',
        strip.background = ggplot2::element_rect(color = "black",  fill = NULL),
        strip.text.x = ggtext::element_markdown(family = font_family, size = 8, colour = "black"),
        strip.text.y = ggtext::element_markdown(family = font_family, size = 8, colour = "black"),
        axis.text.x = ggtext::element_markdown(family = font_family, size = 8, colour = "black"),
        axis.text.y = ggtext::element_markdown(family = font_family, size = 8, colour = "black"),
        axis.ticks.x = ggplot2::element_blank(),
        legend.position = "bottom",
        legend.title = ggplot2::element_blank(),
        legend.background = ggplot2::element_rect(color = NA),
        legend.text = ggtext::element_markdown(family = font_family, size = 8, colour = "black"),
        axis.title = ggtext::element_markdown(family = font_family, size = 8,colour = "black", face = "bold")
  )
  
}
