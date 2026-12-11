#' Convert Bearings to Compass Directions
#'
#' Converts numeric bearings (in degrees) into their corresponding
#' eight-point compass directions.
#'
#' Bearings are converted to the nearest 45-degree compass direction:
#' N, NE, E, SE, S, SW, W or NW.
#'
#' Bearings outside the 0-360 degree range are handled using modulo
#' arithmetic, allowing negative bearings and bearings greater than
#' 360 degrees.
#'
#' @param bearing A numeric vector of bearings in degrees, measured
#'   clockwise from north.
#'
#' @return A character vector of compass directions corresponding
#'   to the supplied bearings. Missing bearings return NA.
#'
#' @examples
#' bearings <- c(0, 45, 90, 135, 180, 225, 270, 315, 360)
#'
#' directions <- bearing_to_direction(bearings)
#'
#' # Example using spatial data
#' # nearest_town_coords <- sf::st_coordinates(
#' #   sf::st_centroid(towns[nearest_town, ])
#' # )
#' #
#' # bearings <- geosphere::bearing(
#' #   sf::st_coordinates(sre_sf),
#' #   nearest_town_coords
#' # )
#' #
#' # directions <- base::sapply(bearings, bearing_to_direction)
#'
#' @export

bearing_to_direction <- function(bearing) {
  
  directions <- c("N", "NE", "E", "SE", "S", "SW", "W", "NW", "N")
  
  index <- base::round(((bearing + 360) %% 360) / 45) + 1
  
  return(directions[index])
  
}
