#' Convert coordinates between coordinate reference systems
#'
#' Converts x/y coordinates from a data frame, `.csv`, `.xls` or `.xlsx` file
#' into another coordinate reference system (CRS). In addition to any numeric
#' (EPSG) output CRS, the function can produce:
#'
#' * **MGA coordinates with the correct zone for each point** (WA zones 49-51;
#'   `output_crs = "mga"`), and
#' * **degrees-minutes-seconds strings** (`output_crs = "dms"`).
#'
#' If `input_crs` is a character string it is treated as the name of a column
#' holding the MGA zone number (e.g. `50`) of each row, and every row is
#' converted from its own zone.
#'
#' @param data Either a data frame, or a file path to a `.csv`, `.xls` or
#'   `.xlsx` file.
#' @param xlsx_tab Name (or number) of the sheet to read when `data` is an
#'   Excel file. Use `NA` (the default) to read the first sheet. Ignored for
#'   data frames and `.csv` files.
#' @param x_col Name of the column containing the x values (eastings or
#'   longitude).
#' @param y_col Name of the column containing the y values (northings or
#'   latitude).
#' @param input_crs Either:
#'   * a **numeric** EPSG code describing the CRS of `x_col`/`y_col`
#'     (e.g. `28350` for GDA94 / MGA zone 50), or
#'   * a **character** string giving the name of a column that holds the MGA
#'     zone (49, 50, 51, ...) of each row. The EPSG code is derived as
#'     `28300 + zone` (GDA94 / MGA).
#' @param output_crs The CRS to convert to. Either:
#'   * a **numeric** EPSG code (default `4326`, WGS84 lat/long),
#'   * `"mga"` to return MGA eastings/northings in the correct zone for each
#'     point (WA only, zones 49-51, longitude 108-126 degrees E), or
#'   * `"dms"` to return degrees-minutes-seconds strings.
#'
#'   `"mga"` and `"dms"` are only available when `input_crs` is numeric.
#' @param output_file Path to a `.csv` file to write the result to, or `NA`
#'   (the default) to skip writing a file.
#'
#' @details
#' New columns are appended to the original data:
#'
#' | `output_crs`      | New columns                                    |
#' |-------------------|------------------------------------------------|
#' | numeric (EPSG)    | `X_<epsg>`, `Y_<epsg>`                         |
#' | `"mga"`           | `X_mga`, `Y_mga`, `Zone_mga`                   |
#' | `"dms"`           | `X_dms`, `Y_dms` (character, e.g. `"119°30`15\"E"`) |
#'
#' For `output_crs = "mga"`, points are assigned to zones by their longitude
#' (zone 49: 108-114, zone 50: 114-120, zone 51: 120-126 degrees E). Points
#' outside this range are dropped, and the output rows are ordered by zone
#' rather than by their original order.
#'
#' @return A data frame (without geometry) containing the original columns
#'   plus the converted coordinates. If `output_file` is supplied the data
#'   frame is also written to CSV and returned invisibly.
#'
#' @importFrom sf st_as_sf st_transform st_coordinates st_drop_geometry
#' @importFrom dplyr mutate bind_rows bind_cols rename %>%
#' @importFrom rlang := 
#' @importFrom readr read_csv write_csv
#' @importFrom openxlsx read.xlsx
#' @importFrom tools file_ext
#' @importFrom sp dd2dms
#'
#' @export
#'
#' @examples
#' # ---- Example data (MGA zone 50, GDA94 = EPSG:28350) -----------------------
#' # Four survey sites near the Chichester Ranges, plus one site far enough east
#' # that it falls in MGA zone 51 when converted to a per-zone MGA coordinate.
#' sites <- data.frame(
#'   Site     = c("A01", "A02", "A03", "A04", "A05"),
#'   Start.mE = c(655000, 660500, 671250, 689900, 928000),
#'   Start.mN = c(7_740_000, 7_745_500, 7_738_250, 7_751_000, 6_597_000)
#' )
#'
#' # 1. Data frame in, data frame out: MGA zone 50 -> WGS84 lat/long
#' convert_coords(
#'   data       = sites,
#'   x_col      = "Start.mE",
#'   y_col      = "Start.mN",
#'   input_crs  = 28350,
#'   output_crs = 4326
#' )
#'
#' # 2. Convert to degrees-minutes-seconds strings
#' convert_coords(
#'   data       = sites,
#'   x_col      = "Start.mE",
#'   y_col      = "Start.mN",
#'   input_crs  = 28350,
#'   output_crs = "dms"
#' )
#'
#' # 3. Convert to MGA with the correct zone for each point
#' #    (site A05 will be returned in zone 51)
#' convert_coords(
#'   data       = sites,
#'   x_col      = "Start.mE",
#'   y_col      = "Start.mN",
#'   input_crs  = 28350,
#'   output_crs = "mga"
#' )
#'
#' # 4. Convert to a specific different MGA zone (zone 51 = EPSG:28351)
#' convert_coords(
#'   data       = sites,
#'   x_col      = "Start.mE",
#'   y_col      = "Start.mN",
#'   input_crs  = 28350,
#'   output_crs = 28351
#' )
#'
#' # 5. Rows in mixed MGA zones: supply the zone column name as `input_crs`
#' mixed_zones <- data.frame(
#'   Site = c("B01", "B02", "B03"),
#'   Zone = c(50, 50, 51),
#'   E    = c(391000, 655000, 354000),
#'   N    = c(6_462_000, 7_740_000, 6_597_000)
#' )
#'
#' convert_coords(
#'   data       = mixed_zones,
#'   x_col      = "E",
#'   y_col      = "N",
#'   input_crs  = "Zone",   # name of the column holding the zone
#'   output_crs = 4326
#' )
#'
#' # 6. Read from a file and write the result to a .csv
#' in_csv  <- tempfile(fileext = ".csv")
#' out_csv <- tempfile(fileext = ".csv")
#' write.csv(sites, in_csv, row.names = FALSE)
#'
#' convert_coords(
#'   data        = in_csv,
#'   x_col       = "Start.mE",
#'   y_col       = "Start.mN",
#'   input_crs   = 28350,
#'   output_crs  = 4326,
#'   output_file = out_csv
#' )
#' head(read.csv(out_csv))
#'
#' # 7. Read from an Excel workbook (first sheet, or a named sheet)
#' if (requireNamespace("openxlsx", quietly = TRUE)) {
#'   in_xlsx <- tempfile(fileext = ".xlsx")
#'   openxlsx::write.xlsx(list(Sites = sites), in_xlsx)
#'
#'   # first sheet (xlsx_tab = NA)
#'   convert_coords(in_xlsx, x_col = "Start.mE", y_col = "Start.mN",
#'                  input_crs = 28350, output_crs = 4326)
#'
#'   # named sheet
#'   convert_coords(in_xlsx, xlsx_tab = "Sites", x_col = "Start.mE",
#'                  y_col = "Start.mN", input_crs = 28350, output_crs = 4326)
#' }


# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# FUNCTION ####
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

convert_coords <- function(data,
                           xlsx_tab = NA,
                           x_col,
                           y_col,
                           input_crs,
                           output_crs = 4326,
                           output_file = NA) {
  
  # NOTE: in a package, dependencies are declared in DESCRIPTION (Imports:
  # sf, sp, dplyr, readr, openxlsx, rlang, tools) and imported via the
  # roxygen tags above, so no library() calls are needed here.
  
  # ---- 1. Load the data ------------------------------------------------------
  if (is.character(data)) {
    # `data` is a file path: choose the reader based on the file extension
    ext <- tolower(tools::file_ext(data))
    
    if (ext == "csv") {
      df <- readr::read_csv(data, show_col_types = FALSE)
    } else if (ext %in% c("xlsx", "xls")) {
      # Use the requested sheet, otherwise default to the first
      sheet <- if (!is.na(xlsx_tab)) xlsx_tab else 1
      df <- openxlsx::read.xlsx(data, sheet = sheet)
    } else {
      stop("Unsupported file format. Use .csv, .xlsx, or .xls")
    }
  } else if (is.data.frame(data)) {
    df <- data
  } else {
    stop("Input must be a file path or a data frame.")
  }
  
  # ---- 2. Validate coordinate columns ---------------------------------------
  if (!all(c(x_col, y_col) %in% names(df))) {
    stop("Specified coordinate columns not found in the data.")
  }
  
  # ---- 3. Convert ------------------------------------------------------------
  
  if (is.numeric(input_crs)) {
    # ==== CASE A: input_crs is an EPSG code (all rows share one CRS) ==========
    
    if (is.numeric(output_crs)) {
      # ---- A1. Numeric EPSG -> numeric EPSG ----------------------------------
      # Build an sf object; remove = FALSE keeps the original x/y columns
      df_sf <- sf::st_as_sf(df, coords = c(x_col, y_col),
                            crs = input_crs, remove = FALSE)
      
      # Reproject to the requested CRS
      df_transformed <- sf::st_transform(df_sf, crs = output_crs)
      
      # Append new coordinate columns named after the output EPSG,
      # e.g. X_4326 / Y_4326, then drop the geometry column
      df_coords <- df_transformed %>%
        dplyr::mutate(
          !!paste0("X_", output_crs) := sf::st_coordinates(.)[, 1],
          !!paste0("Y_", output_crs) := sf::st_coordinates(.)[, 2]
        ) %>%
        sf::st_drop_geometry()
      
    } else if (output_crs == "mga") {
      # ---- A2. MGA with the correct zone for each point ----------------------
      # Zone boundaries by longitude (degrees E): zone 49 = 108-114,
      # zone 50 = 114-120, zone 51 = 120-126
      zone_boundaries <- c(108, 114, 120, 126)
      zone_epsgs      <- c(28349, 28350, 28351)  # GDA94 / MGA zones 49-51
      zone_numbers    <- c(49, 50, 51)
      
      mga_transformed_list <- list()
      
      # Convert everything to lat/long once so we can assign zones by longitude
      dat_sf <- sf::st_as_sf(df, coords = c(x_col, y_col),
                             crs = input_crs, remove = FALSE) |>
        sf::st_transform(4326)
      
      coords <- sf::st_coordinates(dat_sf)
      
      # Loop over zones, transforming only the points that fall within each
      for (i in seq_along(zone_epsgs)) {
        min_long <- zone_boundaries[i]
        max_long <- zone_boundaries[i + 1]
        
        # Subset points by longitude range (lower bound inclusive)
        dat_zone <- dat_sf[coords[, "X"] >= min_long & coords[, "X"] < max_long, ]
        
        # No points in this zone, move on
        if (nrow(dat_zone) == 0) next
        
        # Reproject this subset into its own MGA zone
        dat_transformed <- sf::st_transform(dat_zone, crs = zone_epsgs[i])
        
        # Pull out the new coordinates and tag them with the zone number
        coords_mga <- sf::st_coordinates(dat_transformed) %>%
          as.data.frame() %>%
          dplyr::mutate(Zone = zone_numbers[i])
        
        # Attach the new coordinates to the original attributes
        dat_df <- sf::st_drop_geometry(dat_transformed)
        mga_transformed_list[[i]] <- dplyr::bind_cols(dat_df, coords_mga)
      }
      
      # Stack the per-zone results and give the new columns clear names
      df_coords <- dplyr::bind_rows(mga_transformed_list) |>
        dplyr::rename(
          X_mga    = X,
          Y_mga    = Y,
          Zone_mga = Zone
        )
      
    } else if (output_crs == "dms") {
      # ---- A3. Degrees-minutes-seconds strings -------------------------------
      # First get decimal-degree lat/long (WGS84)
      dat_sf <- sf::st_as_sf(df, coords = c(x_col, y_col),
                             crs = input_crs, remove = FALSE) |>
        sf::st_transform(4326)
      
      dat_sf <- dat_sf %>%
        dplyr::mutate(
          lon_dms = sf::st_coordinates(.)[, 1],
          lat_dms = sf::st_coordinates(.)[, 2]
        ) %>%
        sf::st_drop_geometry()
      
      lat_vals <- dat_sf$lat_dms
      lon_vals <- dat_sf$lon_dms
      
      # sp::dd2dms returns S4 objects with @deg, @min, @sec slots
      lat_dms_obj <- sp::dd2dms(lat_vals, NS = TRUE)
      lon_dms_obj <- sp::dd2dms(lon_vals, NS = FALSE)
      
      # Hemisphere letter (N/S/E/W) is the last character of the text form
      lat_dms_chr <- as.character(lat_dms_obj)
      lon_dms_chr <- as.character(lon_dms_obj)
      lat_dir <- substr(lat_dms_chr, nchar(lat_dms_chr), nchar(lat_dms_chr))
      lon_dir <- substr(lon_dms_chr, nchar(lon_dms_chr), nchar(lon_dms_chr))
      
      # Assemble zero-padded strings: DD°MM`SS"H (latitude is 2-digit degrees,
      # longitude is 3-digit). Seconds are truncated to whole seconds.
      lat_dms_str <- paste0(
        formatC(lat_dms_obj@deg, width = 2, flag = "0"), "\u00b0",
        formatC(lat_dms_obj@min, width = 2, flag = "0"), "`",
        formatC(floor(lat_dms_obj@sec), width = 2, flag = "0"), "\"",
        lat_dir
      )
      
      lon_dms_str <- paste0(
        formatC(lon_dms_obj@deg, width = 3, flag = "0"), "\u00b0",
        formatC(lon_dms_obj@min, width = 2, flag = "0"), "`",
        formatC(floor(lon_dms_obj@sec), width = 2, flag = "0"), "\"",
        lon_dir
      )
      
      # Append to the original (untransformed) data
      df_coords <- df %>%
        dplyr::mutate(
          X_dms = lon_dms_str,
          Y_dms = lat_dms_str
        )
      
    } else {
      stop("`output_crs` must be a numeric EPSG code, \"mga\" or \"dms\".")
    }
    
  } else if (is.character(input_crs) && input_crs %in% names(df)) {
    # ==== CASE B: input_crs names a column holding each row's MGA zone ========
    zone_col <- input_crs
    unique_zones <- unique(df[[zone_col]])
    mga_transformed_list <- list()
    
    if (!is.numeric(output_crs)) {
      stop("When `input_crs` is a zone column, `output_crs` must be a numeric EPSG code.")
    }
    
    # Handle each zone separately because each has a different source CRS
    for (zone in unique_zones) {
      # GDA94 / MGA zone N has EPSG code 28300 + N
      epsg <- 28300 + as.integer(zone)
      df_zone <- df[df[[zone_col]] == zone, ]
      
      # Skip empty groups or zones that couldn't be parsed
      if (nrow(df_zone) == 0 || is.na(epsg)) next
      
      # Build sf in the zone's CRS and reproject to the output CRS
      df_zone_sf <- sf::st_as_sf(df_zone, coords = c(x_col, y_col),
                                 crs = epsg, remove = FALSE)
      df_zone_transformed <- sf::st_transform(df_zone_sf, crs = output_crs)
      
      df_zone_coords <- df_zone_transformed %>%
        dplyr::mutate(
          !!paste0("X_", output_crs) := sf::st_coordinates(.)[, 1],
          !!paste0("Y_", output_crs) := sf::st_coordinates(.)[, 2]
        ) %>%
        sf::st_drop_geometry()
      
      mga_transformed_list[[as.character(zone)]] <- df_zone_coords
    }
    
    # Recombine the zones into one data frame
    df_coords <- dplyr::bind_rows(mga_transformed_list)
    
  } else {
    stop("`input_crs` must be a numeric EPSG code, or the name of a zone column in `data`.")
  }
  
  # ---- 4. Output -------------------------------------------------------------
  # Optionally write to CSV (returns the data invisibly in that case)
  if (!is.na(output_file)) {
    readr::write_csv(df_coords, output_file)
    message("File written to: ", output_file)
    return(invisible(df_coords))
  }
  
  df_coords
}