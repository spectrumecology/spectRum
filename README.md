# spectRum

This package contains helper functions used throughout the business, Spectrum Ecology & Spatial. It is public, and these functions can be used by anyone.

## Install and update

Run the following in the R console. It installs spectRum if it is missing, and updates it if a newer version is available.

```r
install.packages("pak")
library(pak)
url <- "https://raw.githubusercontent.com/spectrumecology/spectRum/main/DESCRIPTION"

if (length(setdiff("spectRum", rownames(installed.packages())))) pak::pkg_install("spectrumecology/spectRum")

latest <- package_version(read.dcf(url(url), fields = "Version")[1, 1])
current <- tryCatch(packageVersion("spectRum"), error = function(e) NULL)

if (is.null(current) || latest > current) {
  message("Installing spectRum ", latest, "...")
  pak::pkg_install("spectrumecology/spectRum")
} else {
  message("spectRum ", current, " is up to date.")
}
```