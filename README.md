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

## Contributing: adding a function and releasing an update

This procedure is for Spectrum staff with write access to the repository. Outsiders are welcome to open an [issue](https://github.com/spectrumecology/spectRum/issues) to report a bug or suggest a function.

Never commit straight to `main`. Always work on a branch and merge it once the checks pass. Run the R commands in the **console** and the git commands in the RStudio **Terminal** tab (or use the RStudio **Git** tab).

### 1. Get the latest code and create a branch

Move to main, pull, and create a branch.

```
git checkout main
git pull
git checkout -b add-my-function
```

Use a short, descriptive branch name, e.g. `add-clean-spectra` or `fix-mean-absorbance`.

### 2. Write the function

- Save it in the `R/` folder. One file per function (or per group of related functions) is easiest, e.g. `R/clean_spectra.R`.
- Do not use `library()` or `require()`. Call other packages with `::`, e.g. `dplyr::filter()`.
- If your function needs a package that spectRum doesn't already use, declare it:

```r
usethis::use_package("dplyr")
```

### 3. Document the function with roxygen

Put a roxygen block directly above the function. In RStudio, click inside the function and press **Ctrl+Alt+Shift+R** to insert a template. Then fill it in:

```r
#' Calculate the mean absorbance of a spectrum
#'
#' Returns the mean absorbance across a wavelength range.
#'
#' @param spectrum A data frame with columns `wavelength` and `absorbance`.
#' @param min_wl Lower wavelength bound in nm. Defaults to 400.
#' @param max_wl Upper wavelength bound in nm. Defaults to 700.
#'
#' @return A single numeric value.
#'
#' @examples
#' df <- data.frame(wavelength = 400:700, absorbance = runif(301))
#' mean_absorbance(df)
#'
#' @export
mean_absorbance <- function(spectrum, min_wl = 400, max_wl = 700) {
  # ...
}
```

Checklist:

- A one-line title, then a short description.
- One `@param` for every argument.
- `@return` describing what comes back.
- `@examples` that actually run.
- `@export` so users can call the function after `library(spectRum)`. Leave it off for internal helper functions.

### 4. Build the documentation

```r
devtools::document()      # Ctrl+Shift+D
```

This creates the help file in `man/` and updates `NAMESPACE`. Do not edit those two by hand. Check the help page looks right:

```r
?mean_absorbance
```

### 5. Test and check

```r
devtools::load_all()      # Ctrl+Shift+L: loads your changes so you can try the function
devtools::test()          # runs any tests
devtools::check()         # Ctrl+Shift+E: full package check
```

Aim for **0 errors, 0 warnings**. Fix any problems, and re-run `devtools::document()` if you change the roxygen comments.

### 6. Commit your changes

Commit small, logical chunks with a clear message.

```
git status
git add R/ man/ NAMESPACE DESCRIPTION
git commit -m "Add mean_absorbance() function"
```

Or in RStudio: **Git** tab > tick the files > **Commit** > write a message > **Commit**.

### 7. Update the version number

Do this once, when the work is ready to release. For a new function, bump the **minor** version:

```r
usethis::use_version("minor")     # e.g. 0.1.0 -> 0.2.0
```

Use `"patch"` for bug fixes (0.1.0 -> 0.1.1) and `"major"` for changes that break existing code (0.1.0 -> 1.0.0).

Add a line describing the change under the new version heading in `NEWS.md`, then commit:

```
git add DESCRIPTION NEWS.md
git commit -m "Bump version to 0.2.0"
```

### 8. Push the branch

```
git push -u origin add-my-function
```

(After the first push, `git push` is enough.)

### 9. Merge into main

1. On GitHub, open the repository and click **Compare & pull request** for your branch.
2. Give it a title and a short description of what changed.
3. Ask a colleague to review it, and wait for the checks to pass.
4. Click **Merge pull request**, then **Delete branch**.

Staff receive the update only once it is merged into `main`, because the install script reads the version number from there.

### 10. Tidy up locally

Move back to main, pull, delete your branch.

```
git checkout main
git pull
git branch -d add-my-function
```

### 11. Confirm the update reaches staff

Restart R, then run the install and update script at the top of this README. It should install the new version. Check with:

```r
packageVersion("spectRum")
```

### Quick reference

| Step | Command |
|------|---------|
| New branch | `git checkout -b branch-name` |
| Build docs | `devtools::document()` |
| Check package | `devtools::check()` |
| Bump version | `usethis::use_version("minor")` |
| Commit | `git add ...` then `git commit -m "message"` |
| Push | `git push -u origin branch-name` |
| Merge | Pull request on GitHub |

### If something goes wrong

- **`check()` reports an undocumented argument:** add the missing `@param` and re-run `devtools::document()`.
- **"no visible global function definition":** you used a function from another package without `pkg::` or `usethis::use_package()`.
- **Merge conflict:** run `git pull origin main` on your branch, open the conflicted files, keep the correct lines, remove the `<<<<<<<` markers, then commit.
- **Update not showing for staff:** check the version in `DESCRIPTION` on `main` is higher than their installed version, and ask them to restart R before updating.