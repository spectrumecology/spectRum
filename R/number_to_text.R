#' Convert Single-Digit Numbers to Text
#'
#' Converts numbers from 0 to 9 into their corresponding English words. Works
#' on numeric vectors **and** on character vectors, where every standalone
#' single digit found within the text is replaced by its word.
#'
#' @details
#' For **numeric** input, whole numbers from 0 to 9 are converted to words and
#' everything else (numbers >= 10, negatives, decimals) is returned as a
#' character string unchanged. `NA` stays `NA`.
#'
#' For **character** input, only *standalone* single digits are replaced. A
#' digit is left alone when it is part of a larger number or token, so the
#' following are **not** converted:
#'
#' * multi-digit numbers (`10`, `2025`) and decimals or thousands separators
#'   (`2.5`, `1,000`)
#' * ranges, times, dates and fractions (`5-10`, `3:30`, `1/2`)
#' * negatives (`-3`), currency (`$5`) and percentages (`5%`)
#' * digits attached to letters (`1st`, `A1`, `3D`, `COVID19`)
#'
#' Digits followed by a hyphenated word (e.g. `5-year-old`) *are* converted.
#' Zero is converted to `"no"`, to match the original behaviour of this
#' function.
#'
#' @param x A numeric vector, or a character vector (e.g. sentences or
#'   paragraphs of text). Factors are treated as character.
#' @param capitalise Logical. If `TRUE` (default), a converted number at the
#'   start of a string or sentence is capitalised (`"Five cats"`). Only used
#'   for character input.
#'
#' @return A character vector the same length as `x`. For numeric input, the
#'   number words (or original values as character). For character input, the
#'   original strings with single digits replaced by words.
#'
#' @examples
#' # Numeric input
#' number_to_text(c(0, 1, 5, 9, 10, 25))
#' # "no" "one" "five" "nine" "10" "25"
#'
#' # Text input
#' number_to_text("We saw 3 owls and 12 bats in 2 hours.")
#' # "We saw three owls and 12 bats in two hours."
#'
#' # Digits inside larger numbers, decimals, ranges, etc. are left alone
#' number_to_text("Sites 1st-5th had 2.5 ha, 10-15% cover and cost $5 at 3:30.")
#'
#' # Capitalised at the start of sentences (or turn off with capitalise = FALSE)
#' number_to_text("5 plots were burnt. 0 were weedy. We revisited 4.")
#' number_to_text("5 plots were burnt.", capitalise = FALSE)
#'
#' # Works across a whole vector of strings
#' number_to_text(c("1 quadrat", "8 transects and 20 plots", NA))
#'
#' @export
number_to_text <- function(x, capitalise = FALSE) {
  
  num_words <- c("no", "one", "two", "three", "four", "five",
                 "six", "seven", "eight", "nine")
  
  # ---- Numeric input -------------------------------------------------------
  if (is.numeric(x)) {
    out <- base::as.character(x)
    
    # Only whole numbers from 0 to 9 get converted (NA-safe)
    idx <- !is.na(x) & x >= 0 & x < 10 & x == floor(x)
    out[idx] <- num_words[x[idx] + 1]
    
    return(out)
  }
  
  # ---- Character input -----------------------------------------------------
  if (is.factor(x)) x <- base::as.character(x)
  if (!is.character(x)) {
    stop("`x` must be a numeric or character vector.")
  }
  
  # A single digit that is:
  #  - NOT preceded by a word char, '.', ',', ':', '/', '$', '%' or '-'
  #    (so it isn't part of a larger number, decimal, time, date, currency,
  #     negative or range)
  #  - NOT followed by a word char, '%', or a separator then a digit
  #    (so 1st, 5%, 2.5, 1,000, 3:30, 1/2, 5-10 are skipped)
  pattern <- "(?<![\\w.,:/$%-])[0-9](?![\\w%]|[.,:/-][0-9])"
  
  # Text before a match that means the match begins a sentence:
  # start of string, or after . ! ? (plus optional closing quote/bracket and
  # whitespace), allowing an opening quote/bracket directly before the digit.
  sentence_start <- "(^|[.!?][\"')\\]]*\\s+)[\"'(\\[]*$"
  
  replace_one <- function(s) {
    if (is.na(s)) return(NA_character_)
    
    m <- gregexpr(pattern, s, perl = TRUE)[[1]]
    if (m[1] == -1) return(s)  # no matches
    
    # Work from the last match to the first so earlier positions stay valid
    for (pos in rev(as.integer(m))) {
      word <- num_words[as.integer(substr(s, pos, pos)) + 1]
      
      if (capitalise && grepl(sentence_start, substr(s, 1, pos - 1), perl = TRUE)) {
        word <- paste0(toupper(substr(word, 1, 1)), substr(word, 2, nchar(word)))
      }
      
      s <- paste0(substr(s, 1, pos - 1), word, substr(s, pos + 1, nchar(s)))
    }
    s
  }
  
  vapply(x, replace_one, character(1), USE.NAMES = FALSE)
}