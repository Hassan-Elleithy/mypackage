#' Get age from Egyptian National ID (NID)
#'
#' Extracts the birthdate from an Egyptian National ID number
#' and calculates the current age in years.
#'
#' @param nid A character or numeric Egyptian National ID number (14 digits)
#'
#' @return A numeric value representing the person's age in years
#'
#' @examples
#' get_age_from_nid("29901011234567")  # born 1999
#' get_age_from_nid("30005151234567")  # born 2000
#'
#' @export
get_age_from_nid <- function(nid){

  nid <- as.character(nid)

  century_digit <- substr(nid, 1, 1)
  year          <- substr(nid, 2, 3)
  month         <- substr(nid, 4, 5)
  day           <- substr(nid, 6, 7)

  century <- ifelse(century_digit == "2", "19",
                    ifelse(century_digit == "3", "20", "18"))

  birthdate <- as.Date(paste0(century, year, "-", month, "-", day))

  age <- as.numeric(floor((Sys.Date() - birthdate) / 365.25))

  return(age)
}
