#' Load Lookup Tables
#'
#' Nested in the function Map_EQ5D3L_EQ5D5L
#'
#' @returns list of mapping coefficient data frames
#' @export
#'
#' @examples
#'
#' \dontrun{
#'
#' }
#'
load_lookup_tables <- function(){

  # Load in lookup tables and country codes
  ###############################################################################
  #message("Loading lookup tables.")

  lookup_3to5 <- ukhlsclean::Lookup3L_to_5L %>%          # table with EQ5D-3L to EQ5D-5L
    mutate(Domain = str_c(X_Y3_1, X_Y3_2, X_Y3_3, X_Y3_4, X_Y3_5), # concatenate together as single string
           X_age = as.numeric(as.factor(X_age5grp)),               # make age a factor
           across(starts_with("X_U3"), ~ round(.x, 10)))           # round all scores to 10 decimal places

  lookup_5to3 <- ukhlsclean::Lookup5L_to_3L %>%          # table with EQ5D-5L to EQ5D-3L
    mutate(Domain = str_c(X_Y5_1, X_Y5_2, X_Y5_3, X_Y5_4, X_Y5_5), # concatenate together as single string
           X_age = as.numeric(as.factor(X_age5grp)),               # make age a factor
           across(starts_with("X_U5"), ~ round(.x, 10)))           # round all scores to 10 decimal places

  # Vector of strings
  country_strings <- c(
    "UK: United Kingdom",
    "JP: Japan",
    "KO: Korea",
    "NL: the Netherlands",
    "CH: China",
    "SP: Spain",
    "GE: Germany",
    "PK: Pakistan",
    "AU: Australia",
    "BE: Belgium",
    "CA: Canada",
    "DK: Denmark",
    "FR: France",
    "HU: Hungary",
    "IR: Iran",
    "IT: Italy",
    "MY: Malaysia",
    "PL: Poland",
    "PT: Portugal",
    "RO: Romania",
    "TW: Taiwan",
    "TH: Thailand",
    "TT: Trinidad and Tobago",
    "US: United States"
  )

  # Create dataframe and separate into code and country
  country_lookup <- tibble(full = country_strings) %>%
    separate(full, into = c("code", "country"), sep = ": ", extra = "merge")

  return(list(lookup_3to5, lookup_5to3, country_lookup))
}
