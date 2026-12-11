#' EQ-5D Coefficient Matrix
#'
#' Matrix of coefficients used to calculate EQ-5D domains from the SF-12.
#' \href{https://www.herc.ox.ac.uk/downloads/downloads-supporting-material-1/sf-12-responses-and-eq-5d-utility-values}{SF-12 Responses and EQ-5D Utility Values}
#'
"CoefficientMatrix"

#' Coefficients Mapping EQ-5D-3L to 5L
#'
#' Coefficients used to map EQ-5D 3L to 5L.
#' \href{https://sheffield.ac.uk/nice-dsu/methods-development/mapping-eq-5d-5l-3l?googsrc=ai-uk}{Sheffield NICE DSU}
#'
"Lookup3L_to_5L"

#' Coefficients Mapping EQ-5D-5L to 3L
#'
#' Coefficients used to map EQ-5D 5L to 3L.
#' \href{https://sheffield.ac.uk/nice-dsu/methods-development/mapping-eq-5d-5l-3l?googsrc=ai-uk}{Sheffield NICE DSU}
#'
"Lookup5L_to_3L"


#' Population Counts
#'
#' Understanding Society weights are scaled to a mean of 1 among the relevant sample. Population count data can be used with the
#' calendar year datasets to scale up totals to the population. Data are obtained from the Office for National Statistics
#' mid-year population estimates. Stratified by calendar year (2020 and 2021) UK nation, single year of age, and sex.
#'
#' @source \href{https://www.ons.gov.uk/peoplepopulationandcommunity/populationandmigration/populationestimates/datasets/populationestimatesforukenglandandwalesscotlandandnorthernireland}{ONS mid-year population estimates}
#'
"PopulationCounts"

#' Monthly Retail Price Index
#'
#' Monthly RPI inflation series with a base month of January 2026. Data are obtained from the
#' \href{https://www.ons.gov.uk/generator?format=xls&uri=/economy/inflationandpriceindices/timeseries/cdko/mm23}{ONS website}
#' and the data were last updated 07-Dec-2026. Data are available up to Oct-2026.
#'
#' @format A data frame with 953 observations and 3 variables.
#' \describe{
#'     \item{year}{}
#'     \item{month}{}
#'     \item{index}{}
#' }
"rpi"

#' Monthly Consumer Price Index
#'
#' Monthly CPIH inflation series with a base month of January 2026. Data are obtained from the
#' \href{https://www.ons.gov.uk/economy/inflationandpriceindices/timeseries/l522/mm23}{ONS website}
#' and the data were last updated 07-Dec-2026. Data are available up to Oct-2026.
#'
#' @format A data frame with 466 observations and 3 variables.
#' \describe{
#'     \item{year}{}
#'     \item{month}{}
#'     \item{index}{}
#' }
"cpih"

