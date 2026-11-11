#' Expert elicitation data for NCCMA workshop November 2024
#'
#' A dataset containing the elicited data predicting the fraction of sites that
#' transition following management actions by year post deployment. The EKS
#' dataset released on 30 October 2026 is revised from an earlier 2025 edition
#' with updated and corrected ecosystem state and driver names.
#'
#' @format ## `NCCMA2024`
#' A data frame with 654 rows and 8 variables
#' \describe{
#'  \item{AliasID}{aliased identification code of expert}
#'  \item{EcosystemType}{name of ecosystem type}
#'  \item{StartingState}{initial state of ecosystem}
#'  \item{EndingState}{ending state of ecosystem that is target of management
#'     action or driver}
#'  \item{Driver}{management action}
#'  \item{TransitionTime}{time in years since deployment of driver}
#'  \item{FracLo}{lower tertile estimate of transition fraction}
#'  \item{FracHi}{higher tertile estimate of transition fraction}
#' }
#' @docType data
#' @keywords datasets
#' @name NCCMA2024
#' @source Richards, Anna; Good, Megan; Murphy, Helen; Bugnot, Ana; Butler, Don;
#' Fitch, Peter; Fraser, Jodie; Hosack, Geoff; Moran, Catherine; Munroe,
#' Samantha; Prober, Suzanne; Rochelmeyer, Ellen; Saunders, Megan; Tetreault
#' Campbell, Sally; Williams, Kristen (2025): Ecological Knowledge System:
#' Regional Pilot State and Transition Models. v5. CSIRO. Data Collection.
#' <https://doi.org/10.25919/dzz4-y286>. Release date 30 October 2026.
#' @usage data(NCCMA2024)
"NCCMA2024"

#' Expert elicitation data for BMRG workshop November 2024
#'
#' A dataset containing the elicited data predicting the fraction of sites that
#' transition following management actions by year post deployment. The EKS
#' dataset released on 30 October 2026 is revised from an earlier 2025 edition
#' with updated and corrected ecosystem state and driver names.
#'
#' @format ## `BMRG2024`
#' A data frame with 292 rows and 8 variables
#' \describe{
#'  \item{AliasID}{aliased identification code of expert}
#'  \item{EcosystemType}{name of ecosystem type}
#'  \item{StartingState}{initial state of ecosystem}
#'  \item{EndingState}{ending state of ecosystem that is target of management
#'     action or driver}
#'  \item{Driver}{management action}
#'  \item{TransitionTime}{time in years since deployment of driver}
#'  \item{FracLo}{lower tertile estimate of transition fraction}
#'  \item{FracHi}{higher tertile estimate of transition fraction}
#' }
#' @docType data
#' @keywords datasets
#' @name BMRG2024
#' @source Richards, Anna; Good, Megan; Murphy, Helen; Bugnot, Ana; Butler, Don;
#' Fitch, Peter; Fraser, Jodie; Hosack, Geoff; Moran, Catherine; Munroe,
#' Samantha; Prober, Suzanne; Rochelmeyer, Ellen; Saunders, Megan; Tetreault
#' Campbell, Sally; Williams, Kristen (2025): Ecological Knowledge System:
#' Regional Pilot State and Transition Models. v5. CSIRO. Data Collection.
#' <https://doi.org/10.25919/dzz4-y286>. Release date 30 October 2026.
#' @usage data(BMRG2024)
"BMRG2024"
