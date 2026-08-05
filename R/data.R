#' Expert elicitation data for NCMMA workshop November 2024
#'
#' A dataset containing the elicited data predicting the fraction of sites that
#' transition following management actions by year post deployment.
#'
#' @format ## `NCMMA2024`
#' A data frame with 654 rows and 9 variables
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
#' @name NCMMA2024
#' @author CSIRO Ecological Knowledge System Project Team
#' @usage data(NCMMA2024)
"NCMMA2024"

#' Expert elicitation data for BuMRG workshop November 2024
#'
#' A dataset containing the elicited data predicting the fraction of sites that
#' transition following management actions by year post deployment.
#'
#' @format ## `BMRG2024`
#' A data frame with 292 rows and 9 variables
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
#' @author CSIRO Ecological Knowledge System Project Team
#' @usage data(BMRG2024)
"BMRG2024"
