#' Expert elicitation data for NCCMA workshop November 2024
#'
#' A dataset containing the elicited data predicting the fraction of sites that
#' transition following management actions by year post deployment. This
#' dataset uses state and driver naming convention finalised in August 2026.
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
#' @author CSIRO Ecological Knowledge System Project Team
#' @usage data(NCCMA2024)
"NCCMA2024"

#' Expert elicitation data for BuMRG workshop November 2024
#'
#' A dataset containing the elicited data predicting the fraction of sites that
#' transition following management actions by year post deployment. This
#' dataset uses state and driver naming convention finalised in August 2026.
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
#' @author CSIRO Ecological Knowledge System Project Team
#' @usage data(BMRG2024)
"BMRG2024"
