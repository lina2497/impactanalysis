#' Read Energy Delivered Data
#'
#' Loads and processes total energy delivered data from a local Excel file.
#'
#' This function reads the energy delivery data from an Excel file located at
#' `~/MDIP/Energy_Delivered.xlsx`. It assumes the file has three columns in the order:
#' date, site, and energy delivered in kWh. It drops any rows with missing values and
#' renames the columns to `date`, `site`, and `energy_delivered_kwh`.
#'
#' @return A tibble with three columns:
#' \describe{
#'   \item{date}{Date of the energy delivery (class `Date`)}
#'   \item{site}{Site identifier (class `character`)}
#'   \item{energy_delivered_kwh}{Amount of energy delivered in kWh (class `numeric`)}
#' }
#'
#' @importFrom readxl read_excel
#' @importFrom tidyr drop_na
#' @importFrom magrittr %>%
#' @importFrom purrr set_names
#' @export
read_energy_data <- function() {
  energy_delivered_total <- read_excel("~/MDIP/Energy_Delivered.xlsx",
                                       col_types = c("date", "text", "numeric")) %>%
    tidyr::drop_na() %>%
    purrr::set_names(c("date", "site", "energy_delivered_kwh"))
  return(energy_delivered_total)
}
