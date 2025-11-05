#' Perform Causal Impact Analysis on Energy Delivery Data
#'
#' This function conducts a Bayesian structural time series analysis to estimate the
#' causal impact of an intervention (e.g. price change, app release) on energy delivered,
#' using the \code{CausalImpact} package. It visualises the actual vs predicted energy
#' delivered and outputs an interpretation of statistical significance.
#'
#' @param energy_data A data frame containing energy delivery data, with columns:
#' \code{date}, \code{site}, and \code{energy_delivered_kwh}. If not supplied,
#' it defaults to the output of \code{\link{read_energy_data}}.
#' @param cutoff_date A Date object representing the intervention date. This date
#' splits the pre- and post-intervention periods.
#' @param include_model Logical. If TRUE, includes the full \code{CausalImpact} model
#' object in the output list. Defaults to FALSE.
#'
#' @return A named list with the following elements:
#' \describe{
#'   \item{\code{plot}}{A ggplot2 object showing the actual and predicted values,
#'   including a 95\% confidence interval.}
#'   \item{\code{report}}{A plain text summary of the CausalImpact results.}
#'   \item{\code{model} (optional)}{The full \code{CausalImpact} object if
#'   \code{include_model = TRUE}.}
#' }
#'
#' @details
#' The function:
#' \enumerate{
#'   \item Aggregates daily energy delivered, removing the latest (possibly incomplete) day.
#'   \item Splits the data into pre- and post-intervention periods.
#'   \item Fits a Bayesian structural time series model.
#'   \item Extracts and visualises the causal effect.
#' }
#'
#' @import dplyr
#' @import ggplot2
#' @import lubridate
#' @import CausalImpact
#' @importFrom magrittr %>%
#' @importFrom htmltools HTML
#' @export
impact_analysis <- function(energy_data = read_energy_data(),
                            cutoff_date,
                            include_model = FALSE) {

  if (!inherits(cutoff_date, "Date")) {
    stop("`cutoff_date` must be a Date object. Use as.Date('YYYY-MM-DD').")
  }

  energy_data <- energy_data %>%
    dplyr::mutate(date = lubridate::ymd(date)) %>%
    dplyr::filter(date < max(date)) %>%
    dplyr::group_by(date) %>%
    dplyr::summarise(energy_delivered_kwh = sum(energy_delivered_kwh, na.rm = TRUE)) %>%
    dplyr::mutate(Period = ifelse(date < cutoff_date, "pre_intervention", "post_intervention"))

  end_date <- max(energy_data$date)

  energy_data$Date_Index <- as.numeric(difftime(energy_data$date, min(energy_data$date), units = "days"))

  pre_period <- c(1, as.numeric(difftime(cutoff_date, min(energy_data$date), units = "days")))
  post_period <- c(pre_period[2] + 1, as.numeric(difftime(end_date, min(energy_data$date), units = "days")))

  impact_data <- energy_data %>%
    dplyr::select(energy_delivered_kwh) %>%
    as.ts()

  ci <- CausalImpact(impact_data, pre_period, post_period)

  p_value <- ci$summary$p[1]
  interpretation <- if (p_value < 0.05) {
    paste("Statistically significant change detected (p =", round(p_value, 4), ").")
  } else {
    paste("No statistically significant change (p =", round(p_value, 4), ").")
  }

  ci_df <- data.frame(
    Date = energy_data$date,
    Actual = ci$series$response,
    Predicted = ci$series$point.pred,
    Lo95 = ci$series$point.pred.lower,
    Hi95 = ci$series$point.pred.upper
  )

  p_causal_impact <- ci_df %>%
    ggplot(aes(x = Date)) +
    geom_line(aes(y = Actual, color = "Actual"), size = 1) +
    geom_line(aes(y = Predicted, color = "Predicted"), linetype = "dashed", size = 1) +
    geom_ribbon(aes(ymin = Lo95, ymax = Hi95, fill = "95% CI"), alpha = 0.2) +
    geom_vline(xintercept = cutoff_date, linetype = "dashed", color = "black") +
    labs(
      title = paste("Impact Analysis Since", format(cutoff_date)),
      subtitle = paste("Causal Impact Analysis:", interpretation),
      caption = "This plot shows the results of a Bayesian Structural Time Series model comparing the actual energy delivered (solid line)\n
               to a predicted counterfactual (dashed line) before and after an intervention. The shaded area represents the 95% confidence interval\n
               for the predicted values. A significant difference between the actual and predicted values indicates a causal impact, with the p-value\n
               quantifying the probability that this difference occurred by chance. The vertical dashed line marks the intervention date.",
      x = "Date",
      y = "Total Energy Delivered (kWh)",
      color = "Legend",
      fill = "Legend"
    ) +
    scale_fill_viridis_d() +
    scale_color_viridis_d() +
    theme_minimal() +
    theme(plot.caption = element_text(size = 10, face = "italic"))

  outputs <- list(
    "plot" = p_causal_impact,
    "report" = htmltools::HTML(ci$report)
  )

  if (include_model) {
    outputs$model <- ci
  }

  return(outputs)
}
