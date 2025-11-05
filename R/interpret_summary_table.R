#' Interpret the Summary of a Causal Impact Model (Energy Delivered)
#'
#' This function takes a fitted CausalImpact model and returns a natural language
#' interpretation of the results, tailored specifically to the context of energy
#' delivered in kilowatt-hours (kWh).
#'
#' It summarises the estimated causal effect of an intervention on energy delivery
#' by comparing actual and predicted values, calculating the difference in both
#' absolute and relative terms, and assessing statistical significance.
#'
#' @param model A fitted \code{CausalImpact} object. This must contain a summary
#' table with expected columns such as \code{Actual}, \code{Pred}, \code{AbsEffect},
#' and \code{RelEffect}.
#' @param digits Integer. The number of decimal places to round numeric values
#' (default is 2).
#'
#' @return A character string that explains the impact of an intervention on
#' energy delivered in a format suitable for reports or automated summaries.
#'
#' @details
#' The output includes:
#' \itemize{
#'   \item Estimated average and total energy delivered during the post-intervention period
#'   \item Predicted values and confidence intervals assuming no intervention
#'   \item Estimated absolute and relative causal effect
#'   \item Daily average difference
#'   \item Statistical significance and interpretation of p-values
#' }
#'
#' Internally, the function uses helper functions to prettify numeric values,
#' detect "K", "M", or "B" suffixes, and scale values accordingly.
#'
#' @examples
#' \dontrun{
#'   model <- CausalImpact(data_ts, pre_period, post_period)
#'   summary_text <- InterpretSummaryTable(model)
#'   cat(summary_text)
#' }
#'
#' @importFrom magrittr %>%
#' @importFrom assertthat assert_that is.scalar
#' @export


interpret_summary_table <- function(model, digits = 2L) {
  # Composes a written interpretation of a given summary table
  # tailored to energy delivered (kWh) as the outcome.
  #
  # Args:
  #   summary: Data frame with summary statistics, as created within
  #            FitImpactModel().
  #   digits:  Number of digits to print for all numbers. Note that percentages
  #            are always rounded to whole numbers.
  #
  # Returns:
  #   A string summarizing the summary verbally, tailored to the context of
  #   energy delivered in kWh.

  IdentifyNumberAbbreviation <- function(abbreviated.number) {
    # Identifies the rounding thousand used in PrettifyNumber(). It is useful when
    # multiple numbers to be rounded at the same level.
    #
    # Args:
    #   abbreviated.number: Abbreviated number, as for example returned by
    #                       PrettifyNumber().
    #
    # Returns:
    #   "B", "M", "K", or "none"
    #
    # Examples:
    #   CausalImpact:::IdentifyNumberAbbreviation("123.5K")
    #   # [1] "K"

    letter <- substr(abbreviated.number, nchar(abbreviated.number),
                     nchar(abbreviated.number))
    letter[!is.element(letter, c("B", "M", "K"))] <- "none"
    return(letter)
  }

  PrettifyNumber <- function(x, letter = "", round.digits = 1L) {
    # Converts a number into heavily rounded human-readible format.
    #
    # Args:
    #   x:            Input scalar or vector of type numeric.
    #   letter:       Thousand value to round to. Possible values: "" (automatic),
    #                 "B" (billion), "M" (million), "K" (thousand), "none" (1).
    #   round.digits: Round the result to this number of decimal places if abs(x)
    #                 is at least 1 or <letter> is specified. If abs(x) is less
    #                 than 1, and if no <letter> is specified, <round.digits> is
    #                 interpreted as the number of significant digits.
    #
    # Returns:
    #   string of formatted values
    #
    # Examples:
    #   CausalImpact:::PrettifyNumber(c(0.123, 123, 123456))
    #   # [1] "0.1"    "123.0"  "123.5K"
    #   CausalImpact:::PrettifyNumber(3995, letter = "K", round.digits = 2)
    #   # [1] "4.00K"
    #   CausalImpact:::PrettifyNumber(1.234e-3, round.digits = 2)
    #   # [1] "0.0012"

    # Check input
    assert_that(is.numeric(x))
    assert_that(is.character(letter))
    assert_that(all(letter %in% c("", "B", "M", "K", "none")))
    assert_that(is.numeric(round.digits), round.digits[1] >= 0)
    round.digits <- as.integer(round.digits[1])

    letter <- rep(letter, length.out = length(x))
    PrettifySingleNumber <- function(x, letter, round.digits) {
      if (is.na(x) && !is.nan(x)) {
        return("NA")
      } else if (!is.finite(x)) {
        return(as.character(x))
      } else if ((letter == "" && abs(x) >= 1e9) || letter == "B") {
        return(sprintf("%0.*fB", round.digits, x / 1e9))
      } else if ((letter == "" && abs(x) >= 1e6) || letter == "M") {
        return(sprintf("%0.*fM", round.digits, x / 1e6))
      } else if ((letter == "" && abs(x) >= 1e3) || letter == "K") {
        return(sprintf("%0.*fK", round.digits, x / 1e3))
      } else if (abs(x) >= 1 || x == 0) {
        return(sprintf("%0.*f", round.digits, x))
      } else {
        # Calculate position of first non-zero digit after the decimal point
        first.nonzero <- - floor(log10(abs(x)))
        return(sprintf("%0.*f", round.digits + first.nonzero - 1, x))
      }
    }
    output <- sapply(seq_along(x), function(index) {
      PrettifySingleNumber(x[index], letter[index], round.digits)})
    return(output)
  }

  PrettifyPercentage <- function(x, round.digits = 0L) {
    # Converts a number into a nicely formatted percentage.
    #
    # Args:
    #  x:            Input scalar or vector of type numeric.
    #  round.digits: Round resulting percentage to this number of decimal places.
    #
    # Returns:
    #   vector of characters (same length as <vector>) of percentages
    #
    # Examples:
    #   CausalImpact:::PrettifyPercentage(c(-0.125, 0.2), 2)
    #   # [1] "-12.50%" "+20.00%"

    # Check input
    assert_that(all(is.finite(x)))
    assert_that(is.numeric(round.digits), is.scalar(round.digits),
                round.digits >= 0)
    round.digits <- as.integer(round.digits)

    return(sprintf("%+0.*f%%", round.digits, 100 * x))
  }



  convert_suffixed_number <- function(x) {
    multiplier <- rep(1, length(x))

    # Identify suffixes and assign appropriate multipliers
    multiplier[grepl("[Kk]$", x)] <- 1e3
    multiplier[grepl("[Mm]$", x)] <- 1e6
    multiplier[grepl("[Bb]$", x)] <- 1e9

    # Remove the suffix
    x_clean <- gsub("[KkMmBb]", "", x)

    # Convert and apply multiplier
    as.numeric(x_clean) * multiplier
  }

  summary = model$summary
  #intervention_length <- sum(is.na(model$model$bsts.model$original.series))


  # Prepare formatted numbers
  actual <- PrettifyNumber(summary$Actual, round.digits = digits) %>%
    convert_suffixed_number()
  letter <- IdentifyNumberAbbreviation(actual)
  pred <- PrettifyNumber(summary$Pred, letter, 2) %>%
    convert_suffixed_number()
  pred.lower <- PrettifyNumber(summary$Pred.lower, letter, digits) %>%
    convert_suffixed_number()
  pred.upper <- PrettifyNumber(summary$Pred.upper, letter, digits) %>%
    convert_suffixed_number()
  abs.effect <- PrettifyNumber(summary$AbsEffect, letter, digits)  %>%
    convert_suffixed_number()
  abs.effect.lower <- PrettifyNumber(summary$AbsEffect.lower, letter, digits)  %>%
    convert_suffixed_number()
  abs.effect.upper <- PrettifyNumber(summary$AbsEffect.upper, letter, digits)  %>%
    convert_suffixed_number()
  rel.effect <- PrettifyPercentage(summary$RelEffect)
  rel.effect.lower <- PrettifyPercentage(summary$RelEffect.lower)
  rel.effect.upper <- PrettifyPercentage(summary$RelEffect.upper)

  sig <- (! ((summary$RelEffect.lower[1] < 0) &&
               (summary$RelEffect.upper[1] > 0)))
  pos <- summary$RelEffect[1] > 0
  p <- summary$p[1]

  ci.coverage <- paste0(round((1 - summary$alpha[1]) * 100), "%")

  stmt <- NULL

  # Summarize averages
  stmt <- paste0(stmt, "\n\nDuring the post-intervention period, the average energy delivered was approximately ",
                 actual[1], " kWh. ", if (sig) "By contrast, in " else "In ",
                 "the absence of an intervention, the expected average energy delivered would have been ",
                 pred[1], " kWh, The ", ci.coverage, " confidence interval for this counterfactual prediction is [",
                 pred.lower[1], " kWh, ", pred.upper[1], " kWh]. Subtracting this prediction from the observed energy delivered yields an estimated causal effect of ",
                 abs.effect[1], " kWh, with a ", ci.coverage, " interval of [", abs.effect.lower[1], " kWh, ",
                 abs.effect.upper[1], " kWh].")

  # Summarize sums
  stmt <- paste0(stmt, "\n\nSumming up the individual data points during the post-intervention period (which can only sometimes be meaningfully interpreted), the total energy delivered was ",
                 actual[2], " kWh. ",
                 if (sig) "By contrast, had " else "Had ",
                 "the intervention not occurred, the expected total energy delivered would have been ",
                 pred[2], " kWh. The ", ci.coverage, " interval for this prediction is [",
                 pred.lower[2], " kWh, ", pred.upper[2], " kWh].")

  # Summarize relative numbers
  stmt <- paste0(stmt, "\n\nThe above results are presented in absolute terms. In relative terms, energy delivered ",
                 if (pos) "increased by " else "decreased by ", rel.effect[1],
                 ". The ", ci.coverage, " interval for this percentage change is [",
                 rel.effect.lower[1], " , ", rel.effect.upper[1], "].")

  # Comment on significance
  if (sig && pos) {
    stmt <- paste0(stmt, "\n\nThis indicates that the observed increase in energy delivered during the intervention period is statistically significant and unlikely to be due to random fluctuations. ",
                   "However, whether this increase is substantively meaningful depends on how the estimated effect of ",
                   abs.effect[1], " kWh aligns with the original goals of the intervention.")
  } else if (sig && !pos) {
    stmt <- paste0(stmt, "\n\nThis indicates that the observed decrease in energy delivered during the intervention period is statistically significant. ",
                   "If an increase was expected, it may be worth checking for anomalies in control variables that could have skewed the expected baseline.")
  } else if (!sig && pos) {
    stmt <- paste0(stmt, "\n\nAlthough energy delivered appears to have increased following the intervention, this effect is not statistically significant when considering the entire post-intervention period. ",
                   "Shorter time windows or specific days may still show significant differences if the lower bound of the impact time series exceeded zero.")
  } else if (!sig && !pos) {
    stmt <- paste0(stmt, "\n\nAlthough there appears to be a reduction in energy delivered following the intervention, the effect is not statistically significant and cannot be meaningfully interpreted.")
  }

  if (!sig) {
    stmt <- paste0(stmt, " The apparent change could be due to random fluctuations unrelated to the intervention. This is especially likely when the post-intervention period is too long (diluting the effect) or too short (not enough signal). ",
                   "Lack of a significant result can also stem from poor-quality control variables or insufficient correlation between those variables and energy delivered during the training period.")
  }

  if (p < summary$alpha[1]) {
    stmt <- paste0(stmt, "\n\nThe probability of observing this effect by chance is very low (Bayesian one-sided tail-area probability p = ",
                   round(p, 3), "). This supports the interpretation of a statistically significant causal effect.")
  } else {
    stmt <- paste0(stmt, "\n\nThe probability of observing this effect by chance is p = ", round(p, 3),
                   ". Therefore, the effect may be due to random noise and would not generally be considered statistically significant.")
  }

  return(stmt)
}


