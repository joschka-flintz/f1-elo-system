#' @description Computes a weight per season that scales the Elo changes of all
#'              races in that season to correct for differing season lengths:
#'              w_y = (n_ref / n_y)^alpha, with n_y the number of races in
#'              season y.
#' @returns tibble with columns year, n_races, season_weight
#' @param data Race data. Output from 01_data_prep.R
#' @param race_ID name of the variable with unique race identifier
#' @param alpha strength of the correction. 0 = no correction (all weights 1),
#'              0.5 = equal amount of noise per season, 1 = equal total weight
#'              per season
#' @param n_ref reference season length. If NULL, the average number of races
#'              per season in data is used. Pass a fixed value to keep weights
#'              independent of the selected season range.

compute_season_weights <- function(data,
                                   race_ID = "raceId",
                                   alpha = 0,
                                   n_ref = NULL) {

  season_weights <-
    data %>%
    distinct(year, !!sym(race_ID)) %>%
    count(year, name = "n_races")

  if (is.null(n_ref)) {

    n_ref <- mean(season_weights$n_races)

  }

  season_weights %>%
    mutate(season_weight = (n_ref / n_races)^alpha)

}
