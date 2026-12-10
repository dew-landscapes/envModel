

#' Calculate metrics
#'
#' Returns a range of `yardstick` metrics.
#'
#' @param pred_df Dataframe of `truth` and `pred`icted classes for each case.
#'
#' @return Tibble of metrics.
#' @export
#'
#' @examples
get_conf_metrics <- function(pred_df) {

  pred_df <- pred_df |>
    dplyr::mutate(pred = factor(pred, levels = levels(pred_df$truth)))

  mets <- yardstick::conf_mat(pred_df
                              , truth
                              , pred
                              ) |>
    summary() |>
    dplyr::select(.metric,.estimate) |>
    tidyr::pivot_wider(names_from = ".metric"
                       , values_from = ".estimate"
                       )

  if("prob" %in% names(pred_df) & length(unique(pred_df$truth)) == 2) {

    mets$roc_auc <- yardstick::roc_auc_vec(pred_df$truth
                                           , estimate = pred_df$prob
                                           , event_level = "second"
                                           )

    mets$pr_auc <- yardstick::pr_auc_vec(pred_df$truth
                                         , estimate = pred_df$prob
                                         , event_level = "second"
                                         )

  }

  return(mets)

}
