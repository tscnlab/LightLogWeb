#' @keywords internal
#' @aliases LightLogWeb-package
"_PACKAGE"

## usethis namespace: start
#' @import LightLogR
#' @import shiny
#' @import bslib
#' @importFrom rlang `%||%` .data
#' @importFrom dplyr across all_of arrange bind_rows coalesce count dense_rank distinct filter full_join group_by group_data group_indices group_keys group_rows group_vars left_join mutate n n_distinct new_grouped_df relocate select semi_join summarise tibble transmute ungroup
#' @importFrom stats median setNames
#' @importFrom utils head packageVersion tail
## usethis namespace: end
NULL

# Tidy evaluation in report tables and figures. The replay script also supplies
# its own colour tokens and metric settings when these functions run in R.
utils::globalVariables(c(
  ".day", "bin", "category", "comparison_known", "coverage", "dates", "day",
  "expected", "group", "high", "instant", "is.implicit", "level", "low", "met",
  "midpoint", "observed", "q1", "q3", "regular", "second", "state", "value",
  "metric_context", "ink_dark", "ink_light",
  # Rolling join operator interpreted only by dplyr::join_by().
  "closest"
))
