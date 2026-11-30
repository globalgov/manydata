#' Functions that have been renamed, superseded, or are no longer working
#' 
#' `r lifecycle::badge("deprecated")`
#' Generally these functions have been superseded or renamed.
#' Upon using them, a message is provided directing the user to the new function.
#' However, at this stage of package development,
#' we generally clear older defunct functions at each minor release,
#' and so you are strongly encouraged to use the new functions/names/syntax
#' wherever possible and update your scripts accordingly.
#' @name defunct
#' @keywords internal
NULL

#' @describeIn defunct Removed on 2026-10-02.
#' @export
code_extend_glove <- function(titles, var, req_f1 = 0.80, rarity_threshold = 8) {
  .Defunct("manydata::code_extend_dfm()", package = "manydata")
}
