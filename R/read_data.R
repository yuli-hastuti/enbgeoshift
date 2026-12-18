#' Read predictors and responses from an Excel file
#'
#' @param path Path to the Excel file.
#' @param predictors Names of the predictor columns.
#' @param responses Names of the response columns.
#' @param sheet Sheet number or name.
#' @return List with data frames `x` (predictors) and `y` (responses).
#' @export
read_data <- function(path, predictors, responses, sheet = 1) {
  stopifnot(file.exists(path))
  d <- as.data.frame(readxl::read_xlsx(path, sheet = sheet))
  missing_cols <- setdiff(c(predictors, responses), names(d))
  if (length(missing_cols) > 0L) {
    stop("Columns not found: ", paste(missing_cols, collapse = ", "),
         call. = FALSE)
  }
  list(x = d[predictors], y = d[responses])
}
