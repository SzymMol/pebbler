#' Ignore unused imports
#'
#' Avoid disturbing Import notes when running devtools::check()
#'
#' @returns NULL object
#' @examples
#' pebbler:::ignore_unused_imports()

ignore_unused_imports <- function() {
  DT::addRow
  ggrepel::element_text_repel
  plotly::add_annotations
  readr::as.col_spec
  scales::abs_area
  tidyr::all_of
  return()
}
