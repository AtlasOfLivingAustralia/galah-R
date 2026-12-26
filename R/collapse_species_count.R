#' Internal function to compute for species counts
#' @noRd
#' @keywords Internal
collapse_species_count <- function(.query){
  if(!is.null(.query$request$group_by)){
    collapse_occurrences_count_atlas_groupby_crossed(.query)
  }else{
    .query$url <- tibble::tibble(url = .query$url)
    .query
  }
}
