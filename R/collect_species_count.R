#' Internal function to collect counts for species
#' @noRd
#' @keywords Internal
collect_species_count <- function(.query,
                                  call = rlang::caller_env()){
  result <- query_API(.query, error_call = call)
  counts <- purrr::map(result, extract_species_count) |> 
    unlist()
  if(ncol(.query$url) > 1){
    .query |>
      purrr::pluck("url") |>
      dplyr::select(-url) |>
      dplyr::bind_cols(tibble::tibble(count = counts))
  }else{
    tibble::tibble(count = counts)
  }
}

#' Internal function to extract counts for species
#' @noRd
#' @keywords Internal
extract_species_count <- function(x){
  # An unrestricted facet query returns an empty list for no matches.
  if(length(x) == 0){
    return(0L)
  }
  purrr::pluck(x, !!!list(1, "count"))
}
