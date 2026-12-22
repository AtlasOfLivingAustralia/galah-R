#' Internal function to `collect()` taxa
#' @noRd
#' @keywords Internal
collect_taxa <- function(.query,
                         call = rlang::caller_env()){
  if(stringr::str_detect(.query$url$url[1], "namematching|name-matching")){
    collect_taxa_namematching(.query, call = call) # Australia, Spain, Sweden
  }else if(stringr::str_detect(.query$url$url[1], "api.gbif.org")){
    collect_taxa_gbif(.query, call = call)
  }else if(stringr::str_detect(.query$url$url[1], "ipni.org")){
    collect_taxa_ipni(.query, call = call) # some, but not all, Kew APIs
  }else{
    collect_taxa_la(.query, call = call)  # tested for Austria, UK 
  }
}

#' Internal function to `collect()` taxa for Atlas of Living Australia
#' @noRd
#' @keywords Internal
collect_taxa_namematching <- function(.query,
                                      call = rlang::caller_env()){
  search_terms <- .query$url$search_term
  
  result <- .query |>
    query_API(error_call = call) |>
    purrr::map(.f = build_tibble_from_nested_list) |> 
    dplyr::bind_rows()
  # break pipe for use case where all search terms are dubious (i.e. no taxonConceptID)
  # if(any(colnames(result) == "taxonConceptID")){
    # NOTE: This code was meant to remove duplicates, but also removes all rows with NAs (which we don't want)
    #       Might be worth returning to if this functionality is needed
    # result <- filter(result, !duplicated(taxonConceptID))
  # }
  # handle one or more returned issues values
  issues_vec <- purrr::map(result$issues,
                           \(a){
                             b <- a[[1]]
                             if(length(b) <= 1){
                               b
                             }else{
                               glue::glue_collapse(b, sep = ", ")
                             }
                           }) |>
    unlist()
  
  # add issues to result
  result <- result |>
    dplyr::select(-"issues") |>
    dplyr::mutate("search_term" = search_terms, 
                  .before = "success",
                  issues = issues_vec)
  
  # Check for homonyms
  check_homonyms(result, call = call)
  # Check for invalid search terms
  if (galah_config()$package$verbose) {
    check_search_terms(result, query = .query)
  }
  result |>
    dplyr::rename_with(camel_to_snake_case) |>
    parse_rename(.query) |>
    parse_select(.query)
}

#' Internal function to `collect()` taxa for GBIF
#' @noRd
#' @keywords Internal
collect_taxa_gbif <- function(.query,
                              call = rlang::caller_env()){
  search_terms <- .query$url$search_term
  result <- query_API(.query, error_call = call) |>
    clean_gbif_taxa() |>
    purrr::map(build_tibble_from_nested_list) |> 
    dplyr::bind_rows() |>
    dplyr::mutate("search_term" = search_terms, 
                  .before = 1)
  
  # Check for homonyms
  # check_homonyms(result, error_call = error_call) # TODO: Add this functionality
  # Check for invalid search terms
  if (galah_config()$package$verbose) {
    check_search_terms(result, query = .query)
  }

  # amend and return result
  result |>
    dplyr::rename_with(camel_to_snake_case) |>
    clean_gbif_taxon_key(.query) |>
    parse_rename(.query) |>
    parse_select(.query)
}

#' manual rename of this one column
#' important as `parse_rename()` interferes with other atlases
#' @noRd
#' @keywords Internal
clean_gbif_taxon_key <- function(df, .query){
  if(.query$atlas == "Global"){
    dplyr::rename(df, "taxon_key" = "key")
  }else{
    df
  }
}

#' Internal function to `collect()` taxa for IPNI/Kew
#' @noRd
#' @keywords Internal
collect_taxa_ipni <- function(.query,
                              call = rlang::caller_env()){
  # get objects
  search_terms <- .query$url$search_term
  result <- query_API(.query, error_call = call)
  
  # convert to a tibble
  result_df <- result[[1]]$results |>
    purrr::map(build_tibble_from_nested_list) |>
    dplyr::bind_rows() |>
    parse_rename(.query) |>
    parse_select(.query)

  # then filter this object
  # first find user-supplied information
  source_df <- .query$request$identify
  source_rank <- colnames(source_df)[ncol(source_df)] |>
    tolower()
  source_value <- tolower(source_df[[source_rank]][1])

  # check if any of the returned ranks (approximately) match supplied rank
  # note rank is only given with 3-4 characters followed by `.`, hence `substr()`
  rank_match <- substr(result_df$rank, 1, 3) == substr(source_rank, 1, 3)

  # check that the result has the same label in the relevant column
  result_ranks <- result_df[[source_rank]]
  if(length(result_ranks > 0)){
    result_values <- tolower(result_ranks)
    value_match <- result_values == source_value
  }else{
    value_match <- rep(FALSE, times = nrow(result_df))
  }

  # only matches in both fields are accepted
  combined_match <- value_match & rank_match
  
  if(any(combined_match)){
    result_df[which(combined_match)[1], ] |>
      dplyr::mutate(search_term = search_terms, .before = 1)
  }else{
    tibble::tibble(search_term = search_terms)
  }
}

#' Internal function to `collect()` taxa for other living atlases
#' @noRd
#' @keywords Internal
collect_taxa_la <- function(.query,
                            call = rlang::caller_env()){
  search_terms <- .query$url$search_term
  result <- query_API(.query, error_call = call) 

  # up to here
  result <- result |>
    clean_la_taxa(search_terms = search_terms,
                  atlas = .query$atlas) |>
    dplyr::bind_rows()

  if(ncol(result) > 1){
    name <- switch(.query$atlas,
                   "Portugal" = "usageKey",
                   "guid")
    result <- result |>
      dplyr::filter(!duplicated({{name}}))
  }

  # ensure names won't be repeated once case is changed
  col_names <- colnames(result)
  col_names_snake <- camel_to_snake_case(col_names)
  col_duplicates <- duplicated(col_names_snake)
  if(any(col_duplicates)){
    result <- result[, !col_duplicates]
  }
  colnames(result) <- col_names_snake[!col_duplicates]

  # ensure names won't be repeated once renamed
  col_names <- colnames(result)
  re_names <- lookup_rename_columns_taxa()
  rename_check <- re_names %in% col_names
  if(any(rename_check)){
    new_names <- names(re_names[rename_check])
    remove_check <- new_names %in% col_names
    if(any(remove_check)){
      result <- result[, col_names != new_names[remove_check]]
    }
  }

  # clean and share
  result |>
    parse_rename(.query) |>
    parse_select(.query)
}

#' Internal function to do cleaning for GBIF
#' @param result a list from a taxonomic web service
#' @noRd
#' @keywords Internal
clean_gbif_taxa <- function(result){
  purrr::map(result,
             \(a){
               c(
                 purrr::pluck(a$usage),
                 {
                   x <- purrr::map(a$classification,
                                   .f = \(b){b$name})
                   names(x) <- purrr::map(a$classification,
                                          .f = \(b){tolower(b$rank)})
                   x
                 },
                 a$diagnostics[lengths(a$diagnostics) < 2]
               )
             })
}

#' Internal function to do cleaning
#' @param result a list from a taxonomic web service
#' @noRd
#' @keywords Internal
clean_la_taxa <- function(result,
                          search_terms,
                          atlas){
  purrr::map(seq_along(result), .f = \(a){

    # capture results
    if("_embedded" %in% names(result[[a]])) { # e.g. France
      result_list <- result[[a]] |>
        purrr::pluck("_embedded", "taxa")
    } else {
      if("searchResults" %in% names(result[[a]])) {
        result_list <- result[[a]] |>
          purrr::pluck("searchResults", "results")
      } else { # e.g. Portugal (single result)
        result_list <- list(result[[a]])
      }
    }

    # convert to tibble
    result_df <- result_list |>
      purrr::map(rename_empty_fields) |>
      dplyr::bind_rows() 

    # ensure that scientificName is present
    col_names <- colnames(result_df)
    if(!any(col_names == "scientificName") & any(col_names == "name")){
      result_df <- dplyr::rename(result_df, "scientificName" = "name")
    }

    # filter to only those records with a filled `scientificName`
    if(any(colnames(result_df) == "scientificName")){
      result_df <- result_df |>
        dplyr::filter(!is.na(.data$scientificName))
    }

    # calculate closest match, and return nothing if no match given
    if(nrow(result_df) > 1 & 
       any(colnames(result_df) == "scientificName")){
      string_distances <- utils::adist(
        tolower(search_terms[[a]]), 
        tolower(result_df$scientificName))[1, ]
      if(any(string_distances <= 2)){
        keep_row <- which(string_distances == min(string_distances))[1]
        result_df <- result_df[keep_row, ] |>
          dplyr::mutate(search_term = search_terms[[a]])
      }else{
        tibble::tibble(search_term = search_terms[[a]])
      }
    }else{
      if(nrow(result_df) < 1){
        tibble::tibble(search_term = search_terms[[a]])
      }else{
        result_df[1, ] # this could plausibly return an arbitrary
        # row of a tibble that lacks `scientificName`,
        # but that outcome is considered low-risk.
      }
    }
  })
}

#' Internal function to `collect()` identifiers
#' @noRd
#' @keywords Internal
collect_identifiers <- function(.query,
                                call = rlang::caller_env()){

  search_terms <- .query$url$search_term
  result <- query_API(.query, error_call = call) |>
    purrr::map(build_tibble_from_nested_list) |>
    dplyr::bind_rows()
  
  # Kew labels IPNI ID as `fqId`, and something else as `taxonConceptID`
  if(.query$atlas == "Kew"){
    result <- result |>
      dplyr::select(-"id") # this is incorrectly renamed to `taxonConceptID`
  }

  # some APIs return multiple results per ID
  if(any(colnames(result) == "taxonConceptID")){
    result <- result |>
      dplyr::filter(!duplicated(result$taxonConceptID))
  }

  if(!any(colnames(result) == "success")){ # GBIF doesn't indicate success
    # we avoid `.query$atlas == "Global"` here because other atlases use GBIF APIs
    result <- result |>
      dplyr::mutate("success" = TRUE) |>
      dplyr::relocate("success", .before = 1)
  }
  
  result <- result |>
    dplyr::mutate("search_term" = search_terms, .before = "success")

  # Check for invalid search terms
  if (galah_config()$package$verbose) {
    check_search_terms(result, query = .query)
  }
  
  result |>
    dplyr::rename_with(camel_to_snake_case) |>
    parse_rename(.query) |>
    parse_select(.query)
}

#' Internal function to check search terms provided to `search_taxa()`
#' @noRd
#' @keywords Internal
check_search_terms <- function(result,
                               query,
                               call = rlang::caller_env()) {
  
  # tests depend on whether the GBIF API is used, noting that 
  # 1. GBIF uses CoL taxonomy
  # 2. some atlases use GBIF backbone (Flanders & Portugal)
  invalid_taxa <- NULL
  if(inherits(query$url, "data.frame")){
    sample_url <- query$url$url[[1]]
  }else{
    sample_url <- query$url[[1]]
  }
  uses_gbif_taxonomy <- stringr::str_detect(sample_url,
                                            "^https://api.gbif.org") 
  if (uses_gbif_taxonomy) {
    if (any(result$matchType == "NONE")) {
      invalid_taxa <- result$search_term[result$matchType == "NONE"] 
    }
  } else {                 # other atlases
    if (!all(result$success)) {
      invalid_taxa <- result$search_term[!result$success] 
    }
  }

  if(!is.null(invalid_taxa)) {
    n_invalid <- length(invalid_taxa)
    n_all <- nrow(result)
    n_valid <- n_all - n_invalid
      
    d <- cli::cli_div(theme = list(span.bold = list("font-weight" = "bold"),
                                  span.yellow = list(color = "yellow")))
    
    bullets <- c(
      cli::cli_text("Matched {.bold {n_valid} of {n_all}} taxonomic search terms in selected atlas ({query$atlas})."),
      "!" = cli::cli_text("{.yellow {n_invalid} unmatched search term{?s}:}")
    )
    if (n_invalid > 3) {
      invalid_taxa_truncated <- c(invalid_taxa[1:3], glue::glue("+ {n_invalid - 3} more"))
      list_invalid_taxa <- glue::glue_collapse(invalid_taxa_truncated, 
                                              sep = "\", \"", 
                                              last = "\" ")
    } else {
      list_invalid_taxa <- glue::glue_collapse(invalid_taxa, 
                                              sep = "\", \"")
    }
    bullets <- c(
      bullets,
      c("{.yellow \"{list_invalid_taxa}\"}") |>
        rlang::format_error_bullets() |>
        cli::cli_text())
    
    cli::cli_text(bullets)
    cli::cli_end(d)
  }
  
}

#' Internal function to check for homonyms in search term provided to 
#' `search_taxa()`
#' @noRd
#' @keywords Internal
check_homonyms <- function(result,
                           call = rlang::caller_env()) {
  homonym_check <- grepl("homonym", result$issues)
  if(any(homonym_check)){
    homonym_taxa <- result |>
      dplyr::filter(homonym_check == TRUE) |>
      dplyr::pull("search_term")
    list_homonym_taxa <- glue::glue_collapse(homonym_taxa, 
                                             sep = ", ")
    c("Search returned multiple taxa due to a homonym issue.",
      i = "Please provide another rank in your search to clarify taxa.",
      i = "Use a `tibble` to clarify taxa, see `?search_taxa`.", 
      x = "Homonym issue with \"{list_homonym_taxa}\".") |>
      cli::cli_warn(call = call)
  }
}
