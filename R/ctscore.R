#' Autoscore: Automatic scoring for C-tests and cloze tests
#'
#' Run the ctscore() function on a data frame for automatic scoring of
#' C-test and cloze test responses. The data frame must have columns titled
#' "response" and "answer". If there is a column titled "given" (referring to
#' the given letters in a C-test), it will be concatenated with the "response"
#' column prior to scoring.
#'
#' @param df A data frame containing required \code{answer} and \code{response} columns
#'           and optional \code{given} column.
#' @param keep_intermediate Logical; if \code{TRUE}, keeps intermediate scoring columns
#'                                   (like \code{.response}, \code{.match1}) in the output. Default is \code{FALSE}.
#' @return A data frame identical to \code{df} with an additional \code{accuracy} column.
#' @import dplyr stringr hunspell
#' @export

ctscore <- function(df, keep_intermediate = FALSE) {

  # Check that input is a data frame

  if (!is.data.frame(df)) stop("`df` must be a data frame.")

  # Check for required columns

  required <- c("response", "answer")
  missing_cols <- setdiff(required, names(df))
  if (length(missing_cols) > 0) {
    stop("Missing required column(s): ", paste(missing_cols, collapse = ", "))
  }

  # Create normalized working columns

  df <- df %>%
    dplyr::mutate(
      .response = stringr::str_trim(stringr::str_to_lower(as.character(response))),
      .answer   = stringr::str_trim(stringr::str_to_lower(as.character(answer))),
      .given    = if ("given" %in% names(.)) stringr::str_trim(stringr::str_to_lower(as.character(given))) else NA_character_
    )

  # Combine given letters with response (for C-tests)

  df <- df %>%
    dplyr::mutate(
      .response = dplyr::if_else(
        is.na(.response),         # participant gave no response
        NA_character_,            # keep NA
        dplyr::if_else(           # else, combine given + response
          !is.na(.given),
          paste0(.given, .response),
          .response
        )
      )
    )

  # Split answers into word lists

  df <- df %>%
    dplyr::mutate(.answer_words = purrr::map(.answer, ~ if (is.na(.x)) character(0) else strsplit(.x, "\\s+")[[1]]))

  # Check for match between response and answer

  df <- df %>%
    dplyr::mutate(
      .match1 = purrr::map2_lgl(.answer_words, .response,
                                ~ if (is.na(.y)) FALSE else .y %in% .x)
    )

  # Spell check unmatched responses

  df <- df %>%
    dplyr::mutate(
      .spelling = dplyr::if_else(.match1 == FALSE, hunspell::hunspell_check(.response), NA)
    )

  # Generate suggestions for misspelled words

  df <- df %>%
    dplyr::mutate(
      .suggestion = purrr::map2(.response, .spelling,
                                ~ if (isFALSE(.y)) hunspell::hunspell_suggest(.x)[[1]] else NA_character_)
    )

  # Check suggestions against answers

  df <- df %>%
    dplyr::mutate(
      .match2 = purrr::map2_lgl(.answer_words, .suggestion,
                                ~ if (all(is.na(.y))) FALSE else any(.x %in% .y, na.rm = TRUE))
    )

  # Perform final scoring

  df <- df %>%
    dplyr::mutate(
      accuracy = dplyr::case_when(
        .match1 ~ TRUE,
        .match2 ~ TRUE,
        TRUE ~ FALSE
      )
    )

  # Remove intermediate columns unless requested

  if (!keep_intermediate) {
    df <- df %>% dplyr::select(-dplyr::starts_with("."))
  }

  df
}
