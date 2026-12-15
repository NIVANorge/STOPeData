# functions that switch between locally or database vocabulary, depending on availability
# `session = NULL` (e.g. outside a Shiny session) always uses the local vocabulary

#' @importFrom DBI dbGetQuery
#' @importFrom dplyr pull
#' @import eDataDRF
environ_compartments_vocabulary_dynamic <- function(
  session,
  radb_con = session$userData$radb_con
) {
  if (
    !is.null(session) &&
      isTRUE(session$userData$reactiveValues$is_radb_connected)
  ) {
    dbGetQuery(
      radb_con,
      "SELECT * FROM vocab.environmental_compartment_vocab"
    )
  } else {
    environ_compartments_vocabulary()
  }
}

#' @importFrom DBI dbGetQuery
#' @import eDataDRF
environ_compartments_sub_vocabulary_dynamic <- function(
  session,
  radb_con = session$userData$radb_con
) {
  if (
    !is.null(session) &&
      isTRUE(session$userData$reactiveValues$is_radb_connected)
  ) {
    dbGetQuery(
      radb_con,
      "SELECT * FROM vocab.environmental_compartment_sub_vocab"
    )
  } else {
    environ_compartments_sub_vocabulary()
  }
}

#' @importFrom DBI dbGetQuery
#' @import eDataDRF
geographic_features_vocabulary_dynamic <- function(
  session,
  radb_con = session$userData$radb_con
) {
  if (
    !is.null(session) &&
      isTRUE(session$userData$reactiveValues$is_radb_connected)
  ) {
    dbGetQuery(
      radb_con,
      "SELECT * FROM vocab.site_geographic_feature_vocab"
    )
  } else {
    geographic_features_vocabulary()
  }
}

#' @importFrom DBI dbGetQuery
#' @import eDataDRF
geographic_features_sub_vocabulary_dynamic <- function(
  session,
  radb_con = session$userData$radb_con
) {
  if (
    !is.null(session) &&
      isTRUE(session$userData$reactiveValues$is_radb_connected)
  ) {
    dbGetQuery(
      radb_con,
      "SELECT * FROM vocab.site_geographic_feature_sub_vocab"
    )
  } else {
    geographic_features_sub_vocabulary()
  }
}

#' @importFrom DBI dbGetQuery
#' @import eDataDRF
measured_categories_vocabulary_dynamic <- function(
  session,
  radb_con = session$userData$radb_con
) {
  if (
    !is.null(session) &&
      isTRUE(session$userData$reactiveValues$is_radb_connected)
  ) {
    dbGetQuery(
      radb_con,
      "SELECT * FROM vocab.measured_category_vocab"
    )
  } else {
    measured_categories_vocabulary()
  }
}

#' @importFrom DBI dbGetQuery
#' @import eDataDRF
tissue_vocabulary_dynamic <- function(
  session,
  radb_con = session$userData$radb_con
) {
  if (
    !is.null(session) &&
      isTRUE(session$userData$reactiveValues$is_radb_connected)
  ) {
    dbGetQuery(
      radb_con,
      "SELECT
  t.tissue_id,
  t.tissue_name,
  t.description,
  t.uberon_id,
  t.brenda_id,
  t.rnum,
  t.is_deprecated,
  s.synonyms,
  concat_ws('|', s.synonyms, t.uberon_id, t.brenda_id) AS search_tokens
FROM vocab.tissue_ontology_full AS t
LEFT JOIN (
  SELECT tissue_id,
         string_agg(synonym, '|' ORDER BY synonym) AS synonyms
  FROM vocab.tissue_synonyms
  GROUP BY tissue_id
) AS s USING (tissue_id);"
    ) |>
      as_tibble() |>
      filter(!is_deprecated) |>
      arrange(tissue_name)
  } else {
    # give tissue type the expected metadata columns
    tibble(
      "tissue_name" = tissue_types_vocabulary(),
      "description" = NA_character_,
      "search_tokens" = NA_character_
    )
  }
}

# Ok, this works. It's stupid but it works. Obviously it won't fail gracefully if the table doesn't exist, but that's fine.

# library(eDataDRF)
# library(tidyverse)
# library(DBI)

# session <- list()
# session$userData$reactiveValues <- initialise_userData()

# environ_compartments_vocabulary_dynamic(
#   session = session,
#   radb_con = radb_con
# )

# # without radb
# dbDisconnect(radb_con)
