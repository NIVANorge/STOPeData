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
