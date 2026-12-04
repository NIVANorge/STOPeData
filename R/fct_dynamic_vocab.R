# functions that switch between locally or database vocabulary, depending on availability

#' @importFrom DBI dbGetQuery
#' @importFrom dplyr pull
#' @import eDataDRF
environ_compartments_vocabulary_dynamic <- function(
  session,
  radb_con = session$userData$radb_con
) {
  if (session$userData$reactiveValues$is_radb_connected) {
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
  if (session$userData$reactiveValues$is_radb_connected) {
    dbGetQuery(
      radb_con,
      "SELECT * FROM vocab.environmental_compartment_sub_vocab"
    )
  } else {
    environ_compartments_sub_vocabulary()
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
