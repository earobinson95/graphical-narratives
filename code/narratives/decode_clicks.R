library(tidyverse)
library(DBI)

db_con <- dbConnect(
  RPostgres::Postgres(),
  host     = "graphical-narratives.ctuw0usqozmq.us-east-2.rds.amazonaws.com",
  port     = 5432,
  dbname   = "study",
  user     = "fbbgarciathesis",
  password = rstudioapi::askForPassword("Database password"),
  sslmode  = "require"
)

plot_events <- dbReadTable(db_con, "plot_events")

dbDisconnect(db_con)

decode_rows <- function(x, n = 1021) {
  if (is.na(x) || x == "") return(integer(0))
  if (!startsWith(x, "b64:")) return(as.integer(strsplit(x, ";")[[1]]))
  bytes <- as.integer(jsonlite::base64_dec(sub("^b64:", "", x)))
  bits  <- unlist(lapply(bytes, function(b) bitwAnd(bitwShiftR(b, 0:7), 1L)))
  which(bits[seq_len(n)] == 1L)
}


sc <- plot_events |>
  filter(plot == "sc") |>
  mutate(rows = map(elements, decode_rows))

sc |>
  mutate(n_decoded = lengths(rows)) |>
  select(kind, n_selected, n_decoded)
