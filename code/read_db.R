library(RSQLite)
library(DBI)
library(tidyverse)

filename      <- here::here("study_data.db")
sqlite.driver <- dbDriver("SQLite")
db_con        <- dbConnect(sqlite.driver, dbname = filename)

dbListTables(db_con)

click_events <- dbReadTable(db_con,"click_events")
demographics <- dbReadTable(db_con,"demographics")
responses <- dbReadTable(db_con,"responses")
scroll_events <- dbReadTable(db_con,"scroll_events")

DBI::dbExecute(db_con, "DROP TABLE IF EXISTS click_events")
DBI::dbExecute(db_con, "DROP TABLE IF EXISTS demographics")
DBI::dbExecute(db_con, "DROP TABLE IF EXISTS responses")
DBI::dbExecute(db_con, "DROP TABLE IF EXISTS scroll_events")



################################################################################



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

# dbGetQuery(db_con, "select version()")
# dbListTables(db_con)

click_events <- dbReadTable(db_con,"click_events")
demographics <- dbReadTable(db_con,"demographics")
responses <- dbReadTable(db_con,"responses")
scroll_events <- dbReadTable(db_con,"scroll_events")

# DBI::dbExecute(db_con, "DROP TABLE IF EXISTS click_events")
# DBI::dbExecute(db_con, "DROP TABLE IF EXISTS demographics")
# DBI::dbExecute(db_con, "DROP TABLE IF EXISTS responses")
# DBI::dbExecute(db_con, "DROP TABLE IF EXISTS scroll_events")

# dbGetQuery(db_con, "
#   SELECT type, COUNT(*) AS n, COUNT(plot_id) AS with_plot, COUNT(text_id) AS with_text
#   FROM scroll_events GROUP BY type")

dbDisconnect(db_con)