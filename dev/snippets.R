path <- "REDACTED_PATH"

path_test <- "REDACTED_PATH"


con <- DBI::dbConnect(drv = RPostgres::Postgres(),
                       dbname = "hydromet",
                       host = "localhost",
                       port = 5432,
                       user = "postgres",
                       password = "REDACTED")
