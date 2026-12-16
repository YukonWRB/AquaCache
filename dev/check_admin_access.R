# Find tables the admin role cannot use on dev, and how production is set up.
# READ ONLY: every query runs in a read-only transaction. Nothing is changed.
#
# Many trigger functions are owned by admin and run with admin's rights
# (SECURITY DEFINER), even when the caller is postgres. If admin lost ownership
# of, or grants on, the tables when a database was rebuilt, those triggers fail
# with "permission denied for table ...".
#
# Credentials from ~/.Renviron: aquacacheHostDev, aquacachePortDev,
# aquacacheHostProd, aquacachePort, aquacachePostgresUser, aquacachePostgresPass.

DB_NAME <- "aquacache"
COMPARE_PROD <- TRUE # FALSE = look at dev only

local({
  if (file.exists("~/.Renviron")) readRenviron("~/.Renviron")

  inspect <- function(host, port) {
    if (!nzchar(Sys.getenv(host)) || !nzchar(Sys.getenv(port))) {
      stop(host, " or ", port, " is not set in ~/.Renviron.")
    }
    con <- DBI::dbConnect(
      RPostgres::Postgres(),
      dbname = DB_NAME,
      host = Sys.getenv(host),
      port = Sys.getenv(port),
      user = trimws(Sys.getenv("aquacachePostgresUser")),
      password = Sys.getenv("aquacachePostgresPass")
    )
    on.exit(DBI::dbDisconnect(con))
    DBI::dbExecute(con, "BEGIN TRANSACTION READ ONLY")
    on.exit(DBI::dbExecute(con, "ROLLBACK"), add = TRUE, after = FALSE)
    list(
      role = DBI::dbGetQuery(
        con,
        "SELECT r.rolsuper AS superuser, r.rolbypassrls AS bypass_rls,
                (SELECT string_agg(p.rolname, ', ' ORDER BY p.rolname)
                 FROM pg_auth_members m JOIN pg_roles p ON p.oid = m.roleid
                 WHERE m.member = r.oid) AS member_of
         FROM pg_roles r WHERE r.rolname = 'admin'"
      ),
      tables = DBI::dbGetQuery(
        con,
        "SELECT n.nspname || '.' || c.relname AS tbl,
                pg_get_userbyid(c.relowner) AS owner,
                concat_ws(',',
                  CASE WHEN NOT has_table_privilege('admin', c.oid, 'SELECT') THEN 'select' END,
                  CASE WHEN NOT has_table_privilege('admin', c.oid, 'INSERT') THEN 'insert' END,
                  CASE WHEN NOT has_table_privilege('admin', c.oid, 'UPDATE') THEN 'update' END,
                  CASE WHEN NOT has_table_privilege('admin', c.oid, 'DELETE') THEN 'delete' END
                ) AS admin_lacks
         FROM pg_class c JOIN pg_namespace n ON n.oid = c.relnamespace
         WHERE c.relkind IN ('r', 'p') AND n.nspname !~ '^(pg_|information_schema$)'
         ORDER BY 1"
      )
    )
  }
  report <- function(label, x) {
    cat("\n==== ", label, " ====\nadmin role:\n", sep = "")
    print(x$role, row.names = FALSE)
    cat("Tables by owner:\n")
    print(table(x$tables$owner))
    cat(sum(nzchar(x$tables$admin_lacks)), "of", nrow(x$tables), "tables where admin lacks a right\n")
  }

  dev <- inspect("aquacacheHostDev", "aquacachePortDev")
  report("dev", dev)
  if (COMPARE_PROD) {
    prod <- inspect("aquacacheHostProd", "aquacachePort")
    report("production", prod)
    both <- merge(dev$tables, prod$tables, by = "tbl", suffixes = c("_dev", "_prod"))
    both <- both[
      both$owner_dev != both$owner_prod | both$admin_lacks_dev != both$admin_lacks_prod,
    ]
    cat("\n==== Tables set up differently on dev and production ====\n")
    print(both, row.names = FALSE)
  } else {
    cat("\n==== Tables where admin lacks a right on dev ====\n")
    print(dev$tables[nzchar(dev$tables$admin_lacks), ], row.names = FALSE)
  }
})
