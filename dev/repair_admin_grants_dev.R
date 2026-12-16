# Give the admin role on dev the grants it has on production.
#
# The dev rebuild kept object owners but dropped admin's grants on objects owned
# by postgres. Trigger functions that run as admin then fail with "permission
# denied for table ...".
#
# - Production is only read, in a read-only transaction.
# - Dev gets only grants that production has and dev lacks. Nothing is revoked
#   and no owner changes.
# - Tables patch 79 added do not exist on production yet. They get what patch 79
#   gives them: the grants of the table each one copies (see NEW_TABLES).
# - admin can also hold a right through another role or PUBLIC. The script checks
#   admin's actual table access, and says so if its own grants do not explain it.
#   --all-roles restores every role's missing grants, not only admin's.
# - Without --apply the script lists the grants and changes nothing.
# - With --apply all grants run in one transaction, which is rolled back if
#   anything fails or a grant is still missing afterwards. Safe to rerun.
#
#   Rscript dev/repair_admin_grants_dev.R            # list only
#   Rscript dev/repair_admin_grants_dev.R --apply    # list, then grant
#   Rscript dev/repair_admin_grants_dev.R --all-roles            # list, all roles
#   Rscript dev/repair_admin_grants_dev.R --all-roles --apply    # grant, all roles
#
# Credentials from ~/.Renviron: aquacacheHostDev, aquacachePortDev,
# aquacacheHostProd, aquacachePort, aquacachePostgresUser, aquacachePostgresPass.

DB_NAME <- "aquacache"
APPLY <- "--apply" %in% commandArgs(trailingOnly = TRUE)
ALL_ROLES <- "--all-roles" %in% commandArgs(trailingOnly = TRUE)

# new table = c(table patch 79 copies grants from, sequence of the new table)
NEW_TABLES <- list(
  "public.models" = c("public.organizations", "public.models_model_id_seq"),
  "continuous.forecast_timeseries" = c("continuous.timeseries", NA),
  "instruments.instrument_costs" = c(
    "instruments.instruments", "instruments.instrument_costs_cost_id_seq"
  ),
  "instruments.instrument_documents" = c("instruments.instruments", NA),
  "public.location_associations" = c(
    "public.locations_projects", "public.location_associations_association_id_seq"
  )
)

# Grants to non-owners, one row per object, grantee and privilege.
GRANTS_SQL <- "
  WITH objects AS (
    SELECT CASE c.relkind WHEN 'S' THEN 'SEQUENCE' ELSE 'TABLE' END AS kind,
           format('%I.%I', n.nspname, c.relname) AS object,
           n.nspname AS schema_name, c.relowner AS owner, c.relacl AS acl
    FROM pg_class c JOIN pg_namespace n ON n.oid = c.relnamespace
    WHERE c.relkind IN ('r', 'p', 'v', 'm', 'f', 'S')
    UNION ALL
    SELECT 'SCHEMA', format('%I', n.nspname), n.nspname, n.nspowner, n.nspacl
    FROM pg_namespace n
    UNION ALL
    SELECT 'ROUTINE',
           format('%I.%I(%s)', n.nspname, p.proname, pg_get_function_identity_arguments(p.oid)),
           n.nspname, p.proowner, p.proacl
    FROM pg_proc p JOIN pg_namespace n ON n.oid = p.pronamespace
  )
  SELECT o.kind, o.object, quote_ident(pg_get_userbyid(o.owner)) AS owner,
         quote_ident(pg_get_userbyid(a.grantee)) AS grantee,
         a.privilege_type AS privilege, bool_or(a.is_grantable) AS grantable
  FROM objects o
  LEFT JOIN LATERAL aclexplode(o.acl) a ON a.grantee <> 0 AND a.grantee <> o.owner
  WHERE o.schema_name !~ '^(pg_|information_schema$)'
  GROUP BY 1, 2, 3, 4, 5"

# What admin can actually do with each table, however it gets the right.
ACCESS_SQL <- "
  SELECT format('%I.%I', n.nspname, c.relname) AS object, p.privilege
  FROM pg_class c
  JOIN pg_namespace n ON n.oid = c.relnamespace
  CROSS JOIN (VALUES ('SELECT'), ('INSERT'), ('UPDATE'), ('DELETE')) p(privilege)
  WHERE c.relkind IN ('r', 'p') AND n.nspname !~ '^(pg_|information_schema$)'
    AND has_table_privilege('admin', c.oid, p.privilege)"

# Table rights admin has on production but not on dev, for tables on both.
access_gap <- function(prod, dev, dev_tables) {
  key <- function(x) paste(x$object, x$privilege)
  prod[prod$object %in% dev_tables & !key(prod) %in% key(dev), ]
}

# Grants in `want` that `have` lacks, for objects that exist in `have`.
missing_grants <- function(want, have) {
  id <- function(x) paste(x$kind, x$object, sep = "|")
  key <- function(x) paste(id(x), x$grantee, x$privilege, sep = "|")
  want <- want[!is.na(want$privilege), ]
  granted <- have[!is.na(have$privilege), ]
  owner <- have$owner[match(id(want), id(have))]
  has <- key(want) %in% key(granted)
  has_option <- key(want) %in% key(granted[granted$grantable, ])
  want[
    !is.na(owner) & owner != want$grantee & (!has | (want$grantable & !has_option)),
  ]
}

# Production's grants plus those patch 79 would give its own new tables.
wanted_grants <- function(prod, dev, new_tables) {
  wanted <- prod
  for (tbl in setdiff(intersect(names(new_tables), dev$object), prod$object)) {
    from <- prod[
      prod$kind == "TABLE" & prod$object == new_tables[[tbl]][[1]] & !is.na(prod$privilege),
    ]
    if (!nrow(from)) next
    from$object <- tbl
    wanted <- rbind(wanted, from)
    sequence <- new_tables[[tbl]][[2]]
    writers <- unique(from$grantee[from$privilege == "INSERT"])
    if (!is.na(sequence) && length(writers)) {
      wanted <- rbind(wanted, data.frame(
        kind = "SEQUENCE", object = sequence, owner = from$owner[[1]],
        grantee = rep(writers, each = 2L), privilege = c("USAGE", "SELECT"),
        grantable = FALSE
      ))
    }
  }
  wanted
}

grant_sql <- function(x) {
  sprintf(
    "GRANT %s ON %s %s TO %s%s", x$privilege, x$kind, x$object, x$grantee,
    ifelse(x$grantable, " WITH GRANT OPTION", "")
  )
}

local({
  if (file.exists("~/.Renviron")) readRenviron("~/.Renviron")
  needed <- c(
    "aquacacheHostDev", "aquacachePortDev", "aquacacheHostProd", "aquacachePort",
    "aquacachePostgresUser", "aquacachePostgresPass"
  )
  unset <- needed[!nzchar(Sys.getenv(needed))]
  if (length(unset)) stop("Not set in ~/.Renviron: ", paste(unset, collapse = ", "))
  if (identical(tolower(trimws(Sys.getenv("aquacacheHostDev"))),
                tolower(trimws(Sys.getenv("aquacacheHostProd"))))) {
    stop("aquacacheHostDev is the production host; not connecting.")
  }
  connect <- function(host, port) {
    DBI::dbConnect(
      RPostgres::Postgres(),
      dbname = DB_NAME,
      host = Sys.getenv(host),
      port = Sys.getenv(port),
      user = trimws(Sys.getenv("aquacachePostgresUser")),
      password = Sys.getenv("aquacachePostgresPass")
    )
  }

  # Production: read once, then disconnect before dev is touched.
  prod <- local({
    con <- connect("aquacacheHostProd", "aquacachePort")
    on.exit(DBI::dbDisconnect(con))
    DBI::dbExecute(con, "BEGIN TRANSACTION READ ONLY")
    out <- list(
      grants = DBI::dbGetQuery(con, GRANTS_SQL),
      access = DBI::dbGetQuery(con, ACCESS_SQL)
    )
    DBI::dbExecute(con, "ROLLBACK")
    out
  })

  con <- connect("aquacacheHostDev", "aquacachePortDev")
  on.exit(DBI::dbDisconnect(con))
  dev <- DBI::dbGetQuery(con, GRANTS_SQL)

  wanted <- wanted_grants(prod$grants, dev, NEW_TABLES)
  missing <- missing_grants(wanted, dev)
  dev_roles <- DBI::dbGetQuery(con, "SELECT quote_ident(rolname) AS r FROM pg_roles")$r
  missing <- missing[missing$grantee %in% dev_roles, ]
  plan <- if (ALL_ROLES) missing else missing[missing$grantee == "admin", ]
  plan <- plan[order(plan$grantee, plan$kind, plan$object, plan$privilege), ]

  dev_tables <- dev$object[dev$kind == "TABLE"]
  gap <- access_gap(prod$access, DBI::dbGetQuery(con, ACCESS_SQL), dev_tables)
  cat(
    "\nadmin can read discrete.sample_types on dev:",
    !"discrete.sample_types" %in% gap$object[gap$privilege == "SELECT"],
    "\nTables where admin has less access on dev than on production:",
    length(unique(gap$object)), "\n"
  )
  direct <- plan[plan$grantee == "admin" & plan$kind == "TABLE", ]
  indirect <- gap[!paste(gap$object, gap$privilege) %in% paste(direct$object, direct$privilege), ]
  if (nrow(indirect) && !ALL_ROLES) {
    cat(
      "On", length(unique(indirect$object)), "of them admin gets its access through another role",
      "or PUBLIC, so granting to admin alone will not fix it. Use --all-roles.\n"
    )
  }

  others <- if (ALL_ROLES) missing[0, ] else missing[missing$grantee != "admin", ]
  if (nrow(others)) {
    cat("\nOther roles that also lack grants production has (not changed here):\n")
    print(sort(table(others$grantee), decreasing = TRUE))
  }
  if (!nrow(plan)) {
    cat("\nNo grants to add for", if (ALL_ROLES) "any role" else "admin itself", "on dev.\n")
    return(invisible())
  }
  cat("\nMissing on dev:", nrow(plan), "grant(s) on", length(unique(plan$object)), "object(s):\n")
  per_object <- aggregate(privilege ~ grantee + kind + object, plan, paste, collapse = ", ")
  print(per_object, row.names = FALSE, right = FALSE)
  if (!APPLY) {
    cat("\nNothing was changed. Rerun with --apply to grant these on dev.\n")
    return(invisible())
  }

  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "SET LOCAL lock_timeout = '5s'")
    for (sql in grant_sql(plan)) DBI::dbExecute(con, sql)
    left <- missing_grants(plan, DBI::dbGetQuery(con, GRANTS_SQL))
    if (nrow(left)) {
      stop(nrow(left), " grant(s) still missing; rolled back. First: ", grant_sql(left)[[1]])
    }
  })
  gap <- access_gap(prod$access, DBI::dbGetQuery(con, ACCESS_SQL), dev_tables)
  cat("\nGranted and committed on dev. Production was not changed.\n")
  if (nrow(gap)) {
    cat("admin still has less access than on production to:\n ",
        paste(unique(gap$object), collapse = "\n  "), "\n")
  } else {
    cat("admin now has the same table access on dev as on production, sample_types included.\n")
  }
})
