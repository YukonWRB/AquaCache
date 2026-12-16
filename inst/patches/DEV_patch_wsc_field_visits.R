# Unnumbered provider setup for PostgreSQL databases at Patch 79 or later.
# Run by dev/setup_prognos_wsc.R on dev and production, or source it with a postgres
# connection named con.
# Registers downloadWSCFieldVisits as a discrete source adapter so samples loaded
# by wscWriteToAC() carry WSC's measurement id (external_sample_id). It assigns
# no sample series, so no scheduled sync calls it.
local({
  is_postgres <- DBI::dbGetQuery(
    con,
    "SELECT session_user = 'postgres' AND current_user = 'postgres' AS allowed"
  )$allowed
  if (!isTRUE(is_postgres)) {
    stop("DEV_patch_wsc_field_visits requires a postgres connection.")
  }
  if (AquaCache::dbTransCheck(con)) {
    stop("Finish the current transaction before applying DEV_patch_wsc_field_visits.")
  }

  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "SET LOCAL lock_timeout = '5s'")
    last_patch <- DBI::dbGetQuery(
      con,
      "SELECT version FROM information.version_info
       WHERE item = 'Last patch number' FOR UPDATE"
    )$version
    last_patch <- suppressWarnings(as.integer(last_patch))
    if (length(last_patch) != 1L || is.na(last_patch) || last_patch < 79L) {
      stop("DEV_patch_wsc_field_visits requires database Patch 79 or later.")
    }

    # Preserve existing settings, including whether the adapter is enabled.
    DBI::dbExecute(
      con,
      "INSERT INTO public.source_adapter_capabilities (
         source_fx, data_domain, adapter_kind, enabled, note
       ) VALUES (
         'downloadWSCFieldVisits', 'discrete', 'standard', TRUE,
         'WSC wateroffice field visits (discharge and water level), loaded by wscWriteToAC().'
       )
       ON CONFLICT (source_fx, data_domain) DO NOTHING"
    )
    # Both arguments are supplied by the loading script, so clients show them as
    # read-only documentation rather than as settings for a sample series.
    AquaCache::registerSourceAdapterArguments(
      con,
      source_fx = "downloadWSCFieldVisits",
      data_domain = "discrete",
      arguments = list(
        AquaCache::sourceAdapterArgument(
          "stations",
          "runtime",
          "WSC station numbers (e.g. 09AC001), passed by the script that downloads the visits and saves them with wscWriteToAC(). Not for scheduled sample series."
        ),
        AquaCache::sourceAdapterArgument(
          "session",
          "environment",
          "WSC wateroffice partner login. When not supplied, wscSession() logs in with WS_USRNM and WS_PWD from the R environment."
        )
      )
    )
  })

  message("DEV_patch_wsc_field_visits applied. The WSC field visit adapter is registered.")
})
