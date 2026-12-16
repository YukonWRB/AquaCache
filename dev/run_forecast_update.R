# Scheduled job: fetch the newest forecasts for every active forecast series.
# WRITES to the database that AquaConnect() uses by default (aquacacheHost and
# aquacachePort in ~/.Renviron), using the installed AquaCache package.
#
# Suggested schedule: every 6 hours, matching the HRDPS and RDPS run cycle.
# Runs that find nothing new write no rows. Exits with status 1 if any series
# failed, so the scheduler records the failure.

status <- AquaCache::getNewContinuousForecasts()
print(table(status$state))
failed <- status[status$state == "failed", c("timeseries_id", "message")]
if (nrow(failed)) {
  print(failed, row.names = FALSE)
  quit(save = "no", status = 1L)
}
