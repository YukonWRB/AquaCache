#' Let GDAL/curl verify TLS connections to ECCC's Datamart
#'
#' `terra::rast()` on an https URL downloads through GDAL's own copy of curl,
#' which trusts only the bundle named by `CURL_CA_BUNDLE` (on Windows, R points
#' this at its own `etc/curl-ca-bundle.crt`). Behind the Yukon government's TLS
#' inspection proxy, dd.weather.gc.ca is presented with a certificate issued by
#' the proxy root `CN=www.yukon.ca`, which is not in that bundle, so downloads
#' fail with "untrusted root".
#'
#' This sets `CURL_CA_BUNDLE` to a session-level bundle made of the default
#' bundle plus the proxy root (`inst/extdata/yukon-proxy-root.pem`), so
#' downloads verify both on and off the Yukon network. On Windows it also sets
#' `CURL_SSL_BACKEND` to OpenSSL: the schannel backend fails the revocation
#' check on the proxy-issued certificates, while OpenSSL still fully verifies
#' the chain. `CURL_SSL_BACKEND` is only honoured if GDAL has not yet
#' initialised curl in the current R session.
#'
#' If no default bundle can be found, `CURL_CA_BUNDLE` is left alone so the
#' system's own trust store keeps working.
#'
#' @return A function that restores the previous environment variables; call
#'   it via `on.exit()`.
#' @noRd
use_eccc_ca <- function() {
  vars <- c("CURL_CA_BUNDLE", "CURL_SSL_BACKEND")
  old <- Sys.getenv(vars, unset = NA, names = TRUE)
  restore <- function() {
    for (v in vars) {
      if (is.na(old[[v]])) {
        Sys.unsetenv(v)
      } else {
        do.call(Sys.setenv, stats::setNames(list(old[[v]]), v))
      }
    }
  }

  bundle <- eccc_ca_bundle()
  if (!is.null(bundle)) {
    Sys.setenv(CURL_CA_BUNDLE = bundle)
  }
  if (.Platform$OS.type == "windows") {
    Sys.setenv(CURL_SSL_BACKEND = "openssl")
  }
  restore
}

#' Build (once per session) the default CA bundle plus the Yukon proxy root
#' @return Path to the combined bundle, or NULL if no default bundle was found.
#' @noRd
eccc_ca_bundle <- function() {
  combined <- file.path(tempdir(), "eccc-ca-bundle.pem")
  if (file.exists(combined)) {
    return(combined)
  }

  root <- system.file(
    "extdata/yukon-proxy-root.pem",
    package = utils::packageName()
  )
  candidates <- c(
    Sys.getenv("CURL_CA_BUNDLE"),
    file.path(R.home("etc"), "curl-ca-bundle.crt"),
    "/etc/ssl/certs/ca-certificates.crt", # Debian/Ubuntu
    "/etc/pki/tls/certs/ca-bundle.crt", # RHEL/Fedora
    "/etc/ssl/cert.pem" # macOS/Alpine
  )
  candidates <- candidates[nzchar(candidates) & file.exists(candidates)]
  if (!nzchar(root) || length(candidates) == 0) {
    return(NULL)
  }

  writeLines(
    c(readLines(candidates[1], warn = FALSE), readLines(root, warn = FALSE)),
    combined
  )
  combined
}
