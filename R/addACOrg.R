#' Add a new organization to the aquacache
#'
#' @param name The name of the new owner/contributor or organization
#' @param name_fr The French name of the new owner/contributor or organization (optional).
#' @param contact_name The name of the contact person for the new owner/contributor or organization (optional).
#' @param phone The phone number of the contact person for the new owner/contributor or organization (optional). Specify as a character string or numeric.
#' @param email The email address of the contact person for the new owner/contributor or organization (optional).
#' @param note Any notes about the new owner/contributor or organization (optional).
#'
#' @param con A connection to the database, created with [DBI::dbConnect()] or using the utility function [AquaConnect()]. NULL will create a connection and close it afterwards, otherwise it's up to you to close it after.
#' @param organization_code A short, stable code for the organization, usually its acronym, e.g. "ECCC" (optional). Must be unique regardless of case.
#'
#' @return The organization_id of the new user group, plus a new entry to the database.
#' @export

addACOrg <- function(
  name,
  name_fr = NA,
  contact_name = NA,
  phone = NA,
  email = NA,
  note = NA,
  con = NULL,
  organization_code = NA
) {
  if (is.null(con)) {
    con <- AquaConnect(silent = TRUE)
    on.exit(DBI::dbDisconnect(con))
  }

  # Check that name and any other optional parameters are character vectors of length 1
  if (!inherits(name, "character") | length(name) != 1) {
    stop("Parameter 'name' must be a character vector of length 1.")
  }
  if (
    length(organization_code) != 1 ||
      (!is.na(organization_code) &&
        (!inherits(organization_code, "character") ||
          !nzchar(trimws(organization_code))))
  ) {
    stop(
      "Parameter 'organization_code' must be a non-empty character vector of length 1, or NA."
    )
  }
  organization_code <- trimws(as.character(organization_code))
  if (
    !is.na(name_fr) & (!inherits(name_fr, "character") | length(name_fr) != 1)
  ) {
    stop("Parameter 'name_fr' must be a character vector of length 1.")
  }
  if (
    !is.na(contact_name) &
      (!inherits(contact_name, "character") | length(contact_name) != 1)
  ) {
    stop("Parameter 'contact_name' must be a character vector of length 1.")
  }
  if (
    !is.na(phone) &
      (!inherits(phone, "character") &
        !inherits(phone, "numeric") |
        length(phone) != 1)
  ) {
    stop("Parameter 'phone' must be a character or numeric vector of length 1.")
  }
  if (!is.na(email) & (!inherits(email, "character") | length(email) != 1)) {
    stop("Parameter 'email' must be a character vector of length 1.")
  }
  if (!is.na(note) & (!inherits(note, "character") | length(note) != 1)) {
    stop("Parameter 'note' must be a character vector of length 1.")
  }

  # Check if the owner/contributor already exists (all lower case)
  exists <- DBI::dbGetQuery(
    con,
    paste0(
      "SELECT organization_id FROM public.organizations WHERE LOWER(name) = '",
      tolower(name),
      "';"
    )
  )[1, 1]
  if (!is.na(exists)) {
    stop("There is already an entry with that name.")
  }
  if (!is.na(organization_code)) {
    code_taken <- DBI::dbGetQuery(
      con,
      "SELECT organization_id FROM public.organizations
       WHERE lower(organization_code) = lower($1)",
      params = list(organization_code)
    )
    if (nrow(code_taken)) {
      stop("There is already an organization with code ", organization_code, ".")
    }
  }

  # Insert the new owner/contributor group
  new_id <- DBI::dbGetQuery(
    con,
    "INSERT INTO public.organizations (name, organization_code, name_fr, contact_name, phone, email, note) VALUES ($1, $2, $3, $4, $5, $6, $7) RETURNING organization_id;",
    params = list(name, organization_code, name_fr, contact_name, phone, email, note)
  )[1, 1]

  message(
    "Added new owner/contributor with name ",
    name,
    ". New organization_id is: ",
    new_id
  )
}
