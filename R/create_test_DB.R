#' Create a small test or seed database
#'
#' This function uses the `pg_dump` utility to create a dump of the schema and reference table data, and adds deterministic synthetic fixture data in an aquacache PostgreSQL database. The fixtures include a snow-survey sample with multiple qualifiers and observers, result-specific laboratory, grade, and approval metadata, an SWE result calculated as the mean of nine included observations plus one excluded observation, and a weighted snow-depth result containing a conditioned component. The schema dump is saved to an SQL file in the specified output path and can be restored with [restore_seed_db()]. The resulting SQL includes AquaCache package/patch metadata, a bootstrap block for the `public_reader` login role using password `aquacache`, and a command to set the database `search_path` on restore so that queries without schema qualifiers work. Audit history starts at the completion of the deterministic initial snapshot rather than inheriting the source database's history dates. You must call this function from a machine with the PostgreSQL pg_dump and psql utilities installed.
#'
#' @param name Target database name (i.e. the one to be dumped). By default, it is set to "aquacache". If you want to dump a different database, specify its name here.
#' @param host Database host address. By default searches the .Renviron file for parameter:value pair of form aquacacheHost="hostname".
#' @param port Connection port. By default searches the .Renviron file for parameter:value pair of form aquacachePort="1234".
#' @param username Username. By default searches the .Renviron file for parameter:value pair of form aquacacheAdminUser="username".
#' @param password Password. By default searches the .Renviron file for parameter:value pair of form aquacacheAdminPass="password".
#' @param outpath The path to the folder/location where the .sql dump will be saved. If "choose", the user will be prompted to select a folder. Default is this package's tests/testthat/fixtures folder.
#' @param replace If TRUE and a file of name testdb.sql.gz exists in `outpath` will attempt to replaced the file.
#' @param pg_dump The path to the pg_dump utility. By default (NULL), the function searches the PATH for the utility and if that fails will look in normal default locations, but this might not always work.
#' @param psql The path to the psql utility. By default (NULL), the function searches the PATH for the utility and if that fails will look in normal default locations, but this might not always work.
#' @param delete If TRUE, will delete the testdb database after the function is done. If FALSE, the database will remain for further testing.
#'
#' @seealso [db_dump()]
#'
#' @returns Path to a gzipped SQL dump containing schema and deterministic fixture data.
#' @export
#'

create_test_db <- function(
  name = "aquacache",
  host = Sys.getenv("aquacacheHost"),
  port = Sys.getenv("aquacachePort"),
  username = Sys.getenv("aquacacheAdminUser"),
  password = Sys.getenv("aquacacheAdminPass"),
  outpath = testthat::test_path("fixtures"),
  replace = TRUE,
  pg_dump = NULL,
  psql = NULL,
  delete = TRUE
) {
  rlang::check_installed("R.utils", reason = "to gzip the output file")

  # Ensure that 'outpath' exists and is a directory
  if (!dir.exists(outpath)) {
    stop("The specified outpath does not exist or is not a directory.")
  }

  # Validate the `pg_dump` utility
  if (is.null(pg_dump)) {
    pg_dump <- find_postgres_utility("pg_dump")
  }
  if (!file.exists(pg_dump)) {
    stop("The specified pg_dump utility does not exist or could not be found.")
  }

  # Validate the `psql` utility
  if (is.null(psql)) {
    psql <- find_postgres_utility("psql")
  }
  if (!file.exists(psql)) {
    stop("The specified psql utility does not exist or could not be found.")
  }

  # Function to check for spatial extensions
  check_required_extensions <- function(
    con,
    required = c("postgis", "postgis_raster")
  ) {
    installed <- DBI::dbGetQuery(
      con,
      "SELECT extname FROM pg_catalog.pg_extension"
    )$extname

    missing <- setdiff(required, installed)

    if (length(missing) > 0) {
      stop(
        "Database is missing required PostgreSQL extension(s): ",
        paste(missing, collapse = ", "),
        ". Install them before creating the test database."
      )
    }

    invisible(TRUE)
  }

  # Connect to the target PostgreSQL database using AquaConnect
  con <- AquaConnect(
    name = name,
    host = host,
    port = port,
    username = username,
    password = password,
    silent = TRUE,
    check = FALSE
  )

  # Create an empty database on the connected PostgreSQL server
  tryCatch(
    {
      # Check if the testdb database exists already
      existing_dbs <- DBI::dbGetQuery(
        con,
        "SELECT datname FROM pg_catalog.pg_database;"
      )
      if ("testdb" %in% existing_dbs$datname) {
        # Ask the user if they want to delete and replace the existing testdb database
        message(
          "The testdb database already exists. Do you want to delete it and create a new one? (yes/no)"
        )
        user_input <- readline(
          prompt = "Type 'yes' to delete the existing database: "
        )
        if (tolower(user_input) != "yes") {
          stop(
            "Exiting without creating a new testdb database. Please delete the existing database manually if you want to proceed."
          )
        } else {
          # Delete the existing testdb database
          DBI::dbExecute(con, "DROP DATABASE IF EXISTS testdb WITH (FORCE);")
        }
      }
      DBI::dbExecute(con, "CREATE DATABASE testdb;")
    },
    error = function(e) {
      stop(
        "Failed to create testdb database. Ensure you have the necessary permissions to create a new database on the server (likely logged in as postgres)."
      )
    }
  )

  # Connect to the newly created test database
  test_con <- DBI::dbConnect(
    RPostgres::Postgres(),
    dbname = "testdb",
    host = host,
    port = port,
    user = username,
    password = password
  )

  # delete the testdb database after the function is done and disconnect from both databases
  on.exit(
    {
      if (exists("test_con") && DBI::dbIsValid(test_con)) {
        try(DBI::dbDisconnect(test_con), silent = TRUE)
      }

      if (exists("con") && DBI::dbIsValid(con)) {
        if (delete) {
          try(
            DBI::dbExecute(con, "DROP DATABASE IF EXISTS testdb WITH (FORCE);"),
            silent = TRUE
          )
        }
        try(DBI::dbDisconnect(con), silent = TRUE)
      }
    },
    add = TRUE
  )

  # pg_dump from the original database to the test database without data
  Sys.setenv(PGPASSWORD = password) # Pass the password securely
  on.exit(
    # Clear the password environment variable
    Sys.unsetenv("PGPASSWORD"),
    add = TRUE
  )

  # Create the pg_dump command for schema/data
  schema_outfile <- file.path(tempdir(), paste0(name, "_schema_dump.sql"))
  schema_outfile <- normalizePath(schema_outfile, mustWork = FALSE)
  dump_args <- c(
    "-s", # schema only
    "--no-owner", # do not include commands to set ownership of objects to the original owner
    "--no-acl", # do not include commands to set access privileges (grant/revoke) of objects
    "--exclude-extension=pg_stat_statements",
    "-U",
    username,
    "-h",
    host,
    "-p",
    port,
    "-f",
    schema_outfile,
    name # the database to dump
  )

  # Run pg_dump to create the schema dump
  dump_out <- system2(
    command = pg_dump,
    args = dump_args,
    stdout = TRUE,
    stderr = TRUE
  )

  # Check if pg_dump was successful
  exit_status <- attr(dump_out, "status")
  if (is.null(exit_status)) {
    exit_status <- 0
  }
  if (exit_status != 0) {
    stop(
      "pg_dump failed (exit ",
      exit_status,
      ")\n",
      paste(dump_out, collapse = "\n")
    )
  }

  # sanity check that the file exists & is non empty
  if (!file.exists(schema_outfile) || file.info(schema_outfile)$size == 0) {
    stop("schema dump did not produce a valid file at ", schema_outfile)
  }

  # Load the schema dump into the test database using psql
  load_out <- system2(
    command = psql,
    args = c(
      "-U",
      username,
      "-h",
      host,
      "-p",
      port,
      "-d",
      "testdb",
      "-f",
      schema_outfile
    ),
    stdout = TRUE,
    stderr = TRUE
  )

  load_status <- attr(load_out, "status")
  if (is.null(load_status)) {
    load_status <- 0
  }

  if (load_status != 0) {
    stop(
      "psql failed loading schema (exit ",
      load_status,
      ")\n",
      paste(load_out, collapse = "\n")
    )
  }

  # Check if the schema was loaded successfully
  if (
    DBI::dbGetQuery(
      test_con,
      "SELECT COUNT(*) FROM information_schema.tables WHERE table_schema = 'public';"
    )[1, 1] ==
      0
  ) {
    stop(
      "Failed to load schema into the test database. Please check your database connection and credentials."
    )
  }

  message("Schema loaded into test database successfully.")

  # Set the timezone to UTC for test_con (AquaConnect already sets it for the main connection)
  DBI::dbExecute(test_con, "SET timezone = 'UTC'")

  db_search_path <- paste(
    c(
      "public",
      "continuous",
      "discrete",
      "spatial",
      "files",
      "instruments",
      "field",
      "boreholes",
      "information",
      "application",
      "audit"
    ),
    collapse = ", "
  )

  # Set the search path (takes effect at next connection)
  DBI::dbExecute(
    test_con,
    sprintf("ALTER DATABASE testdb SET search_path TO %s;", db_search_path)
  )
  # Update the search path for this session
  DBI::dbExecute(
    test_con,
    sprintf("SET search_path TO %s;", db_search_path)
  )

  # RPostgres uses COPY FROM STDIN for dbAppendTable(), which cannot accept
  # values for generated columns. Read the target schema once and omit those
  # source values so PostgreSQL can compute them in the test database.
  generated_columns <- DBI::dbGetQuery(
    test_con,
    "SELECT table_schema, table_name, column_name
     FROM information_schema.columns
     WHERE is_generated = 'ALWAYS'"
  )

  append_if_rows <- function(tbl, data, label = tbl) {
    if (nrow(data) == 0) {
      return(invisible(FALSE))
    }

    table_parts <- strsplit(tbl, ".", fixed = TRUE)[[1]]
    generated <- generated_columns$column_name[
      generated_columns$table_schema == table_parts[[1]] &
        generated_columns$table_name == table_parts[[2]]
    ]
    generated <- intersect(names(data), generated)
    if (length(generated) > 0) {
      message(
        "Skipping generated column(s) ",
        paste(generated, collapse = ", "),
        " while loading ",
        label,
        "."
      )
      data <- data[, !names(data) %in% generated, drop = FALSE]
    }

    message("Loading table ", label, " into the test database...")
    DBI::dbAppendTable(test_con, DBI::SQL(tbl), data)
    invisible(TRUE)
  }

  message("Loading ancillary tables...")
  full_tbls <- c(
    "continuous.aggregation_types",
    "continuous.correction_types",
    "continuous.timeseries_types",
    "continuous.extrema_period_types",
    "continuous.extrema_conditions",
    "continuous.extrema_types",
    "continuous.extrema_record_sources",
    "discrete.collection_methods",
    "discrete.protocols_methods",
    "discrete.result_conditions",
    "discrete.reporting_bases",
    "discrete.result_speciations",
    "discrete.result_targets",
    "discrete.result_types",
    "discrete.result_value_types",
    "discrete.sample_fractions",
    "discrete.sample_types",
    "discrete.sample_group_types",
    "discrete.laboratories",
    "discrete.result_aggregation_types",
    "files.document_types",
    "files.image_types",
    "information.internal_status",
    "information.version_info",
    "instruments.communication_protocol_families",
    "instruments.communication_protocols",
    "instruments.instrument_types",
    "instruments.instrument_makes",
    "instruments.instrument_models",
    "instruments.sensor_models",
    "instruments.sensor_types",
    "instruments.suppliers",
    "instruments.transmission_component_roles",
    "instruments.transmission_method_families",
    "instruments.transmission_methods",
    "public.approval_types",
    "public.datum_list",
    "public.grade_types",
    "public.matrix_states",
    "public.media_types",
    "public.location_types",
    "public.network_project_types",
    "public.units",
    "public.unit_conversions",
    "public.parameter_groups",
    "public.parameter_sub_groups",
    "public.parameters",
    "public.parameter_reporting_basis_suggestions",
    "public.parameter_speciation_suggestions",
    "public.parameter_target_suggestions",
    "public.parameter_relationships",
    "public.qualifier_types",
    "public.source_adapter_capabilities",
    "public.qc_rule_capabilities",
    "spatial.raster_types",
    "boreholes.borehole_well_purposes",
    "boreholes.casing_materials",
    "boreholes.drillers",
    "boreholes.drill_methods",
    "boreholes.seal_materials",
    "boreholes.screen_types",
    "boreholes.screen_materials",
    "criteria.guideline_publishers",
    "criteria.guideline_series",
    "criteria.guideline_comparison_operators",
    "criteria.guideline_value_algorithms",
    "criteria.guideline_jurisdiction_levels",
    "criteria.guideline_jurisdictions",
    "criteria.guideline_protection_goals",
    "criteria.guideline_exposure_durations",
    "criteria.guideline_averaging_periods",
    "criteria.guidelines",
    "criteria.guideline_value_rules",
    "criteria.guideline_rule_inputs",
    "criteria.guideline_rule_coefficients",
    "criteria.guideline_narrative_values",
    "criteria.licence_types",
    "criteria.licence_authorities",
    "criteria.guidelines_fractions",
    "criteria.guidelines_media_types",
    "audit.table_registry"
  )

  # Load the ancillary tables into the test database using DBI
  for (tbl in full_tbls) {
    # Read the table from the original database
    data <- DBI::dbGetQuery(con, paste0("SELECT * FROM ", tbl))

    # Write the table to the test database
    append_if_rows(tbl, data)
  }

  # Restore the complete registry after the parameter and chemistry lookups.
  # Active definitions require all their inputs even during fixture creation.
  if (
    DBI::dbGetQuery(
      con,
      "SELECT to_regclass('discrete.derived_parameters') IS NOT NULL AS present"
    )$present
  ) {
    definitions <- DBI::dbGetQuery(
      con,
      "SELECT * FROM discrete.derived_parameters"
    )
    inputs <- DBI::dbGetQuery(
      con,
      "SELECT * FROM discrete.derived_parameter_inputs"
    )
    matrices <- DBI::dbGetQuery(
      con,
      "SELECT * FROM discrete.derived_parameter_matrices"
    )
    active_ids <- definitions$parameter_id[definitions$active]
    definitions$active <- rep(FALSE, nrow(definitions))
    DBI::dbWithTransaction(test_con, {
      append_if_rows("discrete.derived_parameters", definitions)
      append_if_rows("discrete.derived_parameter_inputs", inputs)
      append_if_rows("discrete.derived_parameter_matrices", matrices)
      if (length(active_ids)) {
        DBI::dbExecute(
          test_con,
          "UPDATE discrete.derived_parameters SET active = true WHERE parameter_id = ANY($1::integer[])",
          params = list(sprintf("{%s}", paste(active_ids, collapse = ",")))
        )
      }
    })
  }

  message("\nLoading deterministic synthetic test data...")

  first_id <- function(sql, label) {
    value <- DBI::dbGetQuery(test_con, sql)[[1]]
    if (length(value) == 0 || is.na(value[[1]])) {
      stop("No lookup row available for ", label, ".")
    }
    as.integer(value[[1]])
  }

  parameter_id <- function(name, fallback_sql) {
    value <- DBI::dbGetQuery(
      test_con,
      "SELECT parameter_id
       FROM public.parameters
       WHERE param_name = $1
       LIMIT 1",
      params = list(name)
    )$parameter_id
    if (length(value) > 0) {
      return(as.integer(value[[1]]))
    }
    first_id(fallback_sql, paste0("parameter ", name))
  }

  fake_location_id <- 1L
  fake_sub_location_id <- 1L
  fake_z_surface <- 1L
  fake_z_air <- 2L
  fake_z_snow <- 3L
  fake_network_id <- 1L
  fake_project_id <- 1L
  fake_organization_id <- 1L

  DBI::dbExecute(
    test_con,
    sprintf(
      "INSERT INTO public.organizations (
         organization_id, name, organization_code, name_fr, note, created_by, created
       ) VALUES (
         %d, 'Placeholder organization', 'PLACEHOLDER',
         'Organisation generique',
         'Generic placeholder organization for portable AquaCache seed databases.',
         'AquaCache seed', '2020-01-01 00:00+00'
       )",
      fake_organization_id
    )
  )

  # Reference table, loaded here because its providers must exist first. Real
  # organizations are not copied, so every provider becomes the placeholder.
  models <- DBI::dbGetQuery(con, "SELECT * FROM public.models ORDER BY model_id")
  models$provider_organization_id[
    !is.na(models$provider_organization_id)
  ] <- fake_organization_id
  append_if_rows("public.models", models)

  owner_org <- fake_organization_id
  contributor_org <- fake_organization_id

  DBI::dbExecute(
    test_con,
    sprintf(
      "INSERT INTO instruments.observers (
         observer_id, observer_first, observer_last, organization
       ) VALUES
         (1, 'Alex', 'Sampler', %d),
         (2, 'Robin', 'Recorder', %d)",
      owner_org,
      owner_org
    )
  )

  location_type_id <- first_id(
    "SELECT type_id FROM public.location_types ORDER BY type_id LIMIT 1",
    "location type"
  )
  network_project_type_id <- first_id(
    "SELECT id FROM public.network_project_types ORDER BY id LIMIT 1",
    "network/project type"
  )
  media_surface <- first_id(
    "SELECT media_id FROM public.media_types WHERE media_type = 'surface water' OR media_type = 'freshwater (surface)' OR media_type = 'fresh water (surface)' LIMIT 1",
    "surface water media"
  )
  media_atmospheric <- first_id(
    "SELECT media_id FROM public.media_types WHERE media_type = 'atmospheric' LIMIT 1",
    "atmospheric media"
  )
  media_snow <- first_id(
    "SELECT media_id FROM public.media_types WHERE media_type = 'snow' LIMIT 1",
    "snow media"
  )
  media_groundwater <- first_id(
    "SELECT media_id FROM public.media_types WHERE media_type = 'groundwater' LIMIT 1",
    "groundwater media"
  )
  media_rain <- first_id(
    "SELECT media_id FROM public.media_types WHERE media_type = 'rain water' LIMIT 1",
    "rain water media"
  )
  matrix_liquid <- first_id(
    "SELECT matrix_state_id FROM public.matrix_states WHERE matrix_state_code = 'liquid' LIMIT 1",
    "liquid matrix"
  )
  matrix_solid <- first_id(
    "SELECT matrix_state_id FROM public.matrix_states WHERE matrix_state_code = 'solid' LIMIT 1",
    "solid matrix"
  )
  matrix_gas <- first_id(
    "SELECT matrix_state_id FROM public.matrix_states WHERE matrix_state_code = 'gas' LIMIT 1",
    "gas matrix"
  )
  agg_instant <- first_id(
    "SELECT aggregation_type_id FROM continuous.aggregation_types WHERE aggregation_type = 'instantaneous' LIMIT 1",
    "instantaneous aggregation"
  )
  agg_mean <- first_id(
    "SELECT aggregation_type_id FROM continuous.aggregation_types WHERE aggregation_type = 'mean' LIMIT 1",
    "mean aggregation"
  )
  agg_sum <- first_id(
    "SELECT aggregation_type_id FROM continuous.aggregation_types WHERE aggregation_type = 'sum' LIMIT 1",
    "sum aggregation"
  )
  result_aggregation_mean <- first_id(
    "SELECT result_aggregation_type_id FROM discrete.result_aggregation_types WHERE aggregation_type = 'mean' LIMIT 1",
    "mean discrete result aggregation"
  )
  result_aggregation_weighted_mean <- first_id(
    "SELECT result_aggregation_type_id FROM discrete.result_aggregation_types WHERE aggregation_type = 'weighted_mean' LIMIT 1",
    "weighted-mean discrete result aggregation"
  )
  water_level_param <- parameter_id(
    "water level",
    "SELECT parameter_id FROM public.parameters ORDER BY parameter_id LIMIT 1"
  )
  water_flow_param <- parameter_id(
    "water flow",
    "SELECT parameter_id FROM public.parameters ORDER BY parameter_id LIMIT 1"
  )
  precip_param <- parameter_id(
    "precipitation, total",
    "SELECT parameter_id FROM public.parameters ORDER BY parameter_id LIMIT 1"
  )
  air_temp_param <- parameter_id(
    "temperature, air",
    "SELECT parameter_id FROM public.parameters ORDER BY parameter_id LIMIT 1"
  )
  water_temp_param <- parameter_id(
    "temperature, water",
    "SELECT parameter_id FROM public.parameters ORDER BY parameter_id LIMIT 1"
  )
  swe_param <- parameter_id(
    "snow water equivalent",
    "SELECT parameter_id FROM public.parameters ORDER BY parameter_id LIMIT 1"
  )
  snow_depth_param <- parameter_id(
    "snow depth",
    "SELECT parameter_id FROM public.parameters ORDER BY parameter_id LIMIT 1"
  )
  conductance_param <- parameter_id(
    "specific conductance",
    "SELECT parameter_id FROM public.parameters ORDER BY parameter_id LIMIT 1"
  )
  conductivity_param <- parameter_id(
    "conductivity",
    "SELECT parameter_id FROM public.parameters ORDER BY parameter_id LIMIT 1"
  )
  ph_param <- parameter_id(
    "pH",
    "SELECT parameter_id FROM public.parameters ORDER BY parameter_id LIMIT 1"
  )
  turbidity_param <- parameter_id(
    "turbidity",
    "SELECT parameter_id FROM public.parameters ORDER BY parameter_id LIMIT 1"
  )
  alkalinity_param <- parameter_id(
    "alkalinity",
    "SELECT parameter_id FROM public.parameters ORDER BY parameter_id LIMIT 1"
  )
  hardness_param <- parameter_id(
    "hardness",
    "SELECT parameter_id FROM public.parameters ORDER BY parameter_id LIMIT 1"
  )
  chloride_param <- parameter_id(
    "chloride",
    "SELECT parameter_id FROM public.parameters ORDER BY parameter_id LIMIT 1"
  )
  sulfate_param <- parameter_id(
    "sulfate",
    "SELECT parameter_id FROM public.parameters ORDER BY parameter_id LIMIT 1"
  )
  grade_a <- first_id(
    "SELECT grade_type_id FROM public.grade_types WHERE grade_type_code = 'A' LIMIT 1",
    "grade A"
  )
  grade_b <- first_id(
    "SELECT grade_type_id FROM public.grade_types WHERE grade_type_code = 'B' LIMIT 1",
    "grade B"
  )
  approval_a <- first_id(
    "SELECT approval_type_id FROM public.approval_types WHERE approval_type_code = 'A' LIMIT 1",
    "approval A"
  )
  approval_n <- first_id(
    "SELECT approval_type_id FROM public.approval_types WHERE approval_type_code = 'N' LIMIT 1",
    "approval N"
  )
  qualifier_ice <- first_id(
    "SELECT qualifier_type_id FROM public.qualifier_types ORDER BY qualifier_type_id LIMIT 1",
    "qualifier"
  )
  qualifier_estimated <- first_id(
    "SELECT qualifier_type_id FROM public.qualifier_types WHERE qualifier_type_code = 'EST' LIMIT 1",
    "estimated qualifier"
  )
  correction_offset <- first_id(
    "SELECT correction_type_id FROM continuous.correction_types WHERE correction_type = 'offset linear' LIMIT 1",
    "offset correction"
  )
  collection_method_id <- first_id(
    "SELECT collection_method_id FROM discrete.collection_methods ORDER BY collection_method_id LIMIT 1",
    "collection method"
  )
  collection_method_pump <- first_id(
    "SELECT collection_method_id FROM discrete.collection_methods WHERE collection_method = 'Pump' LIMIT 1",
    "pump collection method"
  )
  collection_method_bottle <- first_id(
    "SELECT collection_method_id FROM discrete.collection_methods WHERE collection_method = 'Water Bottle (direct fill)' LIMIT 1",
    "water bottle collection method"
  )
  sample_type_id <- first_id(
    "SELECT sample_type_id FROM discrete.sample_types ORDER BY sample_type_id LIMIT 1",
    "sample type"
  )
  sample_type_routine <- first_id(
    "SELECT sample_type_id FROM discrete.sample_types WHERE sample_type = 'sample-routine' LIMIT 1",
    "routine sample type"
  )
  sample_type_field_blank <- first_id(
    "SELECT sample_type_id FROM discrete.sample_types WHERE sample_type = 'QC-sample-field blank' LIMIT 1",
    "field blank sample type"
  )
  sample_type_field_replicate <- first_id(
    "SELECT sample_type_id FROM discrete.sample_types WHERE sample_type = 'QC-sample-field replicate' LIMIT 1",
    "field replicate sample type"
  )
  sample_6_type <- sample_type_field_blank
  sample_6_note <- "Locationless field blank associated with the April surface-water sample group."
  result_type_field <- first_id(
    "SELECT result_type_id FROM discrete.result_types WHERE result_type = 'field' LIMIT 1",
    "field result type"
  )
  result_type_lab <- first_id(
    "SELECT result_type_id FROM discrete.result_types WHERE result_type = 'lab' LIMIT 1",
    "lab result type"
  )
  sample_fraction_total <- first_id(
    "SELECT sample_fraction_id FROM discrete.sample_fractions WHERE sample_fraction = 'total' LIMIT 1",
    "total sample fraction"
  )
  sample_fraction_dissolved <- first_id(
    "SELECT sample_fraction_id FROM discrete.sample_fractions WHERE sample_fraction = 'dissolved' LIMIT 1",
    "dissolved sample fraction"
  )
  result_value_actual <- first_id(
    "SELECT result_value_type_id FROM discrete.result_value_types WHERE result_value_type = 'Actual' LIMIT 1",
    "actual result value type"
  )
  result_value_calculated <- first_id(
    "SELECT result_value_type_id FROM discrete.result_value_types WHERE result_value_type = 'Calculated' LIMIT 1",
    "calculated result value type"
  )
  result_value_estimated <- first_id(
    "SELECT result_value_type_id FROM discrete.result_value_types WHERE result_value_type = 'Estimated' LIMIT 1",
    "estimated result value type"
  )
  result_condition_id <- first_id(
    "SELECT result_condition_id FROM discrete.result_conditions ORDER BY result_condition_id LIMIT 1",
    "result condition"
  )
  reporting_basis_caco3 <- first_id(
    "SELECT reporting_basis_id FROM discrete.reporting_bases WHERE reporting_basis = 'as CaCO3' LIMIT 1",
    "CaCO3 result descriptor"
  )
  reporting_basis_turb <- first_id(
    "SELECT reporting_basis_id FROM discrete.reporting_bases WHERE reporting_basis = 'as NTU' LIMIT 1",
    "turbidity result descriptor"
  )
  protocol_method_id <- first_id(
    "SELECT protocol_method_id FROM discrete.protocols_methods ORDER BY protocol_method_id LIMIT 1",
    "protocol/method"
  )
  laboratory_id <- first_id(
    "SELECT lab_id FROM discrete.laboratories ORDER BY lab_id LIMIT 1",
    "laboratory"
  )

  DBI::dbExecute(
    test_con,
    sprintf(
      "INSERT INTO public.networks (
         network_id, name, description, type
       ) VALUES (
         %d, 'Synthetic monitoring network',
         'Network used only by AquaCache automated tests.', %d
       )",
      fake_network_id,
      network_project_type_id
    )
  )
  DBI::dbExecute(
    test_con,
    sprintf(
      "INSERT INTO public.projects (
         project_id, name, description, type
       ) VALUES (
         %d, 'Synthetic monitoring project',
         'Project used only by AquaCache automated tests.', %d
       )",
      fake_project_id,
      network_project_type_id
    )
  )
  DBI::dbExecute(
    test_con,
    sprintf(
      "INSERT INTO public.locations (
         location_code, name, latitude, longitude, note, location_id,
         name_fr, share_with, location_type, install_purpose,
         current_purpose, jurisdictional_relevance,
         anthropogenic_influence, sentinel_location, alias
       ) VALUES (
         'TEST_LOC_001', 'Synthetic Test Location',
         60.0000, -135.0000,
         'Deterministic fake location for automated tests.', %d,
         'Endroit de test synthetique', ARRAY['public_reader'], %d,
         'automated tests', 'automated tests',
         false, false, true, 'SYNTHETIC_TEST_LOCATION'
       )",
      fake_location_id,
      location_type_id
    )
  )
  DBI::dbExecute(
    test_con,
    sprintf(
      "INSERT INTO public.locations_networks (network_id, location_id)
       VALUES (%d, %d)",
      fake_network_id,
      fake_location_id
    )
  )
  DBI::dbExecute(
    test_con,
    sprintf(
      "INSERT INTO public.locations_projects (project_id, location_id)
       VALUES (%d, %d)",
      fake_project_id,
      fake_location_id
    )
  )
  DBI::dbExecute(
    test_con,
    sprintf(
      "INSERT INTO public.sub_locations (
         sub_location_id, location_id, sub_location_name,
         sub_location_name_fr, latitude, longitude, note, share_with
       ) VALUES (
         %d, %d, 'Synthetic left bank',
         'Rive gauche synthetique', 60.0001, -135.0001,
         'Deterministic fake sub-location.', ARRAY['public_reader']
       )",
      fake_sub_location_id,
      fake_location_id
    )
  )
  DBI::dbExecute(
    test_con,
    sprintf(
      "INSERT INTO public.locations_z (
         z_id, location_id, sub_location_id, z_meters, note
       ) OVERRIDING SYSTEM VALUE VALUES
         (%d, %d, NULL, 700.00, 'Synthetic water surface datum'),
         (%d, %d, NULL, 702.50, 'Synthetic air sensor height'),
         (%d, %d, %d, 699.50, 'Synthetic snow course elevation')",
      fake_z_surface,
      fake_location_id,
      fake_z_air,
      fake_location_id,
      fake_z_snow,
      fake_location_id,
      fake_sub_location_id
    )
  )

  DBI::dbExecute(
    test_con,
    sprintf(
      "INSERT INTO continuous.timeseries (
         timeseries_id, parameter_id, media_id, aggregation_type_id,
         start_datetime, end_datetime, last_new_data,
         note, record_rate, location_id, z_id, active,
         share_with, default_owner, sensor_priority, sub_location_id,
         timezone_daily_calc, sync_remote, matrix_state_id,
         timeseries_type, default_show
       ) VALUES
         (1, %d, %d, %d, NULL, NULL, NULL,
          'Synthetic 15-minute water level.', interval '15 minutes',
          %d, %d, true, ARRAY['public_reader'], %d, 1, NULL, 0, true,
          %d, 'basic', true),
         (2, %d, %d, %d, NULL, NULL, NULL,
          'Synthetic 15-minute water temperature.', interval '15 minutes',
          %d, %d, true, ARRAY['public_reader'], %d, 1, NULL, 0, true,
          %d, 'basic', true),
         (3, %d, %d, %d, NULL, NULL, NULL,
          'Synthetic hourly air temperature.', interval '1 hour',
          %d, %d, true, ARRAY['public_reader'], %d, 1, NULL, 0, true,
          %d, 'basic', true),
         (4, %d, %d, %d, NULL, NULL, NULL,
          'Synthetic hourly precipitation totals.', interval '1 hour',
          %d, %d, true, ARRAY['public_reader'], %d, 1, NULL, 0, true,
          %d, 'basic', true),
         (5, %d, %d, %d, NULL, NULL, NULL,
          'Synthetic daily snow water equivalent.', interval '1 day',
          %d, %d, true, ARRAY['public_reader'], %d, 1, %d, 0, true,
          %d, 'basic', true),
         (6, %d, %d, %d, NULL, NULL, NULL,
          'Synthetic compound fallback water level.', interval '15 minutes',
          %d, %d, true, ARRAY['public_reader'], %d, 2, NULL, 0, true,
          %d, 'compound', true),
         (7, %d, %d, %d, NULL, NULL, NULL,
         'Synthetic hourly specific conductance.', interval '1 hour',
          %d, %d, true, ARRAY['public_reader'], %d, 1, NULL, 0, true,
          %d, 'basic', true),
         (8, %d, %d, %d, NULL, NULL, NULL,
          'Synthetic hourly water flow.', interval '1 hour',
          %d, %d, true, ARRAY['public_reader'], %d, 1, NULL, 0, true,
          %d, 'basic', true),
         (9, %d, %d, %d, NULL, NULL, NULL,
          'Synthetic hourly conductivity used as a compound member.', interval '1 hour',
          %d, %d, true, ARRAY['public_reader'], %d, 1, NULL, 0, true,
          %d, 'basic', true),
         (10, %d, %d, %d, NULL, NULL, NULL,
          'Synthetic temperature-corrected specific conductance derived from conductivity and water temperature.',
          interval '1 hour',
          %d, %d, true, ARRAY['public_reader'], %d, 2, NULL, 0, true,
          %d, 'compound', true)",
      water_level_param,
      media_surface,
      agg_instant,
      fake_location_id,
      fake_z_surface,
      owner_org,
      matrix_liquid,
      water_temp_param,
      media_surface,
      agg_instant,
      fake_location_id,
      fake_z_surface,
      owner_org,
      matrix_liquid,
      air_temp_param,
      media_atmospheric,
      agg_mean,
      fake_location_id,
      fake_z_air,
      owner_org,
      matrix_gas,
      precip_param,
      media_atmospheric,
      agg_sum,
      fake_location_id,
      fake_z_air,
      owner_org,
      matrix_liquid,
      swe_param,
      media_snow,
      agg_mean,
      fake_location_id,
      fake_z_snow,
      owner_org,
      fake_sub_location_id,
      matrix_liquid,
      water_level_param,
      media_surface,
      agg_instant,
      fake_location_id,
      fake_z_surface,
      owner_org,
      matrix_liquid,
      conductance_param,
      media_surface,
      agg_mean,
      fake_location_id,
      fake_z_surface,
      owner_org,
      matrix_liquid,
      water_flow_param,
      media_surface,
      agg_instant,
      fake_location_id,
      fake_z_surface,
      owner_org,
      matrix_liquid,
      conductivity_param,
      media_surface,
      agg_mean,
      fake_location_id,
      fake_z_surface,
      owner_org,
      matrix_liquid,
      conductance_param,
      media_surface,
      agg_mean,
      fake_location_id,
      fake_z_surface,
      owner_org,
      matrix_liquid
    )
  )

  DBI::dbExecute(
    test_con,
    "INSERT INTO public.source_adapter_capabilities (
       source_fx, data_domain, adapter_kind, enabled, note
     ) VALUES
       ('downloadSynthetic', 'continuous', 'standard', TRUE,
        'Synthetic adapter used by create_test_db fixtures.'),
       ('downloadSyntheticDiscrete', 'discrete', 'standard', TRUE,
        'Synthetic adapter used by create_test_db fixtures.')
     ON CONFLICT (source_fx, data_domain) DO UPDATE
       SET enabled = EXCLUDED.enabled"
  )

  DBI::dbExecute(
    test_con,
    "INSERT INTO continuous.timeseries_source_adapters (
       timeseries_id, source_fx, source_fx_args, fetch_priority,
       synchronize_priority, active
     ) VALUES
       (1, 'downloadSynthetic', '{\"series\":\"water_level\"}', 1, 1, TRUE),
       (2, 'downloadSynthetic', '{\"series\":\"water_temperature\"}', 1, 1, TRUE),
       (3, 'downloadSynthetic', '{\"series\":\"air_temperature\"}', 1, 1, TRUE),
       (4, 'downloadSynthetic', '{\"series\":\"precipitation\"}', 1, 1, TRUE),
       (5, 'downloadSynthetic', '{\"series\":\"swe\"}', 1, 1, TRUE),
       (7, 'downloadSynthetic', '{\"series\":\"conductance\"}', 1, 1, TRUE),
       (8, 'downloadSynthetic', '{\"series\":\"water_flow\"}', 1, 1, TRUE),
       (9, 'downloadSynthetic', '{\"series\":\"conductivity\"}', 1, 1, TRUE)"
  )

  DBI::dbExecute(
    test_con,
    "INSERT INTO continuous.timeseries_compounds (
       timeseries_id, expression_sql
     ) VALUES
       (6, NULL),
       (10, 'cond / (1 + 0.0191 * (temp - 25))')"
  )
  DBI::dbExecute(
    test_con,
    "INSERT INTO continuous.timeseries_compound_members (
       timeseries_id, member_alias, member_timeseries_id,
       member_priority, use_from, use_to
     ) VALUES
       (6, 'primary_level', 1, 1, NULL, NULL),
       (6, 'backup_level', 2, 2, '2023-01-05 00:00+00', NULL),
       (10, 'temp', 2, 1, NULL, NULL),
       (10, 'cond', 9, 1, NULL, NULL)"
  )

  DBI::dbExecute(
    test_con,
    "INSERT INTO continuous.measurements_continuous (
       timeseries_id, datetime, value, period, imputed, no_source_update,
       measurement_row_id
     )
     SELECT
       1,
       gs.datetime,
       round(
         (10 + sin(extract(epoch FROM gs.datetime) / 86400.0) * 0.25)::numeric,
         3
       ),
       interval '15 minutes',
       false,
       false,
       1001000000 + row_number() OVER (ORDER BY gs.datetime)
     FROM generate_series(
       '2020-01-01 00:00+00'::timestamptz,
       '2024-01-01 00:00+00'::timestamptz,
       interval '15 minutes'
     ) AS gs(datetime)"
  )
  DBI::dbExecute(
    test_con,
    "INSERT INTO continuous.measurements_continuous (
       timeseries_id, datetime, value, period, imputed, no_source_update,
       measurement_row_id
     )
     SELECT
       2,
       gs.datetime,
       round(
         (4 + cos(extract(epoch FROM gs.datetime) / 43200.0) * 1.5)::numeric,
         3
       ),
       interval '15 minutes',
       mod((row_number() OVER (ORDER BY gs.datetime))::integer, 37) = 0,
       false,
       1002000000 + row_number() OVER (ORDER BY gs.datetime)
     FROM generate_series(
       '2020-01-01 00:00+00'::timestamptz,
       '2024-01-01 00:00+00'::timestamptz,
       interval '15 minutes'
     ) AS gs(datetime)"
  )
  DBI::dbExecute(
    test_con,
    "INSERT INTO continuous.measurements_continuous (
       timeseries_id, datetime, value, period, imputed, no_source_update,
       measurement_row_id
     )
     SELECT
       3,
       gs.datetime,
       round(
         (-12 + sin(extract(epoch FROM gs.datetime) / 172800.0) * 8)::numeric,
         2
       ),
       interval '1 hour',
       false,
       false,
       1003000000 + row_number() OVER (ORDER BY gs.datetime)
     FROM generate_series(
       '2020-01-01 00:00+00'::timestamptz,
       '2024-01-01 00:00+00'::timestamptz,
       interval '1 hour'
     ) AS gs(datetime)"
  )
  DBI::dbExecute(
    test_con,
    "INSERT INTO continuous.measurements_continuous (
       timeseries_id, datetime, value, period, imputed, no_source_update,
       measurement_row_id
     )
     SELECT
       4,
       gs.datetime,
       CASE
         WHEN mod((row_number() OVER (ORDER BY gs.datetime))::integer, 8) = 0 THEN 0.6
         WHEN mod((row_number() OVER (ORDER BY gs.datetime))::integer, 13) = 0 THEN 1.2
         ELSE 0
       END,
       interval '1 hour',
       false,
       false,
       1004000000 + row_number() OVER (ORDER BY gs.datetime)
     FROM generate_series(
       '2020-01-01 00:00+00'::timestamptz,
       '2024-01-01 00:00+00'::timestamptz,
       interval '1 hour'
     ) AS gs(datetime)"
  )
  DBI::dbExecute(
    test_con,
    "INSERT INTO continuous.measurements_continuous (
       timeseries_id, datetime, value, period, imputed, no_source_update,
       measurement_row_id
     )
     SELECT
       5,
       gs.datetime,
       100 + row_number() OVER (ORDER BY gs.datetime) * 3,
       interval '1 day',
       false,
       false,
       1005000000 + row_number() OVER (ORDER BY gs.datetime)
     FROM generate_series(
       '2020-01-01 12:00+00'::timestamptz,
       '2024-01-01 12:00+00'::timestamptz,
       interval '1 day'
     ) AS gs(datetime)"
  )
  DBI::dbExecute(
    test_con,
    "INSERT INTO continuous.measurements_continuous (
       timeseries_id, datetime, value, period, imputed, no_source_update,
       measurement_row_id
     )
     SELECT
       7,
       gs.datetime,
       150 + row_number() OVER (ORDER BY gs.datetime) * 0.5,
       interval '1 hour',
       false,
       false,
       1007000000 + row_number() OVER (ORDER BY gs.datetime)
     FROM generate_series(
       '2020-01-01 00:00+00'::timestamptz,
       '2024-01-01 00:00+00'::timestamptz,
       interval '1 hour'
     ) AS gs(datetime)"
  )
  DBI::dbExecute(
    test_con,
    "INSERT INTO continuous.measurements_continuous (
       timeseries_id, datetime, value, period, imputed, no_source_update,
       measurement_row_id
     )
     SELECT
       8,
       gs.datetime,
       round(
         (25 + sin(extract(epoch FROM gs.datetime) / 129600.0) * 4)::numeric,
         3
       ),
       interval '1 hour',
       false,
       false,
       1008000000 + row_number() OVER (ORDER BY gs.datetime)
     FROM generate_series(
       '2020-01-01 00:00+00'::timestamptz,
       '2024-01-01 00:00+00'::timestamptz,
       interval '1 hour'
     ) AS gs(datetime)"
  )
  DBI::dbExecute(
    test_con,
    "INSERT INTO continuous.measurements_continuous (
       timeseries_id, datetime, value, period, imputed, no_source_update,
       measurement_row_id
     )
     SELECT
       9,
       gs.datetime,
       round(
         (138 + sin(extract(epoch FROM gs.datetime) / 216000.0) * 18 +
          cos(extract(epoch FROM gs.datetime) / 604800.0) * 7)::numeric,
         3
       ),
       interval '1 hour',
       false,
       false,
       1009000000 + row_number() OVER (ORDER BY gs.datetime)
     FROM generate_series(
       '2020-01-01 00:00+00'::timestamptz,
       '2024-01-01 00:00+00'::timestamptz,
       interval '1 hour'
     ) AS gs(datetime)"
  )

  DBI::dbExecute(
    test_con,
    sprintf(
      "INSERT INTO continuous.grades (
         grade_id, timeseries_id, grade_type_id, start_datetime, end_datetime
       ) VALUES
         (1, 1, %d, '2020-01-01 00:00+00', '2022-01-01 00:00+00'),
         (2, 1, %d, '2022-01-01 00:00+00', '2024-01-02 00:00+00'),
         (3, 2, %d, '2020-01-01 00:00+00', '2024-01-02 00:00+00'),
         (4, 9, %d, '2020-01-01 00:00+00', '2024-01-02 00:00+00'),
         (5, 10, %d, '2020-01-01 00:00+00', '2024-01-02 00:00+00')",
      grade_a,
      grade_b,
      grade_a,
      grade_b,
      grade_a
    )
  )
  DBI::dbExecute(
    test_con,
    sprintf(
      "INSERT INTO continuous.approvals (
         approval_id, timeseries_id, approval_type_id, start_datetime, end_datetime
       ) VALUES
         (1, 1, %d, '2020-01-01 00:00+00', '2022-07-01 00:00+00'),
         (2, 1, %d, '2022-07-01 00:00+00', '2024-01-02 00:00+00'),
         (3, 3, %d, '2020-01-01 00:00+00', '2024-01-02 00:00+00'),
         (4, 9, %d, '2020-01-01 00:00+00', '2024-01-02 00:00+00'),
         (5, 10, %d, '2020-01-01 00:00+00', '2024-01-02 00:00+00')",
      approval_a,
      approval_n,
      approval_a,
      approval_a,
      approval_a
    )
  )
  DBI::dbExecute(
    test_con,
    sprintf(
      "INSERT INTO continuous.qualifiers (
         qualifier_id, timeseries_id, qualifier_type_id, start_datetime, end_datetime
       ) VALUES
         (1, 1, %d, '2023-01-03 00:00+00', '2023-01-04 00:00+00'),
         (2, 2, %d, '2023-01-02 00:00+00', '2023-01-02 12:00+00')",
      qualifier_ice,
      qualifier_ice
    )
  )
  DBI::dbExecute(
    test_con,
    sprintf(
      "INSERT INTO continuous.owners (
         owner_id, timeseries_id, organization_id, start_datetime, end_datetime
       ) VALUES
         (1, 1, %d, '2020-01-01 00:00+00', '2022-07-01 00:00+00'),
         (2, 1, %d, '2022-07-01 00:00+00', '2024-01-02 00:00+00'),
         (3, 2, %d, '2020-01-01 00:00+00', '2024-01-02 00:00+00'),
         (4, 9, %d, '2020-01-01 00:00+00', '2024-01-02 00:00+00'),
         (5, 10, %d, '2020-01-01 00:00+00', '2024-01-02 00:00+00')",
      owner_org,
      contributor_org,
      owner_org,
      owner_org,
      owner_org
    )
  )
  DBI::dbExecute(
    test_con,
    sprintf(
      "INSERT INTO continuous.contributors (
         contributor_id, timeseries_id, organization_id, start_datetime, end_datetime
       ) VALUES
         (1, 1, %d, '2020-01-01 00:00+00', '2022-07-01 00:00+00'),
         (2, 1, %d, '2022-07-01 00:00+00', '2024-01-02 00:00+00'),
         (3, 3, %d, '2020-01-01 00:00+00', '2024-01-02 00:00+00'),
         (4, 9, %d, '2020-01-01 00:00+00', '2024-01-02 00:00+00'),
         (5, 10, %d, '2020-01-01 00:00+00', '2024-01-02 00:00+00')",
      contributor_org,
      owner_org,
      contributor_org,
      contributor_org,
      contributor_org
    )
  )
  DBI::dbExecute(
    test_con,
    sprintf(
      "INSERT INTO continuous.corrections (
         correction_id, timeseries_id, start_datetime, end_datetime,
         correction_type, value1, value2, timestep_window, equation
       ) VALUES
         (1, 1, '2023-01-03 00:00+00', '2023-01-04 00:00+00',
          %d, 0.25, NULL, NULL, NULL)",
      correction_offset
    )
  )

  DBI::dbExecute(
    test_con,
    sprintf(
      "INSERT INTO discrete.sample_series (
         sample_series_id, location_id, sub_location_id, synch_from,
         synch_to, default_owner, default_contributor, last_new_data,
         active, note, sync_remote
       ) VALUES (
         1, %d, %d, '2023-01-01 00:00+00',
         '2023-01-10 00:00+00', %d, %d, '2023-01-10 00:00+00',
         true,
         'Synthetic sample series for automated tests.', true
       )",
      fake_location_id,
      fake_sub_location_id,
      owner_org,
      contributor_org
    )
  )
  DBI::dbExecute(
    test_con,
    "INSERT INTO discrete.sample_series_source_adapters (
       sample_series_id, source_fx, source_fx_args, fetch_priority,
       synchronize_priority, active
     ) VALUES (
       1, 'downloadSyntheticDiscrete',
       '{\"series\":\"synthetic_samples\"}', 1, 1, TRUE
     )"
  )
  DBI::dbWithTransaction(
    test_con,
    {
      DBI::dbExecute(
        test_con,
        sprintf(
          "INSERT INTO discrete.samples (
         sample_id, location_id, sub_location_id, media_id, depth_height_m, datetime,
         target_datetime, collection_method_id, sample_type_id, sample_volume_ml,
         grade_type_id, approval_type_id, owner,
         contributor, sampling_org_id, share_with, source_adapter_function,
         no_source_update, note, external_sample_id, import_source_id
       ) VALUES
         (1, %d, %d, %d, 0.5, '2023-01-01 12:00+00',
          '2023-01-01 12:00+00', %d, %d, 250, %d, %d,
          %d, %d, %d, ARRAY['public_reader'], 'synthetic_fixture',
          false, 'Synthetic water quality sample 1.', 'SYN-S1', NULL),
         (2, %d, %d, %d, 0.5, '2023-02-01 12:00+00',
          '2023-02-01 12:00+00', %d, %d, 250, %d, %d,
          %d, %d, %d, ARRAY['public_reader'], 'synthetic_fixture',
          false, 'Synthetic water quality sample 2.', 'SYN-S2', NULL),
         (3, %d, %d, %d, 0.5, '2023-03-01 12:00+00',
          '2023-03-01 12:00+00', %d, %d, 500, %d, %d,
          %d, %d, %d, ARRAY['public_reader'], 'synthetic_fixture',
          false, 'Synthetic water quality sample 3.', 'SYN-S3', NULL)",
          fake_location_id,
          fake_sub_location_id,
          media_surface,
          collection_method_id,
          sample_type_id,
          grade_a,
          approval_a,
          owner_org,
          contributor_org,
          owner_org,
          fake_location_id,
          fake_sub_location_id,
          media_surface,
          collection_method_id,
          sample_type_id,
          grade_b,
          approval_n,
          owner_org,
          contributor_org,
          owner_org,
          fake_location_id,
          fake_sub_location_id,
          media_surface,
          collection_method_id,
          sample_type_id,
          grade_a,
          approval_a,
          owner_org,
          contributor_org,
          owner_org
        )
      )
      DBI::dbExecute(
        test_con,
        sprintf(
          "INSERT INTO discrete.samples (
         sample_id, location_id, sub_location_id, media_id, depth_height_m, datetime,
         target_datetime, collection_method_id, sample_type_id,
         sample_volume_ml, purge_volume_l, purge_time_min, flow_rate_l_min,
         grade_type_id, approval_type_id, owner,
         contributor, sampling_org_id, share_with, source_adapter_function,
         no_source_update, note, external_sample_id, import_source_id
       ) VALUES
         (4, %d, %d, %d, 0.5, '2023-04-01 12:00+00',
          '2023-04-01 12:00+00', %d, %d,
          1000, NULL, NULL, NULL, %d, %d,
          %d, %d, %d, ARRAY['public_reader'], 'synthetic_fixture',
          false, 'Routine spring freshet surface-water chemistry sample.', 'SYN-S4', NULL),
         (5, %d, %d, %d, 0.5, '2023-04-01 12:05+00',
          '2023-04-01 12:00+00', %d, %d,
          1000, NULL, NULL, NULL, %d, %d,
          %d, %d, %d, ARRAY['public_reader'], 'synthetic_fixture',
          false, 'Field replicate paired with SYN-S4.', 'SYN-S5', NULL),
         (6, NULL, NULL, %d, 0.5, '2023-04-01 12:10+00',
          '2023-04-01 12:00+00', %d, %d,
          500, NULL, NULL, NULL, %d, %d,
          %d, %d, %d, ARRAY['public_reader'], 'synthetic_fixture',
          true, %s, 'SYN-S6', NULL),
         (7, %d, %d, %d, -4.2, '2023-05-15 18:00+00',
          '2023-05-15 18:00+00', %d, %d,
          1000, 18.5, 21, 0.9, %d, %d,
          %d, %d, %d, ARRAY['public_reader'], 'synthetic_fixture',
          false, 'Pumped groundwater chemistry sample with purge metadata.', 'SYN-S7', NULL),
         (8, %d, %d, %d, NULL, '2023-06-01 09:00+00',
          '2023-06-01 09:00+00', %d, %d,
          750, NULL, NULL, NULL, %d, %d,
          %d, %d, %d, ARRAY['public_reader'], 'synthetic_fixture',
          false, 'Rain-water grab sample after a synthetic storm event.', 'SYN-S8', NULL)",
          fake_location_id,
          fake_sub_location_id,
          media_surface,
          collection_method_bottle,
          sample_type_routine,
          grade_a,
          approval_a,
          owner_org,
          contributor_org,
          owner_org,
          fake_location_id,
          fake_sub_location_id,
          media_surface,
          collection_method_bottle,
          sample_type_field_replicate,
          grade_a,
          approval_a,
          owner_org,
          contributor_org,
          owner_org,
          media_surface,
          collection_method_bottle,
          sample_6_type,
          grade_a,
          approval_a,
          owner_org,
          contributor_org,
          owner_org,
          DBI::dbQuoteString(test_con, sample_6_note),
          fake_location_id,
          fake_sub_location_id,
          media_groundwater,
          collection_method_pump,
          sample_type_routine,
          grade_b,
          approval_n,
          owner_org,
          contributor_org,
          owner_org,
          fake_location_id,
          fake_sub_location_id,
          media_rain,
          collection_method_id,
          sample_type_routine,
          grade_a,
          approval_a,
          owner_org,
          contributor_org,
          owner_org
        )
      )
      DBI::dbExecute(
        test_con,
        sprintf(
          "INSERT INTO discrete.sample_qualifiers (
             sample_id,
             qualifier_type_id
           ) VALUES (1, %d)",
          qualifier_ice
        )
      )

      sample_group_id <- DBI::dbGetQuery(
        test_con,
        sprintf(
          "INSERT INTO discrete.sample_groups (
               group_type,
               group_code,
               group_name,
               start_datetime,
               end_datetime,
               owner,
               contributor,
               note,
               share_with
             ) VALUES (
               'field_event',
               'SYN-G1',
               'Synthetic April surface-water QC group',
               '2023-04-01 12:00+00',
               '2023-04-01 12:10+00',
               %d,
               %d,
               'Groups the routine sample, replicate, and field blank.',
               ARRAY['public_reader']
             )
             RETURNING sample_group_id",
          owner_org,
          contributor_org
        )
      )$sample_group_id[[1]]

      DBI::dbExecute(
        test_con,
        sprintf(
          "INSERT INTO discrete.sample_group_members (
               sample_group_id,
               sample_id,
               sequence_in_group,
               note
             ) VALUES
               (%d, 4, 1, 'Primary routine sample.'),
               (%d, 5, 2, 'Field replicate.'),
               (%d, 6, 3, 'Field blank.');",
          sample_group_id,
          sample_group_id,
          sample_group_id
        )
      )

      replicate_group_id <- DBI::dbGetQuery(
        test_con,
        sprintf(
          "INSERT INTO discrete.sample_groups (
               group_type,
               group_code,
               group_name,
               start_datetime,
               end_datetime,
               owner,
               contributor,
               note,
               share_with
             ) VALUES (
               'replicate_set',
               'SYN-R1',
               'Synthetic field replicate set',
               '2023-04-01 12:00+00',
               '2023-04-01 12:05+00',
               %d,
               %d,
               'Groups the primary routine sample and its field replicate.',
               ARRAY['public_reader']
             )
             RETURNING sample_group_id",
          owner_org,
          contributor_org
        )
      )$sample_group_id[[1]]

      DBI::dbExecute(
        test_con,
        sprintf(
          "INSERT INTO discrete.sample_group_members (
               sample_group_id,
               sample_id,
               sequence_in_group,
               note
             ) VALUES
               (%d, 4, 1, 'Primary routine sample.'),
               (%d, 5, 2, 'Field replicate.');",
          replicate_group_id,
          replicate_group_id
        )
      )
    }
  )
  DBI::dbExecute(
    test_con,
    sprintf(
      "INSERT INTO discrete.results (
         result_id, sample_id, result_type_id, parameter_id, sample_fraction_id,
         result, result_condition_id, result_condition_value,
         result_value_type_id, analysis_datetime, share_with, no_source_update,
         matrix_state_id
       ) VALUES
         (1, 1, %d, %d, %d, 6.7, NULL, NULL, %d,
          '2023-01-02 12:00+00', ARRAY['public_reader'], false, %d),
         (2, 1, %d, %d, %d, 118, NULL, NULL, %d,
          '2023-01-02 12:00+00', ARRAY['public_reader'], false, %d),
         (3, 2, %d, %d, %d, 6.9, NULL, NULL, %d,
          '2023-02-02 12:00+00', ARRAY['public_reader'], false, %d),
         (4, 2, %d, %d, %d, 124, NULL, NULL, %d,
          '2023-02-02 12:00+00', ARRAY['public_reader'], false, %d),
         (5, 3, %d, %d, %d, NULL, %d, 0.01, %d,
          '2023-03-02 12:00+00', ARRAY['public_reader'], false, %d)",
      result_type_field,
      ph_param,
      sample_fraction_total,
      result_value_actual,
      matrix_liquid,
      result_type_lab,
      conductance_param,
      sample_fraction_total,
      result_value_actual,
      matrix_liquid,
      result_type_field,
      water_temp_param,
      sample_fraction_total,
      result_value_actual,
      matrix_liquid,
      result_type_lab,
      conductance_param,
      sample_fraction_total,
      result_value_actual,
      matrix_liquid,
      result_type_lab,
      conductance_param,
      sample_fraction_total,
      result_condition_id,
      result_value_actual,
      matrix_liquid
    )
  )

  # Synthetic alkalinity results use a fixed pH 4.5 titration endpoint.
  # Results 6-15
  DBI::dbExecute(
    test_con,
    sprintf(
      "INSERT INTO discrete.results (
       result_id, sample_id, result_type_id, parameter_id, sample_fraction_id,
       result, result_condition_id, result_condition_value,
       result_value_type_id, reporting_basis_id, protocol_method_id,
       lab_id, analysis_datetime, share_with, no_source_update,
       matrix_state_id, endpoint_mode, endpoint_ph
     ) VALUES
       (6, 4, %d, %d, NULL, 7.1, NULL, NULL, %d, NULL, NULL, NULL,
        '2023-04-01 12:05+00', ARRAY['public_reader'], false, %d, NULL, NULL),
       (7, 4, %d, %d, NULL, 5.8, NULL, NULL, %d, NULL, NULL, NULL,
        '2023-04-01 12:05+00', ARRAY['public_reader'], false, %d, NULL, NULL),
       (8, 4, %d, %d, NULL, 3.4, NULL, NULL, %d, %d, NULL, NULL,
        '2023-04-01 12:05+00', ARRAY['public_reader'], false, %d, NULL, NULL),
       (9, 4, %d, %d, NULL, 129.6, NULL, NULL, %d, NULL, NULL, NULL,
        '2023-04-01 12:05+00', ARRAY['public_reader'], false, %d, NULL, NULL),
       (10, 4, %d, %d, %d, 68, NULL, NULL, %d, %d, %d, %d,
        '2023-04-02 09:00+00', ARRAY['public_reader'], false, %d, 'fixed', 4.5),
       (11, 4, %d, %d, %d, 74, NULL, NULL, %d, %d, %d, %d,
        '2023-04-02 09:00+00', ARRAY['public_reader'], false, %d, NULL, NULL),
       (12, 4, %d, %d, %d, 1.7, NULL, NULL, %d, NULL, %d, %d,
        '2023-04-02 09:00+00', ARRAY['public_reader'], false, %d, NULL, NULL),
       (13, 4, %d, %d, %d, 3.6, NULL, NULL, %d, NULL, %d, %d,
        '2023-04-02 09:00+00', ARRAY['public_reader'], false, %d, NULL, NULL),
       (14, 5, %d, %d, NULL, 7.0, NULL, NULL, %d, NULL, NULL, NULL,
        '2023-04-01 12:10+00', ARRAY['public_reader'], false, %d, NULL, NULL),
       (15, 5, %d, %d, NULL, 127.9, NULL, NULL, %d, NULL, NULL, NULL,
        '2023-04-01 12:10+00', ARRAY['public_reader'], false, %d, NULL, NULL)",
      result_type_field,
      ph_param,
      result_value_actual,
      matrix_liquid,
      result_type_field,
      water_temp_param,
      result_value_actual,
      matrix_liquid,
      result_type_field,
      turbidity_param,
      result_value_estimated,
      reporting_basis_turb,
      matrix_liquid,
      result_type_field,
      conductance_param,
      result_value_calculated,
      matrix_liquid,
      result_type_lab,
      alkalinity_param,
      sample_fraction_total,
      result_value_actual,
      reporting_basis_caco3,
      protocol_method_id,
      laboratory_id,
      matrix_liquid,
      result_type_lab,
      hardness_param,
      sample_fraction_total,
      result_value_actual,
      reporting_basis_caco3,
      protocol_method_id,
      laboratory_id,
      matrix_liquid,
      result_type_lab,
      chloride_param,
      sample_fraction_dissolved,
      result_value_actual,
      protocol_method_id,
      laboratory_id,
      matrix_liquid,
      result_type_lab,
      sulfate_param,
      sample_fraction_dissolved,
      result_value_actual,
      protocol_method_id,
      laboratory_id,
      matrix_liquid,
      result_type_field,
      ph_param,
      result_value_actual,
      matrix_liquid,
      result_type_field,
      conductance_param,
      result_value_actual,
      matrix_liquid
    )
  )

  # Results 16-26
  DBI::dbExecute(
    test_con,
    sprintf(
      "INSERT INTO discrete.results (
       result_id, sample_id, result_type_id, parameter_id, sample_fraction_id,
       result, result_condition_id, result_condition_value,
       result_value_type_id, reporting_basis_id, protocol_method_id,
       lab_id, analysis_datetime, share_with, no_source_update,
       matrix_state_id, endpoint_mode, endpoint_ph
     ) VALUES
       (16, 6, %d, %d, %d, NULL, %d, 0.02, %d, NULL, %d, %d,
        '2023-04-02 09:30+00', ARRAY['public_reader'], true, %d, NULL, NULL),
       (17, 6, %d, %d, %d, NULL, %d, 0.05, %d, NULL, %d, %d,
        '2023-04-02 09:30+00', ARRAY['public_reader'], true, %d, NULL, NULL),
       (18, 7, %d, %d, NULL, 6.8, NULL, NULL, %d, NULL, NULL, NULL,
        '2023-05-15 18:15+00', ARRAY['public_reader'], false, %d, NULL, NULL),
       (19, 7, %d, %d, NULL, 412, NULL, NULL, %d, NULL, NULL, NULL,
        '2023-05-15 18:15+00', ARRAY['public_reader'], false, %d, NULL, NULL),
       (20, 7, %d, %d, %d, 182, NULL, NULL, %d, %d, %d, %d,
        '2023-05-16 10:00+00', ARRAY['public_reader'], false, %d, 'fixed', 4.5),
       (21, 7, %d, %d, %d, 96, NULL, NULL, %d, %d, %d, %d,
        '2023-05-16 10:00+00', ARRAY['public_reader'], false, %d, NULL, NULL),
       (22, 7, %d, %d, %d, 12.4, NULL, NULL, %d, NULL, %d, %d,
        '2023-05-16 10:00+00', ARRAY['public_reader'], false, %d, NULL, NULL),
       (23, 7, %d, %d, %d, 18.1, NULL, NULL, %d, NULL, %d, %d,
        '2023-05-16 10:00+00', ARRAY['public_reader'], false, %d, NULL, NULL),
       (24, 8, %d, %d, NULL, 5.6, NULL, NULL, %d, NULL, NULL, NULL,
        '2023-06-01 09:15+00', ARRAY['public_reader'], false, %d, NULL, NULL),
       (25, 8, %d, %d, NULL, 22.5, NULL, NULL, %d, NULL, NULL, NULL,
        '2023-06-01 09:15+00', ARRAY['public_reader'], false, %d, NULL, NULL),
       (26, 8, %d, %d, %d, NULL, %d, 0.02, %d, NULL, %d, %d,
        '2023-06-02 08:00+00', ARRAY['public_reader'], false, %d, NULL, NULL)",
      result_type_lab,
      chloride_param,
      sample_fraction_dissolved,
      result_condition_id,
      result_value_actual,
      protocol_method_id,
      laboratory_id,
      matrix_liquid,
      result_type_lab,
      sulfate_param,
      sample_fraction_dissolved,
      result_condition_id,
      result_value_actual,
      protocol_method_id,
      laboratory_id,
      matrix_liquid,
      result_type_field,
      ph_param,
      result_value_actual,
      matrix_liquid,
      result_type_field,
      conductivity_param,
      result_value_actual,
      matrix_liquid,
      result_type_lab,
      alkalinity_param,
      sample_fraction_total,
      result_value_actual,
      reporting_basis_caco3,
      protocol_method_id,
      laboratory_id,
      matrix_liquid,
      result_type_lab,
      hardness_param,
      sample_fraction_total,
      result_value_actual,
      reporting_basis_caco3,
      protocol_method_id,
      laboratory_id,
      matrix_liquid,
      result_type_lab,
      chloride_param,
      sample_fraction_dissolved,
      result_value_actual,
      protocol_method_id,
      laboratory_id,
      matrix_liquid,
      result_type_lab,
      sulfate_param,
      sample_fraction_dissolved,
      result_value_actual,
      protocol_method_id,
      laboratory_id,
      matrix_liquid,
      result_type_field,
      ph_param,
      result_value_actual,
      matrix_liquid,
      result_type_field,
      conductivity_param,
      result_value_estimated,
      matrix_liquid,
      result_type_lab,
      chloride_param,
      sample_fraction_dissolved,
      result_condition_id,
      result_value_actual,
      protocol_method_id,
      laboratory_id,
      matrix_liquid
    )
  )

  message("Inserting composite discrete result fixture...")
  DBI::dbWithTransaction(
    test_con,
    {
      DBI::dbExecute(
        test_con,
        sprintf(
          "INSERT INTO discrete.samples (
             sample_id, location_id, sub_location_id, media_id, datetime,
             target_datetime, collection_method_id, sample_type_id, grade_type_id,
             approval_type_id, owner, contributor, sampling_org_id, share_with,
             source_adapter_function, no_source_update, note,
             external_sample_id, import_source_id
           ) VALUES (
             9, %d, %d, %d, '2023-03-15 15:00+00',
             '2023-03-15 15:00+00', %d, %d, %d,
             %d, %d, %d, %d, ARRAY['public_reader'],
             'synthetic_fixture', false,
             'Synthetic snow survey with ten SWE component observations.',
             'SYN-S9', NULL
           )",
          fake_location_id,
          fake_sub_location_id,
          media_snow,
          collection_method_id,
          sample_type_routine,
          grade_a,
          approval_a,
          owner_org,
          contributor_org,
          owner_org
        )
      )

      DBI::dbExecute(
        test_con,
        sprintf(
          "INSERT INTO discrete.sample_qualifiers (
             sample_id, qualifier_type_id, note
           ) VALUES
             (9, %d, 'Snow and ice conditions affected field collection.'),
             (9, %d, 'Survey contains an estimated component value.')",
          qualifier_ice,
          qualifier_estimated
        )
      )
      DBI::dbExecute(
        test_con,
        "INSERT INTO discrete.sample_observers (
           sample_id, observer_id, observer_role, note
         ) VALUES
           (9, 1, 'sampler', 'Collected the snow cores.'),
           (9, 2, 'recorder', 'Recorded component measurements in the field.')"
      )

      # Composite writers explicitly defer commit-time validation while the
      # parent has its temporary NULL and defer row-by-row refresh until all
      # components have been inserted.
      set_result_aggregation_constraints(test_con, "deferred")
      DBI::dbExecute(
        test_con,
        "SET LOCAL aquacache.defer_result_aggregation_refresh = 'on'"
      )
      DBI::dbExecute(
        test_con,
        sprintf(
          "INSERT INTO discrete.results (
             result_id, sample_id, result_type_id, parameter_id,
             sample_fraction_id, result, result_condition_id,
             result_condition_value, result_value_type_id, analysis_datetime,
             share_with, no_source_update, matrix_state_id,
             grade_type_id, approval_type_id
           ) VALUES
             (27, 9, %d, %d, %d, NULL, NULL, NULL, %d,
              '2023-03-15 15:30+00', ARRAY['public_reader'], false, %d, %d, %d),
             (28, 9, %d, %d, %d, NULL, NULL, NULL, %d,
              '2023-03-15 15:30+00', ARRAY['public_reader'], false, %d, %d, %d)",
          result_type_field,
          swe_param,
          sample_fraction_total,
          result_value_calculated,
          matrix_solid,
          grade_a,
          approval_a,
          result_type_field,
          snow_depth_param,
          sample_fraction_total,
          result_value_calculated,
          matrix_solid,
          grade_b,
          approval_n
        )
      )
      DBI::dbExecute(
        test_con,
        sprintf(
          "INSERT INTO discrete.result_aggregations (
             result_id, result_aggregation_type_id, calculation_arguments,
             expected_count, note
           ) VALUES
             (27, %d,
              '{\"missing_values\":\"ignore\",\"non_detects\":\"exclude\",\"rounding_digits\":1}'::jsonb,
              10, 'Arithmetic mean of included SWE observations.'),
             (28, %d,
              '{\"missing_values\":\"ignore\",\"non_detects\":\"half_condition_value\",\"multiplier\":10,\"rounding_digits\":1}'::jsonb,
              4, 'Weighted mean demonstrating weights, a non-detect policy, and an expected-count shortfall.')",
          result_aggregation_mean,
          result_aggregation_weighted_mean
        )
      )
      DBI::dbExecute(
        test_con,
        sprintf(
          "INSERT INTO discrete.result_components (
             result_id, observation_number, observation_datetime, result,
             result_condition_id, result_condition_value,
             included_in_aggregate, weight, note
           ) VALUES
             (27, 1, '2023-03-15 15:00+00', 90, NULL, NULL, true, NULL, NULL),
             (27, 2, '2023-03-15 15:02+00', 95, NULL, NULL, true, NULL, NULL),
             (27, 3, '2023-03-15 15:04+00', 100, NULL, NULL, true, NULL, NULL),
             (27, 4, '2023-03-15 15:06+00', 105, NULL, NULL, true, NULL, NULL),
             (27, 5, '2023-03-15 15:08+00', 110, NULL, NULL, true, NULL, NULL),
             (27, 6, '2023-03-15 15:10+00', 92, NULL, NULL, true, NULL, NULL),
             (27, 7, '2023-03-15 15:12+00', 98, NULL, NULL, true, NULL, NULL),
             (27, 8, '2023-03-15 15:14+00', 102, NULL, NULL, true, NULL, NULL),
             (27, 9, '2023-03-15 15:16+00', 108, NULL, NULL, true, NULL, NULL),
             (27, 10, '2023-03-15 15:18+00', 350, NULL, NULL, false, NULL,
              'Excluded synthetic outlier caused by poor core quality.'),
             (28, 1, '2023-03-15 15:00+00', 9, NULL, NULL, true, 1, NULL),
             (28, 2, NULL, 11, NULL, NULL, true, 2, NULL),
             (28, 3, '2023-03-15 15:04+00', NULL, %d, 20, true, 1,
              'Below detection; half the condition value contributes.')",
          result_condition_id
        )
      )

      refreshed_count <- DBI::dbGetQuery(
        test_con,
        "SELECT discrete.refresh_result_aggregations(
           ARRAY[27, 28]::integer[]
         ) AS updated_count"
      )$updated_count
      if (length(refreshed_count) != 1L || refreshed_count[[1]] != 2L) {
        stop(
          "Composite fixture batch refresh did not update exactly two results."
        )
      }
      DBI::dbExecute(
        test_con,
        "SET LOCAL aquacache.defer_result_aggregation_refresh = 'off'"
      )
      set_result_aggregation_constraints(test_con, "immediate")

      composite_fixture_valid <- DBI::dbGetQuery(
        test_con,
        "SELECT count(*) = 2 AND bool_and(valid) AS valid
         FROM (
           SELECT CASE result_id
             WHEN 27 THEN
               aggregation_type = 'mean'
                 AND stored_result = 100
                 AND result_is_current
                 AND component_count = 10
                 AND expected_count = 10
                 AND missing_component_count = 0
                 AND NOT has_component_shortfall
                 AND included_component_count = 9
                 AND excluded_component_count = 1
                 AND excluded_observation_numbers = ARRAY[10]
             WHEN 28 THEN
               aggregation_type = 'weighted_mean'
                 AND stored_result = 102.5
                 AND result_is_current
                 AND component_count = 3
                 AND expected_count = 4
                 AND missing_component_count = 1
                 AND has_component_shortfall
                 AND included_component_count = 3
                 AND excluded_component_count = 0
                 AND missing_or_conditioned_component_count = 1
                 AND non_detect_component_count = 1
                 AND included_weight_sum = 4
                 AND contributing_component_count = 3
             ELSE false
           END AS valid
           FROM discrete.result_aggregation_summary
           WHERE result_id IN (27, 28)
         ) fixture_results"
      )$valid
      if (
        length(composite_fixture_valid) != 1L ||
          !isTRUE(composite_fixture_valid[[1]])
      ) {
        stop("Failed to create the composite discrete result fixture.")
      }

      composite_associations_valid <- DBI::dbGetQuery(
        test_con,
        "SELECT
           (SELECT count(*) = 2
            FROM discrete.sample_qualifiers
            WHERE sample_id = 9) AND
           (SELECT array_agg(observer_role ORDER BY observer_role) =
                     ARRAY['recorder', 'sampler']
            FROM discrete.sample_observers
            WHERE sample_id = 9) AND
           (SELECT count(*) = 1
            FROM discrete.samples_metadata_en
            WHERE sample_id = 9
              AND cardinality(sample_qualifier_ids) = 2) AND
           (SELECT count(*) = 2
            FROM discrete.results_metadata_en
            WHERE sample_id = 9
              AND result_id IN (27, 28)
              AND aggregation_type IS NOT NULL
               AND lab_report_no IS NULL
               AND lab_sample_no IS NULL
              AND result_grade_id IS NOT NULL
              AND result_grade_code IS NOT NULL
              AND result_approval_id IS NOT NULL
               AND result_approval_code IS NOT NULL)
             AS valid"
      )$valid
      if (
        length(composite_associations_valid) != 1L ||
          !isTRUE(composite_associations_valid[[1]])
      ) {
        stop(
          "Failed to create or expose the composite sample associations."
        )
      }
    }
  )

  message("Inserting sample spatial data...")
  # Insert a sample row into spatial.vectors
  df <- data.frame(
    feature_name = "sample_feature",
    description = "This is a sample vector layer.",
    x = 0,
    y = 0,
    stringsAsFactors = FALSE
  )
  test_vect <- terra::vect(
    x = df,
    geom = c("x", "y"),
    crs = "EPSG:4326"
  )
  suppressWarnings(insertACVector(
    con = test_con,
    geom = test_vect,
    layer_name = "sample_layer",
    feature_name_col = "feature_name",
    description_col = "description",
    ask = FALSE
  ))

  # Insert basic application schema data
  message("Inserting placeholder data for application user set text...")
  text <- data.frame(
    id = c("news_head", "news_body", "hr"),
    text_en = c(
      "<h3>Updates and changes</h3><br>",
      "This page can be used to post news and updates about this application or the underlying data. It is currently just a placeholder to demonstrate how to include static text content in the database and display it on the frontend.",
      "<hr>"
    ),
    text_fr = c(
      "<h3>Mises \u00e0 jour et changements</h3><br>",
      "Cette page peut \u00eatre utilis\u00e9e pour publier des nouvelles et des mises \u00e0 jour sur cette application ou les donn\u00e9es sous-jacentes. Il s'agit actuellement d'un simple espace r\u00e9serv\u00e9 pour d\u00e9montrer comment inclure du contenu texte statique dans la base de donn\u00e9es et l'afficher sur cette application.",
      "<hr>"
    )
  )
  for (i in seq_len(nrow(text))) {
    DBI::dbExecute(
      test_con,
      sprintf(
        "INSERT INTO application.text (id, text_en, text_fr)
         VALUES (%s, %s, %s)",
        DBI::dbQuoteString(test_con, text$id[i]),
        DBI::dbQuoteString(test_con, text$text_en[i]),
        DBI::dbQuoteString(test_con, text$text_fr[i])
      )
    )
  }

  content <- DBI::dbGetQuery(
    con,
    "SELECT page, position, content_type, content_id FROM application.page_content WHERE content_id IN ('news_head', 'news_body', 'hr')"
  )
  for (i in seq_len(nrow(content))) {
    DBI::dbExecute(
      test_con,
      sprintf(
        "INSERT INTO application.page_content (page, position, content_type, content_id)
         VALUES (%s, %d, %s, %s)",
        DBI::dbQuoteString(test_con, content$page[i]),
        content$position[i],
        DBI::dbQuoteString(test_con, content$content_type[i]),
        DBI::dbQuoteString(test_con, content$content_id[i])
      )
    )
  }

  # Reset all sequences in the test database to avoid conflicts with future inserts
  reset_identity_sequences <- function(con) {
    sql <- "
    SELECT
      seq_ns.nspname AS sequence_schema,
      seq.relname AS sequence_name,
      tbl_ns.nspname AS table_schema,
      tbl.relname AS table_name,
      col.attname AS column_name
    FROM pg_catalog.pg_class seq
    JOIN pg_catalog.pg_namespace seq_ns
      ON seq_ns.oid = seq.relnamespace
    JOIN pg_catalog.pg_depend dep
      ON dep.objid = seq.oid
    JOIN pg_catalog.pg_class tbl
      ON tbl.oid = dep.refobjid
    JOIN pg_catalog.pg_namespace tbl_ns
      ON tbl_ns.oid = tbl.relnamespace
    JOIN pg_catalog.pg_attribute col
      ON col.attrelid = tbl.oid
     AND col.attnum = dep.refobjsubid
    WHERE seq.relkind = 'S'
      AND dep.deptype IN ('a', 'i')
      AND seq_ns.nspname NOT IN ('pg_catalog', 'information_schema');
    "

    seqs <- DBI::dbGetQuery(con, sql)

    for (i in seq_len(nrow(seqs))) {
      seq_name <- DBI::dbQuoteIdentifier(
        con,
        DBI::Id(
          schema = seqs$sequence_schema[i],
          table = seqs$sequence_name[i]
        )
      )

      tbl_name <- DBI::dbQuoteIdentifier(
        con,
        DBI::Id(
          schema = seqs$table_schema[i],
          table = seqs$table_name[i]
        )
      )

      col_name <- DBI::dbQuoteIdentifier(con, seqs$column_name[i])

      reset_sql <- sprintf(
        "SELECT setval(
           %s::regclass,
           CASE
             WHEN (SELECT MAX(%s) FROM %s) IS NULL THEN 1
             ELSE (SELECT MAX(%s) FROM %s)
           END,
           (SELECT MAX(%s) FROM %s) IS NOT NULL
         );",
        DBI::dbQuoteString(con, as.character(seq_name)),
        col_name,
        tbl_name,
        col_name,
        tbl_name,
        col_name,
        tbl_name
      )

      DBI::dbExecute(con, reset_sql)
    }

    invisible(seqs)
  }
  message("Resetting identity sequences in the test database...")
  reset_identity_sequences(test_con)

  # The schema-only restore creates audit.history_boundaries without rows, and
  # the copied registry contains history dates from the source database. Those
  # dates do not describe the new test database. Establish the audit baseline
  # only after its complete initial snapshot has been loaded; from this point
  # onward the restored audit triggers can support reliable reconstruction.
  message("Initializing test database audit history boundaries...")
  test_history_started_at <- DBI::dbGetQuery(
    test_con,
    "SELECT clock_timestamp() AS history_started_at"
  )$history_started_at[[1]]

  DBI::dbExecute(
    test_con,
    "UPDATE audit.table_registry
     SET history_started_at = CASE
           WHEN capture_mode LIKE 'excluded_%' THEN NULL
           ELSE $1::timestamp with time zone
         END,
         updated_at = clock_timestamp()",
    params = list(test_history_started_at)
  )

  required_history_targets <- DBI::dbGetQuery(
    test_con,
    "WITH required_targets (schema_name, table_name) AS (
       VALUES
         ('continuous', 'grades'),
         ('continuous', 'approvals'),
         ('continuous', 'qualifiers'),
         ('public', 'grade_types'),
         ('public', 'approval_types'),
         ('public', 'qualifier_types'),
         ('continuous', 'timeseries'),
         ('continuous', 'aggregation_types'),
         ('continuous', 'measurements_continuous'),
         ('continuous', 'corrections'),
         ('continuous', 'correction_types'),
         ('continuous', 'timeseries_compounds'),
         ('continuous', 'timeseries_compound_members')
     )
     SELECT required.schema_name, required.table_name
     FROM required_targets required
     LEFT JOIN audit.table_registry registry
       USING (schema_name, table_name)
     WHERE registry.schema_name IS NULL
     ORDER BY required.schema_name, required.table_name"
  )
  if (nrow(required_history_targets) > 0L) {
    missing_targets <- paste(
      paste0(
        required_history_targets$schema_name,
        ".",
        required_history_targets$table_name
      ),
      collapse = ", "
    )
    stop(
      "Cannot initialize test audit history because required registry entries are missing: ",
      missing_targets,
      "."
    )
  }

  DBI::dbExecute(
    test_con,
    "WITH boundary_values AS (
       SELECT
         'continuous_qc'::TEXT AS history_name,
         max(history_started_at) AS history_started_at
       FROM audit.table_registry
       WHERE (schema_name, table_name) IN (
         ('continuous', 'grades'),
         ('continuous', 'approvals'),
         ('continuous', 'qualifiers'),
         ('public', 'grade_types'),
         ('public', 'approval_types'),
         ('public', 'qualifier_types')
       )
       UNION ALL
       SELECT
         'continuous_daily_dependencies',
         max(history_started_at)
       FROM audit.table_registry
       WHERE (schema_name, table_name) IN (
         ('continuous', 'timeseries'),
         ('continuous', 'aggregation_types'),
         ('continuous', 'measurements_continuous'),
         ('continuous', 'corrections'),
         ('continuous', 'correction_types'),
         ('continuous', 'timeseries_compounds'),
         ('continuous', 'timeseries_compound_members'),
         ('continuous', 'grades'),
         ('public', 'grade_types')
       )
     )
     INSERT INTO audit.history_boundaries (
       history_name,
       history_started_at
     )
     SELECT history_name, history_started_at
     FROM boundary_values
     WHERE history_started_at IS NOT NULL
     ON CONFLICT (history_name) DO UPDATE
     SET history_started_at = EXCLUDED.history_started_at"
  )

  # Do a final dump of the test database schema and data
  # Create the pg_dump command for schema/data
  outpath <- file.path(paste0(outpath, "/test_db.sql"))
  outpath <- normalizePath(outpath, mustWork = FALSE)

  if (replace && file.exists(outpath)) {
    file.remove(outpath)
  }

  dump_args <- c(
    "--no-owner", # do not include commands to set ownership of objects to the original owner
    "--no-acl", # do not include commands to set access privileges (grant/revoke)
    "--exclude-extension=pg_stat_statements", # Leaves postgis extensions in
    "-U",
    username,
    "-h",
    host,
    "-p",
    port,
    "-f",
    outpath,
    "-d",
    "testdb"
  )

  message("\nCreating final schema and data dump...")
  # Run pg_dump to create the schema dump
  dump_out <- system2(
    command = pg_dump,
    args = dump_args,
    stdout = TRUE,
    stderr = TRUE
  )

  # Check if pg_dump was successful
  exit_status <- attr(dump_out, "status")
  if (is.null(exit_status)) {
    exit_status <- 0
  }
  if (exit_status != 0) {
    stop(
      "pg_dump failed (exit ",
      exit_status,
      ")\n",
      paste(dump_out, collapse = "\n")
    )
  }

  # sanity check that the file exists & is non empty
  if (!file.exists(outpath) || file.info(outpath)$size == 0) {
    stop("schema dump did not produce a valid file at ", outpath)
  }

  dump_patch_number <- aquacache_db_patch_number(test_con)
  aquacache_prepend_lines_to_file(
    outpath,
    c(
      aquacache_seed_dump_metadata_lines(
        source_database = name,
        patch_number = dump_patch_number
      ),
      "-- ensure public_reader exists for restores that do not use restore_seed_db()",
      aquacache_public_reader_role_sql()
    )
  )

  # append statement to set search_path on restore
  alter_stmt <- sprintf(
    "-- ensure search_path is set when restoring the database
DO $$
BEGIN
  EXECUTE format('ALTER DATABASE %%I SET search_path TO %s;', current_database());
END$$;",
    db_search_path
  )
  cat(alter_stmt, file = outpath, append = TRUE)

  # gz the output file
  schema_outfile <- paste0(outpath, ".gz")
  if (replace && file.exists(schema_outfile)) {
    warning(
      "The gzipped output file already exists at ",
      schema_outfile,
      ". It will be overwritten."
    )
    file.remove(schema_outfile) # Remove the .gz file if it exists and replace is TRUE
  }

  R.utils::gzip(outpath, destname = schema_outfile, remove = TRUE)

  message("Test database .sql dump created successfully at ", schema_outfile)

  # Return paths of the output file
  return(schema_outfile)
}
