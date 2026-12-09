# Patch 76: strengthen AquaCache integrity and add benthic sample data.
# Source with a postgres connection named con. Use a fresh connection with
# AquaConnect(check = FALSE) when reviewing and running this file manually.
local({
  is_postgres <- DBI::dbGetQuery(
    con,
    "SELECT session_user = 'postgres' AND current_user = 'postgres' AS allowed"
  )$allowed
  if (!isTRUE(is_postgres)) {
    stop("Patch 76 requires a postgres connection.")
  }
  if (dbTransCheck(con)) {
    stop("Finish the current transaction before applying Patch 76.")
  }

  result <- DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "SET LOCAL lock_timeout = '5s'")
    last_patch <- DBI::dbGetQuery(
      con,
      "SELECT version FROM information.version_info
       WHERE item = 'Last patch number' FOR UPDATE"
    )$version
    if (length(last_patch) != 1L || !last_patch %in% c("75", "76")) {
      stop("Patch 76 requires a database at Patch 75.")
    }

    # Also install the routing metadata when reapplying Patch 76.
    forecast_adapters_sql <- system.file(
      "patches", "patch_76", "forecast_adapters.sql",
      package = "AquaCache", mustWork = TRUE
    )
    DBI::dbExecute(
      con,
      paste(readLines(forecast_adapters_sql, warn = FALSE), collapse = "\n"),
      immediate = TRUE
    )

    patch_result <- if (last_patch == "75") {
      # Use the same plan as the read-only preview, with annotation writes locked
      # out so the reviewed row relationships cannot change before the repair.
      DBI::dbExecute(
        con,
        "LOCK TABLE continuous.approvals, continuous.contributors, continuous.grades,
           continuous.owners, continuous.qualifiers IN ACCESS EXCLUSIVE MODE"
      )
      preflight_sql <- system.file(
        "patches", "patch_76", "annotation_preflight.sql",
        package = "AquaCache", mustWork = TRUE
      )
      DBI::dbExecute(
        con,
        paste(
          "CREATE TEMP TABLE patch_76_annotation_plan ON COMMIT DROP AS",
          paste(readLines(preflight_sql, warn = FALSE), collapse = "\n"),
          sep = "\n"
        ),
        immediate = TRUE
      )
      unresolved <- DBI::dbGetQuery(
        con,
        "SELECT count(*) OVER () AS total, annotation_table, timeseries_id, reason,
                first_id::text || coalesce(' and ' || second_id::text, '') AS row_ids
         FROM pg_temp.patch_76_annotation_plan
         WHERE action = 'review_overlap'
         ORDER BY annotation_table, timeseries_id, first_id, second_id
         LIMIT 8"
      )
      if (nrow(unresolved) > 0L) {
        stop(
          "Patch 76 found ", as.character(unresolved$total[[1L]]),
          " annotation overlap(s) requiring review. Run patch_76/annotation_preflight.sql ",
          "on the target database to see all conflicts. First pairs:\n",
          paste(sprintf(
            "continuous.%s, series %s, row IDs %s (%s)",
            unresolved$annotation_table, unresolved$timeseries_id,
            unresolved$row_ids, unresolved$reason
          ), collapse = "\n"),
          call. = FALSE
        )
      }

      benthic_sql <- system.file(
        "patches",
        "patch_76",
        "benthic.sql",
        package = "AquaCache",
        mustWork = TRUE
      )
      DBI::dbExecute(
        con,
        paste(readLines(benthic_sql, warn = FALSE), collapse = "\n"),
        immediate = TRUE
      )

      DBI::dbExecute(
        con,
        r"---(
        -- Preserve the application's public write paths and session-ID reads.
        REVOKE SELECT ON application.feedback FROM PUBLIC, public_reader;
        REVOKE SELECT ON application.shiny_app_usage_event FROM PUBLIC, public_reader;
        REVOKE SELECT ON application.shiny_app_usage FROM public_reader;
        ALTER DEFAULT PRIVILEGES FOR ROLE postgres IN SCHEMA application
          REVOKE SELECT ON TABLES FROM PUBLIC;

        -- Keep visit and attachment reads available to reader roles.
        DO $field_visit_grants$
        DECLARE
          reader_roles name[] := ARRAY(
            SELECT rolname FROM pg_catalog.pg_roles
            WHERE rolname IN ('public_reader', 'yg_reader_group')
          );
          reader_role name;
        BEGIN
          FOREACH reader_role IN ARRAY reader_roles LOOP
            EXECUTE format(
              'REVOKE INSERT, UPDATE, DELETE ON field.field_visits,
                 field.field_visit_images, field.field_visit_instruments FROM %I',
              reader_role
            );
          END LOOP;

          -- Check after both revocations in case one reader inherits the other.
          FOREACH reader_role IN ARRAY reader_roles LOOP
            IF EXISTS (
              SELECT FROM unnest(ARRAY[
                'field.field_visits'::regclass,
                'field.field_visit_images'::regclass,
                'field.field_visit_instruments'::regclass
              ]) AS visit_table(relid)
              WHERE has_table_privilege(reader_role, relid, 'DELETE')
                 OR has_any_column_privilege(reader_role, relid, 'INSERT, UPDATE')
            ) THEN
              RAISE EXCEPTION 'Role % still has field visit write privileges.', reader_role
                USING HINT = 'Review privileges inherited from other roles or PUBLIC.';
            END IF;
          END LOOP;
        END;
        $field_visit_grants$;

        REVOKE ALL PRIVILEGES ON discrete.sample_documents FROM public_reader;
        GRANT SELECT ON discrete.sample_documents TO public_reader;
        DO $sample_document_grants$
        BEGIN
          IF has_table_privilege(
               'public_reader', 'discrete.sample_documents',
               'INSERT, UPDATE, DELETE, TRUNCATE, REFERENCES, TRIGGER, MAINTAIN'
             ) OR has_any_column_privilege(
               'public_reader', 'discrete.sample_documents', 'INSERT, UPDATE, REFERENCES'
             ) THEN
            RAISE EXCEPTION 'Role public_reader still has non-read privileges on discrete.sample_documents.'
              USING HINT = 'Review privileges inherited from other roles or PUBLIC.';
          END IF;
        END;
        $sample_document_grants$;

        -- Some databases have this extra view for GIS or local testing.
        DO $optional_locations_view$
        DECLARE
          location_view regclass := pg_catalog.to_regclass('spatial.locations_v');
        BEGIN
          IF EXISTS (
            SELECT FROM pg_catalog.pg_class v
            JOIN pg_catalog.pg_rewrite r ON r.ev_class = v.oid AND r.rulename = '_RETURN'
            JOIN pg_catalog.pg_depend d ON d.classid = 'pg_catalog.pg_rewrite'::regclass
              AND d.objid = r.oid AND d.refclassid = 'pg_catalog.pg_class'::regclass
            WHERE v.oid = location_view AND v.relkind = 'v'
              AND d.refobjid = 'public.locations'::regclass
          ) THEN
            ALTER VIEW spatial.locations_v
              SET (security_invoker = true, security_barrier = true);
            IF pg_catalog.obj_description(location_view, 'pg_class') IS NULL THEN
              COMMENT ON VIEW spatial.locations_v IS
                'Location view evaluated using the caller''s access to public.locations.';
            END IF;
          END IF;
        END;
        $optional_locations_view$;

        ALTER TABLE application.feedback
          ADD COLUMN feedback_id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY;

        -- Block positions are local to each page. Real foreign keys also
        -- protect references when a text or image row is deleted.
        ALTER TABLE application.page_content
          DROP CONSTRAINT page_content_unique,
          ADD CONSTRAINT page_content_pkey PRIMARY KEY (page, "position")
            DEFERRABLE INITIALLY DEFERRED,
          ADD CONSTRAINT page_content_positive_position_chk CHECK ("position" >= 1),
          ADD COLUMN text_content_id text
            GENERATED ALWAYS AS (CASE WHEN content_type = 'text' THEN content_id END) STORED,
          ADD COLUMN image_content_id text
            GENERATED ALWAYS AS (CASE WHEN content_type = 'image' THEN content_id END) STORED,
          ADD CONSTRAINT page_content_text_fkey FOREIGN KEY (text_content_id)
            REFERENCES application.text(id) DEFERRABLE INITIALLY DEFERRED,
          ADD CONSTRAINT page_content_image_fkey FOREIGN KEY (image_content_id)
            REFERENCES application.images(id) DEFERRABLE INITIALLY DEFERRED;

        DROP TRIGGER trg_page_content_integrity ON application.page_content;
        DROP FUNCTION public.check_page_content_integrity();

        -- AquaLink renames image IDs with a single UPDATE. Text renames
        -- already update page blocks within the same transaction.
        CREATE FUNCTION application.rename_image_page_content()
        RETURNS trigger
        LANGUAGE plpgsql
        SET search_path TO pg_catalog
        AS $function$
        BEGIN
          IF EXISTS (
            SELECT FROM application.page_content WHERE image_content_id = OLD.id
          ) THEN
            UPDATE application.page_content
            SET content_id = NEW.id
            WHERE image_content_id = OLD.id;
          END IF;
          RETURN NULL;
        END;
        $function$;
        CREATE TRIGGER rename_image_page_content
          AFTER UPDATE OF id ON application.images
          FOR EACH ROW
          WHEN (OLD.id IS DISTINCT FROM NEW.id)
          EXECUTE FUNCTION application.rename_image_page_content();

        ALTER TABLE public.locations_networks
          DROP CONSTRAINT networks_locations_network_id_location_id_key,
          ADD CONSTRAINT locations_networks_pkey PRIMARY KEY (network_id, location_id);
        ALTER TABLE public.locations_projects
          DROP CONSTRAINT projects_locations_project_id_location_id_key,
          ADD CONSTRAINT locations_projects_pkey PRIMARY KEY (project_id, location_id);

        CREATE INDEX locations_networks_location_id_idx
          ON public.locations_networks (location_id);
        CREATE INDEX locations_projects_location_id_idx
          ON public.locations_projects (location_id);
        CREATE INDEX cross_section_points_vertical_id_idx
          ON discrete.cross_section_points (vertical_id);
        CREATE INDEX rasters_reference_id_idx ON spatial.rasters (reference_id);
        CREATE INDEX shiny_app_usage_login_to_idx
          ON application.shiny_app_usage (login_to) WHERE login_to IS NOT NULL;

        ALTER TABLE public.locations
          ADD CONSTRAINT locations_coordinate_range_chk
            CHECK (latitude BETWEEN -90 AND 90 AND longitude BETWEEN -180 AND 180);
        ALTER TABLE public.sub_locations
          ADD CONSTRAINT sub_locations_coordinate_pair_chk
            CHECK ((latitude IS NULL) = (longitude IS NULL)),
          ADD CONSTRAINT sub_locations_coordinate_range_chk
            CHECK (latitude BETWEEN -90 AND 90 AND longitude BETWEEN -180 AND 180);
        ALTER TABLE boreholes.boreholes
          ADD CONSTRAINT boreholes_coordinate_range_chk
            CHECK (latitude BETWEEN -90 AND 90 AND longitude BETWEEN -180 AND 180);
        ALTER TABLE boreholes.boreholes_no_coords
          ADD CONSTRAINT boreholes_no_coords_coordinate_pair_chk
            CHECK ((latitude IS NULL) = (longitude IS NULL)),
          ADD CONSTRAINT boreholes_no_coords_coordinate_range_chk
            CHECK (latitude BETWEEN -90 AND 90 AND longitude BETWEEN -180 AND 180);
        ALTER TABLE files.images
          ADD CONSTRAINT images_coordinate_range_chk
            CHECK (latitude BETWEEN -90 AND 90 AND longitude BETWEEN -180 AND 180),
          ADD CONSTRAINT images_azimuth_true_range_chk
            CHECK (azimuth_true >= 0 AND azimuth_true < 360),
          ADD CONSTRAINT images_elevation_finite_chk
            CHECK (abs(elevation_msl_m) < 'Infinity'::numeric
               AND abs(elevation_agl_m) < 'Infinity'::numeric);

        -- Install the check before repairing rows so new reversals are rejected.
        ALTER TABLE spatial.rasters_reference
          ADD CONSTRAINT rasters_reference_valid_period_chk
            CHECK (valid_from <= valid_to) NOT VALID;

        ALTER TABLE continuous.timeseries_data_sharing_agreements
          ADD CONSTRAINT timeseries_data_sharing_agreements_period_chk
            CHECK (start_datetime < end_datetime),
          ADD CONSTRAINT timeseries_data_sharing_agreements_no_overlap
            EXCLUDE USING gist (
              timeseries_id WITH =, tstzrange(start_datetime, end_datetime, '[)') WITH &&
            ) DEFERRABLE INITIALLY DEFERRED;
        DROP TRIGGER check_timeseries_data_sharing_agreements_overlap
          ON continuous.timeseries_data_sharing_agreements;
        DROP FUNCTION public.check_timeseries_data_sharing_agreements_overlap();

        -- The measurement primary key can find each endpoint without scanning
        -- all the measurements for a changed series.
        CREATE OR REPLACE FUNCTION continuous.refresh_basic_timeseries_datetime_bounds(
          p_timeseries_ids integer[]
        )
        RETURNS void
        LANGUAGE sql
        AS $function$
          WITH ids AS (
            SELECT DISTINCT x.timeseries_id
            FROM unnest(p_timeseries_ids) AS x(timeseries_id)
            WHERE x.timeseries_id IS NOT NULL
          ), bounds AS MATERIALIZED (
            SELECT ids.timeseries_id,
              (SELECT m.datetime FROM continuous.measurements_continuous m
               WHERE m.timeseries_id = ids.timeseries_id ORDER BY m.datetime LIMIT 1)
                AS start_datetime,
              (SELECT m.datetime FROM continuous.measurements_continuous m
               WHERE m.timeseries_id = ids.timeseries_id ORDER BY m.datetime DESC LIMIT 1)
                AS end_datetime
            FROM ids
          )
          UPDATE continuous.timeseries t
          SET start_datetime = b.start_datetime, end_datetime = b.end_datetime
          FROM bounds b
          WHERE t.timeseries_id = b.timeseries_id
            AND t.timeseries_type = 'basic'
            AND (t.start_datetime, t.end_datetime)
                IS DISTINCT FROM (b.start_datetime, b.end_datetime);
        $function$;

        -- These legacy trigger functions have no remaining trigger attachments.
        DROP FUNCTION discrete.enforce_sample_fraction();
        DROP FUNCTION public.check_locations_metadata_instrument_timeseries_overlap();
        DROP FUNCTION public.check_timeseries_dependents();
        )---",
        immediate = TRUE
      )

      # The filename's UTC timestamp is the end of a six-hour accumulation.
      # Only correct the known sign error when the source confirms that end.
      raster_repaired <- DBI::dbExecute(
        con,
        r"---(
        UPDATE spatial.rasters_reference r
        SET valid_from = r.valid_to - interval '6 hours'
        WHERE r.valid_from = r.valid_to + interval '6 hours'
          AND r.source ~ ('(^|/)' ||
            to_char(r.valid_to AT TIME ZONE 'UTC', 'YYYYMMDD"T"HH24"Z"') ||
            '_MSC_HRDPA(-Prelim)?_APCP-Accum6h_[^/]+[.]grib2$')
          AND NOT EXISTS (
            SELECT FROM spatial.rasters_reference other
            WHERE other.raster_series_id IS NOT DISTINCT FROM r.raster_series_id
              AND other.flag IS NOT DISTINCT FROM r.flag
              AND other.issued IS NOT DISTINCT FROM r.issued
              AND other.valid_from = r.valid_to - interval '6 hours'
              AND other.valid_to = r.valid_to
          )
        )---"
      )
      raster_remaining <- DBI::dbGetQuery(
        con,
        "SELECT count(*) AS remaining FROM spatial.rasters_reference WHERE valid_from > valid_to"
      )$remaining
      if (raster_remaining == 0) {
        DBI::dbExecute(
          con,
          "ALTER TABLE spatial.rasters_reference VALIDATE CONSTRAINT rasters_reference_valid_period_chk"
        )
      }

      annotation_sql <- system.file(
        "patches",
        "patch_76",
        "annotation_ranges.sql",
        package = "AquaCache",
        mustWork = TRUE
      )
      DBI::dbExecute(
        con,
        paste(readLines(annotation_sql, warn = FALSE), collapse = "\n"),
        immediate = TRUE
      )

      DBI::dbExecute(
        con,
        r"---(
        -- Recheck cross-type conflicts after repair using the series/time index.
        DO $qualifier_preflight$
        DECLARE
          special_id integer;
          other_id integer;
        BEGIN
          SELECT special.qualifier_id, other.qualifier_id
          INTO special_id, other_id
          FROM continuous.qualifiers special
          JOIN public.qualifier_types type USING (qualifier_type_id)
          JOIN LATERAL (
            SELECT other.qualifier_id
            FROM continuous.qualifiers other
            WHERE other.timeseries_id = special.timeseries_id
              AND other.qualifier_type_id <> special.qualifier_type_id
              AND other.start_datetime <= special.end_datetime
              AND other.end_datetime >= special.start_datetime
            LIMIT 1
          ) other ON true
          WHERE type.qualifier_type_code IN ('UNK', 'UNS')
          LIMIT 1;

          IF FOUND THEN
            RAISE EXCEPTION 'Existing qualifiers % and % overlap under the revised UNK/UNS rule.',
              special_id, other_id
              USING ERRCODE = '23P01',
                    HINT = 'Review the conflicting qualifiers before applying patch 76.';
          END IF;
        END;
        $qualifier_preflight$;

        ALTER TABLE continuous.qualifiers
          DROP CONSTRAINT qualifiers_no_overlap,
          ADD CONSTRAINT qualifiers_no_overlap
            EXCLUDE USING gist (
              timeseries_id WITH =,
              qualifier_type_id WITH =,
              continuous.annotation_range(start_datetime, end_datetime) WITH &&
            ) DEFERRABLE INITIALLY DEFERRED;

        -- A write marker makes transactions with older snapshots retry after
        -- a concurrent edit. Advisory locks alone cannot refresh such snapshots.
        -- Marker keys are independent of the series lifecycle.
        CREATE TABLE information.qualifier_overlap_writes (
          timeseries_id integer PRIMARY KEY
        );
        REVOKE ALL ON information.qualifier_overlap_writes FROM PUBLIC;
        ALTER TABLE information.qualifier_overlap_writes ENABLE ROW LEVEL SECURITY;
        COMMENT ON TABLE information.qualifier_overlap_writes IS
          'Internal per-series transaction markers for serializing qualifier overlap checks.';

        CREATE OR REPLACE FUNCTION continuous.lock_qualifier_overlap_check()
        RETURNS trigger
        LANGUAGE plpgsql
        SECURITY DEFINER
        SET search_path TO pg_catalog
        AS $function$
        BEGIN
          IF TG_OP = 'UPDATE' AND OLD.timeseries_id <> NEW.timeseries_id THEN
            PERFORM pg_advisory_xact_lock(
              hashtext('continuous.qualifier-special-overlap'),
              LEAST(OLD.timeseries_id, NEW.timeseries_id)
            );
            PERFORM pg_advisory_xact_lock(
              hashtext('continuous.qualifier-special-overlap'),
              GREATEST(OLD.timeseries_id, NEW.timeseries_id)
            );
          ELSE
            PERFORM pg_advisory_xact_lock(
              hashtext('continuous.qualifier-special-overlap'), NEW.timeseries_id
            );
          END IF;

          INSERT INTO information.qualifier_overlap_writes (timeseries_id)
          VALUES (NEW.timeseries_id)
          ON CONFLICT (timeseries_id) DO UPDATE SET timeseries_id = EXCLUDED.timeseries_id;
          RETURN NEW;
        END;
        $function$;

        CREATE OR REPLACE FUNCTION continuous.check_special_qualifier_overlap()
        RETURNS trigger
        LANGUAGE plpgsql
        SECURITY DEFINER
        SET search_path TO pg_catalog
        AS $function$
        DECLARE
          new_code text;
          new_range tstzrange;
        BEGIN
          -- A deferred event may describe a row since changed or removed.
          IF NOT EXISTS (
            SELECT FROM continuous.qualifiers current_row
            WHERE current_row.qualifier_id = NEW.qualifier_id
              AND current_row.timeseries_id = NEW.timeseries_id
              AND current_row.qualifier_type_id = NEW.qualifier_type_id
              AND current_row.start_datetime = NEW.start_datetime
              AND current_row.end_datetime = NEW.end_datetime
          ) THEN
            RETURN NULL;
          END IF;

          SELECT qualifier_type_code INTO new_code
          FROM public.qualifier_types
          WHERE qualifier_type_id = NEW.qualifier_type_id;
          new_range := continuous.annotation_range(NEW.start_datetime, NEW.end_datetime);

          IF EXISTS (
            SELECT FROM continuous.qualifiers other
            JOIN public.qualifier_types type USING (qualifier_type_id)
            WHERE other.timeseries_id = NEW.timeseries_id
              AND other.qualifier_type_id <> NEW.qualifier_type_id
              AND (new_code IN ('UNK', 'UNS') OR type.qualifier_type_code IN ('UNK', 'UNS'))
              AND continuous.annotation_range(other.start_datetime, other.end_datetime) && new_range
          ) THEN
            RAISE EXCEPTION USING
              ERRCODE = '23P01',
              CONSTRAINT = 'check_special_qualifier_overlap',
              MESSAGE = 'Unknown (UNK) and unspecified (UNS) qualifiers cannot overlap any other qualifier.',
              DETAIL = format(
                'timeseries_id=%s, qualifier_type_code=%s, range=%s',
                NEW.timeseries_id, new_code, new_range
              );
          END IF;
          RETURN NULL;
        END;
        $function$;
        COMMENT ON FUNCTION continuous.check_special_qualifier_overlap() IS
          'Deferred cross-type check for UNK and UNS qualifiers, including single observations.';
        )---",
        immediate = TRUE
      )

      DBI::dbExecute(
        con,
        r"---(
        DELETE FROM audit.table_registry
        WHERE (schema_name, table_name) = ('instruments', 'sensor_makes');

        CREATE OR REPLACE TRIGGER audit_instrument_makes_trigger
          AFTER INSERT OR UPDATE OR DELETE ON instruments.instrument_makes
          FOR EACH ROW EXECUTE FUNCTION audit.if_modified_func();

        INSERT INTO audit.table_registry AS registry (
          schema_name, table_name, capture_mode, rationale, history_started_at
        ) VALUES (
          'instruments', 'instrument_makes', 'generic_insert_update_delete',
          'Shared manufacturer catalogue for instruments and probes.', clock_timestamp()
        )
        ON CONFLICT (schema_name, table_name) DO UPDATE
        SET capture_mode = EXCLUDED.capture_mode,
            rationale = EXCLUDED.rationale,
            history_started_at = coalesce(registry.history_started_at, EXCLUDED.history_started_at),
            updated_at = clock_timestamp();

        LOCK TABLE instruments.sensors, instruments.instrument_sensor_events,
          instruments.instrument_sensor_event_slots IN SHARE ROW EXCLUSIVE MODE;

        -- Keep observations intact. A retired probe no longer identifies the
        -- current contents of the slot.
        CREATE OR REPLACE VIEW instruments.instrument_sensor_current
          WITH (security_invoker = true, security_barrier = true) AS
        SELECT DISTINCT ON (e.instrument_id, s.slot_number)
          e.instrument_id, s.slot_number,
          CASE WHEN p.date_retired IS NULL THEN p.sensor_id END AS sensor_id,
          CASE WHEN p.date_retired IS NULL THEN p.sensor_serial END AS sensor_serial,
          CASE WHEN p.date_retired IS NULL THEN p.sensor_type END AS sensor_type,
          s.note, e.event_id, e.observer, e.obs_datetime,
          CASE
            WHEN s.slot_state = 'installed' AND (p.sensor_id IS NULL OR p.date_retired IS NOT NULL)
              THEN 'unknown'
            ELSE s.slot_state
          END AS slot_state
        FROM instruments.instrument_sensor_events e
        JOIN instruments.instrument_sensor_event_slots s USING (event_id)
        LEFT JOIN instruments.sensors p USING (sensor_id)
        ORDER BY e.instrument_id, s.slot_number, e.obs_datetime DESC, e.event_id DESC;

        COMMENT ON VIEW instruments.instrument_sensor_current IS
          'Latest recorded state of each slot. A retired probe is no longer assigned, so a slot last recorded with that probe is shown as unknown.';

        DROP TRIGGER check_sensor_current_assignment_slot ON instruments.instrument_sensor_event_slots;
        DROP TRIGGER check_sensor_current_assignment_event ON instruments.instrument_sensor_events;
        DROP FUNCTION instruments.check_sensor_current_assignment_slot();
        DROP FUNCTION instruments.check_sensor_current_assignment_event();

        -- A single internal row serializes changes to the current projection.
        -- Deferred validation checks the final state once for a normal transaction.
        CREATE TABLE information.sensor_assignment_validation (
          singleton boolean PRIMARY KEY CHECK (singleton),
          pending boolean NOT NULL
        );
        REVOKE ALL ON information.sensor_assignment_validation FROM PUBLIC;
        ALTER TABLE information.sensor_assignment_validation ENABLE ROW LEVEL SECURITY;
        COMMENT ON TABLE information.sensor_assignment_validation IS
          'Internal transaction guard for validating current instrument probe assignments.';

        CREATE FUNCTION instruments.queue_current_sensor_assignment_check()
        RETURNS trigger
        LANGUAGE plpgsql
        SECURITY DEFINER
        SET search_path TO pg_catalog
        AS $function$
        BEGIN
          INSERT INTO information.sensor_assignment_validation (singleton, pending)
          VALUES (true, true)
          ON CONFLICT (singleton) DO UPDATE SET pending = true;
          RETURN NULL;
        END;
        $function$;

        CREATE FUNCTION instruments.validate_current_sensor_assignments()
        RETURNS trigger
        LANGUAGE plpgsql
        SECURITY DEFINER
        SET search_path TO pg_catalog
        AS $function$
        DECLARE
          duplicate_sensor_id integer;
        BEGIN
          IF NOT EXISTS (
            SELECT FROM information.sensor_assignment_validation WHERE singleton AND pending
          ) THEN
            RETURN NULL;
          END IF;

          SELECT sensor_id INTO duplicate_sensor_id
          FROM instruments.instrument_sensor_current
          WHERE slot_state = 'installed'
          GROUP BY sensor_id
          HAVING count(*) > 1
          ORDER BY sensor_id
          LIMIT 1;

          IF FOUND THEN
            RAISE EXCEPTION 'Sensor % is currently assigned to multiple instrument slots.',
              duplicate_sensor_id
              USING ERRCODE = '23505',
                    HINT = 'Record or restore a removal event for the other slot in the same transaction.';
          END IF;

          UPDATE information.sensor_assignment_validation SET pending = false WHERE singleton;
          RETURN NULL;
        END;
        $function$;

        REVOKE EXECUTE ON FUNCTION instruments.queue_current_sensor_assignment_check(),
          instruments.validate_current_sensor_assignments() FROM PUBLIC;

        CREATE CONSTRAINT TRIGGER validate_current_sensor_assignments
          AFTER INSERT OR UPDATE ON information.sensor_assignment_validation
          DEFERRABLE INITIALLY DEFERRED
          FOR EACH ROW WHEN (NEW.pending)
          EXECUTE FUNCTION instruments.validate_current_sensor_assignments();

        CREATE TRIGGER queue_current_sensor_assignment_check
          AFTER INSERT OR UPDATE OR DELETE ON instruments.instrument_sensor_event_slots
          FOR EACH STATEMENT EXECUTE FUNCTION instruments.queue_current_sensor_assignment_check();
        CREATE TRIGGER queue_current_sensor_assignment_check
          AFTER INSERT OR UPDATE OR DELETE ON instruments.instrument_sensor_events
          FOR EACH STATEMENT EXECUTE FUNCTION instruments.queue_current_sensor_assignment_check();
        CREATE TRIGGER queue_current_sensor_assignment_check
          AFTER UPDATE OF date_retired ON instruments.sensors
          FOR EACH STATEMENT EXECUTE FUNCTION instruments.queue_current_sensor_assignment_check();

        -- Validate any assignments already in the database under the revised view.
        INSERT INTO information.sensor_assignment_validation (singleton, pending) VALUES (true, true);
        SET CONSTRAINTS information.validate_current_sensor_assignments IMMEDIATE;
        SET CONSTRAINTS information.validate_current_sensor_assignments DEFERRED;
        )---",
        immediate = TRUE
      )

      # The existing single-column FKs still control parent updates and deletes.
      # The deferred composite FK checks the final site and sub-location pair.
      site_tables <- list(
        public = c(
          "locations_metadata_access",
          "locations_metadata_infrastructure",
          "locations_metadata_infrastructure_groundwater",
          "locations_metadata_infrastructure_hydromet",
          "locations_metadata_maintenance"
        ),
        continuous = "timeseries",
        discrete = c("sample_series", "samples")
      )
      for (schema in names(site_tables)) {
        for (table in site_tables[[schema]]) {
          relation <- DBI::dbQuoteIdentifier(
            con,
            DBI::Id(schema = schema, table = table)
          )
          DBI::dbExecute(
            con,
            sprintf(
              "ALTER TABLE %s ADD CONSTRAINT sub_location_belongs_to_location_fkey
               FOREIGN KEY (location_id, sub_location_id)
               REFERENCES public.sub_locations (location_id, sub_location_id)
               DEFERRABLE INITIALLY DEFERRED",
              relation
            )
          )
        }
      }

      DBI::dbExecute(
        con,
        r"---(
        COMMENT ON SCHEMA criteria IS
          'Environmental guidelines, their applicability and evaluation rules, and water use licence metadata.';
        COMMENT ON SCHEMA public IS
          'Shared AquaCache reference catalogs, monitoring locations and sub-locations, and site infrastructure metadata.';

        COMMENT ON TABLE application.feedback IS
          'Feedback submitted through the application, including the active page and captured application state.';
        COMMENT ON COLUMN application.feedback.feedback_id IS
          'Database-generated identifier for one feedback submission.';
        COMMENT ON COLUMN application.feedback.sentiment IS
          'TRUE for a thumbs-up submission and FALSE for a thumbs-down submission.';
        COMMENT ON COLUMN application.feedback.app_state IS
          'Application state captured by the feedback form at submission time.';
        COMMENT ON TABLE application.page_content IS
          'Ordered references to application text and image blocks. Position is unique within each page.';
        COMMENT ON COLUMN application.page_content."position" IS
          'One-based sort position within this page.';
        COMMENT ON COLUMN application.page_content.text_content_id IS
          'Generated text foreign key for text blocks. NULL for image blocks.';
        COMMENT ON COLUMN application.page_content.image_content_id IS
          'Generated image foreign key for image blocks. NULL for text blocks.';
        COMMENT ON FUNCTION application.rename_image_page_content() IS
          'Updates linked page blocks after an application image ID changes.';

        COMMENT ON TABLE audit.history_boundaries IS
          'Earliest supported timestamp for each registered point-in-time reconstruction stream.';
        COMMENT ON TABLE audit.table_registry IS
          'Inventory of audit capture modes and supported history start times for registered relations.';
        COMMENT ON COLUMN audit.table_registry.capture_mode IS
          'Type of audit capture for this relation, or the reason payload is excluded.';

        COMMENT ON TABLE continuous.extrema_conditions IS
          'Reference codes describing conditions associated with continuous extrema records.';
        COMMENT ON TABLE continuous.extrema_period_types IS
          'Reference codes describing the period over which a continuous extremum was determined.';
        COMMENT ON TABLE continuous.extrema_record_sources IS
          'Reference codes describing how continuous extrema were sourced.';
        COMMENT ON TABLE continuous.extrema_types IS
          'Reference codes distinguishing the kinds of extrema reported for continuous series.';
        COMMENT ON FUNCTION continuous.refresh_basic_timeseries_datetime_bounds(integer[]) IS
          'Sets basic series bounds to the first and last local raw measurement timestamps. Clears both bounds when a requested series has no local raw measurements.';
        COMMENT ON COLUMN continuous.timeseries.start_datetime IS
          'Stored start of series coverage. Basic series may be initialized with a source start before raw data arrive. The database refresh derives bounds from local raw measurements, or from member series for compounds.';
        COMMENT ON COLUMN continuous.timeseries.end_datetime IS
          'Stored end of series coverage. The database refresh derives bounds from local raw measurements for basic series and from member series for compounds.';
        COMMENT ON COLUMN continuous.timeseries.z_id IS
          'Foreign key to public.locations_z. The signed vertical offset in metres is stored in locations_z.z_meters.';
        COMMENT ON VIEW continuous.timeseries_metadata_en IS
          'English metadata for visible continuous series with related site and measurement metadata.';
        COMMENT ON VIEW continuous.timeseries_metadata_fr IS
          'French metadata for visible continuous series with related site and measurement metadata.';

        COMMENT ON TABLE criteria.guidelines_fractions IS
          'Sample fractions for which a guideline can be evaluated.';
        COMMENT ON TABLE criteria.guidelines_media_types IS
          'Sample media for which a guideline can be evaluated.';
        COMMENT ON TABLE discrete.import_location_mappings IS
          'Maps location identifiers from originating data sources to AquaCache locations and optional sub-locations.';
        COMMENT ON TABLE discrete.import_parameter_mappings IS
          'Maps source analytes to AquaCache parameter, units and associated chemistry metadata.';
        COMMENT ON TABLE discrete.import_result_flag_mappings IS
          'Maps result flags in source data to the corresponding AquaCache import flags and handling.';

        COMMENT ON TABLE instruments.sensor_models IS
          'Replaceable sensor models grouped by manufacturer.';
        COMMENT ON COLUMN files.images.img_series_id IS
          'Foreign key to files.image_series. NULL for standalone images.';
        COMMENT ON COLUMN files.images.latitude IS
          'Image latitude in decimal degrees, positive north. See position_source for provenance when recorded.';
        COMMENT ON COLUMN files.images.longitude IS
          'Image longitude in decimal degrees, positive east. See position_source for provenance when recorded.';
        COMMENT ON TABLE files.images IS
          'Standalone and series images with capture time, coordinates, file data, and optional camera metadata.';
        COMMENT ON TABLE files.image_series IS
          'Metadata for groups of images, such as photographs from a monitoring camera. Referenced by files.images.img_series_id.';

        COMMENT ON VIEW public.location_metadata_en IS
          'English metadata for visible monitoring locations, including network, project and name information.';
        COMMENT ON VIEW public.location_metadata_fr IS
          'French metadata for visible monitoring locations, including network, project and name information.';
        COMMENT ON COLUMN spatial.rasters_reference.valid_from IS
          'Start of the period represented by this raster. NULL when there is no defined time period.';
        COMMENT ON COLUMN spatial.rasters_reference.valid_to IS
          'End of the period represented by this raster. May equal valid_from for an instantaneous product.';
        COMMENT ON COLUMN spatial.rasters_reference.issued IS
          'Publication or model issue timestamp supplied by the source, when known.';
        COMMENT ON CONSTRAINT rasters_reference_valid_period_chk ON spatial.rasters_reference IS
          'Checks that the validity period runs from start to end, allowing instantaneous products.';
        )---",
        immediate = TRUE
      )

      # Store the argument metadata used by AquaLink discovery and tests.
      eccc_prognos_assignment_arguments <- function() {
        user <- function(
          name,
          label,
          help,
          type = "character",
          default = NULL,
          choices = NULL,
          advanced = FALSE
        ) {
          sourceAdapterArgument(
            name,
            "user",
            help,
            label = label,
            value_type = type,
            control = if (!is.null(choices)) {
              "select"
            } else if (type == "numeric") {
              "numeric"
            } else {
              "text"
            },
            default = default,
            choices = choices,
            advanced = advanced
          )
        }
        list(
          user(
            "model",
            "PROGNOS model",
            "Forecast model used for this series.",
            default = "HRDPS",
            choices = c("HRDPS", "RDPS", "GDPS")
          ),
          user(
            "variable",
            "Forecast variable",
            "Use the variable code published by GeoMet.",
            default = "AirTemp"
          ),
          user(
            "prognos_station_id",
            "PROGNOS station ID",
            "Numeric station identifier published in the GeoMet forecast record."
          ),
          user(
            "iata_id",
            "Airport or station code",
            "Optional alternative station identifier.",
            advanced = TRUE
          ),
          user(
            "wmo_id",
            "WMO station ID",
            "Optional alternative station identifier.",
            advanced = TRUE
          ),
          user(
            "data_provider",
            "Station data provider",
            "When using an alternate identifier, MSC selects Canadian station codes first.",
            advanced = TRUE
          ),
          user(
            "longitude",
            "Station longitude",
            "Longitude used to restrict and validate station matching.",
            type = "numeric",
            advanced = TRUE
          ),
          user(
            "latitude",
            "Station latitude",
            "Latitude used to restrict and validate station matching.",
            type = "numeric",
            advanced = TRUE
          ),
          user(
            "max_distance_km",
            "Maximum station distance (km)",
            "Maximum distance for station matching when coordinates are supplied.",
            type = "numeric",
            default = 10,
            advanced = TRUE
          ),
          user(
            "value_multiplier",
            "Value multiplier",
            "Multiplier applied before saving forecast values.",
            type = "numeric",
            default = 1,
            advanced = TRUE
          ),
          user(
            "value_offset",
            "Value offset",
            "Offset applied after the multiplier. For Kelvin to Celsius use -273.15.",
            type = "numeric",
            default = 0,
            advanced = TRUE
          )
        )
      }

      argument_updates <- list(
        downloadAquarius = list(
          login = sourceAdapterArgument(
            "login", "environment",
            "The function default reads AQUSER and AQPASS from the R environment.",
            test_input = "login"
          ),
          server = sourceAdapterArgument(
            "server", "user",
            "Optional endpoint override. The function default reads AQSERVER from the R environment.",
            label = "Aquarius server URL", value_type = "character",
            control = "text", advanced = TRUE, test_input = "server"
          )
        ),
        downloadRWIS = list(
          username = sourceAdapterArgument(
            "username", "environment", "The fetcher reads rwisUser by default.",
            test_input = "username"
          ),
          password = sourceAdapterArgument(
            "password", "environment", "The fetcher reads rwisPass by default.",
            test_input = "password"
          )
        ),
        downloadECCCPrognos = eccc_prognos_assignment_arguments()
      )
      # Update these descriptors and preserve any other stored arguments.
      capabilities <- getSourceAdapterCapabilities(
        con, source_fx = names(argument_updates), data_domain = "continuous",
        enabled_only = FALSE
      )
      for (i in seq_len(nrow(capabilities))) {
        source_fx <- capabilities$source_fx[[i]]
        arguments <- capabilities$argument_schema[[i]]$arguments
        updates <- argument_updates[[source_fx]]
        names(arguments) <- vapply(arguments, function(argument) argument$name, character(1))
        arguments[vapply(updates, function(argument) argument$name, character(1))] <- updates
        registerSourceAdapterArguments(
          con, source_fx = source_fx, data_domain = "continuous",
          arguments = unname(arguments)
        )
      }

      DBI::dbExecute(
        con,
        "UPDATE information.version_info SET version = '76' WHERE item = 'Last patch number'"
      )
      DBI::dbExecute(
        con,
        "UPDATE information.version_info SET version = $1
         WHERE item = 'AquaCache R package used for last patch'",
        params = list(as.character(utils::packageVersion("AquaCache")))
      )
      list(
        raster_repaired = raster_repaired,
        raster_remaining = raster_remaining
      )
    } else {
      NULL
    }

    # These additions can also be applied to a database that already has the
    # patch 76 benthic tables, without rerunning the base table creation.
    if (isTRUE(DBI::dbGetQuery(
      con,
      "SELECT to_regclass('discrete.benthic_analyses') IS NOT NULL AS installed"
    )$installed)) {
      for (file in c("benthic_rank_keys.sql", "benthic_reference_keys.sql",
        "benthic_review.sql", "benthic_comments.sql", "benthic_itis_reference.sql")) {
        path <- system.file("patches", "patch_76", file, package = "AquaCache", mustWork = TRUE)
        DBI::dbExecute(
          con,
          paste(readLines(path, warn = FALSE), collapse = "\n"),
          immediate = TRUE
        )
      }

      # The bundled snapshot makes the seed repeatable without network access.
      if (isTRUE(DBI::dbGetQuery(
        con, "SELECT NOT EXISTS (SELECT FROM discrete.benthic_itis_reference) AS needs_seed"
      )$needs_seed)) {
        for (table in c("benthic_itis_reference", "benthic_itis_synonyms")) {
          path <- system.file(
            "patches", "patch_76", paste0(table, ".csv.gz"),
            package = "AquaCache", mustWork = TRUE
          )
          rows <- utils::read.csv(path, na.strings = "", fileEncoding = "UTF-8")
          if (nrow(rows) == 0L) {
            stop("Patch 76 contains an empty ITIS seed for ", table, ".")
          }
          DBI::dbAppendTable(con, DBI::Id(schema = "discrete", table = table), rows, copy = TRUE)
        }
        DBI::dbExecute(
          con, "ANALYZE discrete.benthic_itis_reference, discrete.benthic_itis_synonyms"
        )
      }
    }
    patch_result
  })

  if (is.null(result)) {
    message("Patch 76 is up to date.")
  } else {
    message(
      "Patch 76 applied. Corrected ",
      result$raster_repaired,
      " HRDPA validity periods."
    )
    if (result$raster_remaining != 0) {
      message(
        "Raster validity check protects new writes. Reconcile ",
        as.character(result$raster_remaining),
        " remaining rows before validating it."
      )
    }
  }
})
