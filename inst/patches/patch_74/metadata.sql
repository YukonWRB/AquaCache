-- A visit can cover a station and several sub-locations. Deployment and
-- recovery visits must belong to the same station as the deployment.
ALTER TABLE field.field_visits ADD UNIQUE (field_visit_id, location_id);

ALTER TABLE public.locations_metadata_instruments
  ADD FOREIGN KEY (location_id, sub_location_id)
    REFERENCES public.sub_locations (location_id, sub_location_id)
    ON UPDATE CASCADE ON DELETE CASCADE,
  ADD COLUMN deployment_visit_id integer,
  ADD COLUMN recovery_visit_id integer,
  ADD COLUMN firmware_version text,
  ADD COLUMN logger_program_revision text,
  ADD FOREIGN KEY (deployment_visit_id, location_id)
    REFERENCES field.field_visits (field_visit_id, location_id)
    ON DELETE SET NULL (deployment_visit_id),
  ADD FOREIGN KEY (recovery_visit_id, location_id)
    REFERENCES field.field_visits (field_visit_id, location_id)
    ON DELETE SET NULL (recovery_visit_id),
  ADD CONSTRAINT instrument_record_interval_nonnegative
    CHECK (record_interval_seconds >= 0),
  ADD CONSTRAINT instrument_record_duration_nonnegative
    CHECK (record_duration_seconds >= 0);

COMMENT ON COLUMN public.locations_metadata_instruments.firmware_version IS
  'Firmware in effect during this deployment. Inventory firmware describes the asset.';
COMMENT ON COLUMN public.locations_metadata_instruments.logger_program_revision IS
  'Logger program name or revision in effect during this deployment.';
COMMENT ON COLUMN public.locations_metadata_instruments.record_interval_seconds IS
  'Default interval between records for this deployment.';
COMMENT ON COLUMN public.locations_metadata_instruments.record_duration_seconds IS
  'Default sampling or integration duration for each record. Zero denotes an instantaneous record.';
COMMENT ON COLUMN public.locations_metadata_instruments.record_unit_id IS
  'Deployment-wide default when the same unit applies. Use signal units for mixed deployments.';
COMMENT ON COLUMN public.locations_metadata_instruments.record_aggregation_type_id IS
  'Deployment-wide default aggregation when the same aggregation applies.';

ALTER TABLE instruments.instrument_maintenance
  ADD COLUMN field_visit_id integer
    REFERENCES field.field_visits (field_visit_id) ON DELETE SET NULL,
  ADD COLUMN firmware_version text,
  ADD COLUMN logger_program_revision text;

COMMENT ON COLUMN instruments.instrument_maintenance.firmware_version IS
  'Firmware put into service by this maintenance event, when it changed.';
COMMENT ON COLUMN instruments.instrument_maintenance.logger_program_revision IS
  'Logger program put into service by this maintenance event, when it changed.';

CREATE INDEX ON public.locations_metadata_instruments (deployment_visit_id)
  WHERE deployment_visit_id IS NOT NULL;
CREATE INDEX ON public.locations_metadata_instruments (recovery_visit_id)
  WHERE recovery_visit_id IS NOT NULL;
CREATE INDEX ON instruments.instrument_maintenance (field_visit_id)
  WHERE field_visit_id IS NOT NULL;

CREATE FUNCTION public.check_instrument_deployment_z()
RETURNS trigger LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog AS $$
DECLARE
  depth_id integer;
  deployment_id integer;
BEGIN
  IF TG_TABLE_NAME = 'locations_z' THEN
    depth_id := NEW.z_id;
  ELSE
    deployment_id := NEW.metadata_id;
  END IF;
  IF EXISTS (
    SELECT 1
    FROM public.locations_metadata_instruments d
    JOIN public.locations_z z USING (z_id)
    WHERE (z.z_id = depth_id OR d.metadata_id = deployment_id)
      AND (z.location_id <> d.location_id OR
           (z.sub_location_id IS NOT NULL AND z.sub_location_id IS DISTINCT FROM d.sub_location_id))
  ) THEN
    RAISE EXCEPTION 'Deployment elevation/depth must belong to its location and, when specified, its sub-location.'
      USING ERRCODE = '23514';
  END IF;
  RETURN NULL;
END;
$$;

CREATE CONSTRAINT TRIGGER check_instrument_deployment_z
AFTER INSERT OR UPDATE OF z_id, location_id, sub_location_id
ON public.locations_metadata_instruments DEFERRABLE INITIALLY DEFERRED
FOR EACH ROW EXECUTE FUNCTION public.check_instrument_deployment_z();

CREATE CONSTRAINT TRIGGER check_instrument_deployment_z
AFTER UPDATE OF location_id, sub_location_id
ON public.locations_z DEFERRABLE INITIALLY DEFERRED
FOR EACH ROW EXECUTE FUNCTION public.check_instrument_deployment_z();

-- Validate the two acquisition paths together. They can coexist on a
-- deployment, but one series has at most one source at any instant.
CREATE FUNCTION public.assert_instrument_series_sources(series_ids integer[])
RETURNS void LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog AS $$
DECLARE
  series integer;
BEGIN
  FOR series IN SELECT DISTINCT id FROM unnest(series_ids) id WHERE id IS NOT NULL ORDER BY id
  LOOP
    -- Serialize edits that claim or move the same series, including inserts
    -- on different junction tables. This lock is compatible with FK checks.
    PERFORM 1 FROM continuous.timeseries WHERE timeseries_id = series FOR NO KEY UPDATE;
    IF NOT FOUND THEN
      CONTINUE;
    END IF;

    IF EXISTS (
      WITH sources AS (
        SELECT d.location_id, d.sub_location_id, d.z_id, NULL::integer AS parameter_id,
               d.start_datetime, d.end_datetime
        FROM public.locations_metadata_instrument_timeseries l
        JOIN public.locations_metadata_instruments d USING (metadata_id)
        WHERE l.timeseries_id = series
        UNION ALL
        SELECT d.location_id, d.sub_location_id, d.z_id, s.parameter_id,
               c.start_datetime, c.end_datetime
        FROM public.locations_metadata_instrument_connection_signals s
        JOIN public.locations_metadata_instrument_connections c USING (connection_id)
        JOIN public.locations_metadata_instruments d ON d.metadata_id = c.instrument_metadata_id
        WHERE s.timeseries_id = series
      ), ordered AS (
        SELECT *,
               max(COALESCE(end_datetime, 'infinity'::timestamptz)) OVER (
                 ORDER BY start_datetime ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING
               ) AS previous_end
        FROM sources
      )
      SELECT 1 FROM ordered o CROSS JOIN continuous.timeseries t
      WHERE t.timeseries_id = series
        AND (o.location_id <> t.location_id OR o.sub_location_id IS DISTINCT FROM t.sub_location_id
             OR (o.z_id IS NOT NULL AND o.z_id IS DISTINCT FROM t.z_id)
             OR (o.parameter_id IS NOT NULL AND o.parameter_id <> t.parameter_id)
             OR o.start_datetime < o.previous_end)
    ) THEN
      RAISE EXCEPTION 'Timeseries % has a mismatched deployment location, depth or parameter, or overlapping acquisition sources.', series
        USING ERRCODE = '23514';
    END IF;
  END LOOP;
END;
$$;

REVOKE EXECUTE ON FUNCTION public.assert_instrument_series_sources(integer[]) FROM PUBLIC;

CREATE FUNCTION public.check_instrument_series_sources()
RETURNS trigger LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog AS $$
DECLARE
  series_ids integer[];
BEGIN
  CASE TG_TABLE_NAME
    WHEN 'locations_metadata_instruments' THEN
      SELECT ARRAY(
        SELECT timeseries_id FROM public.locations_metadata_instrument_timeseries
        WHERE metadata_id = NEW.metadata_id
        UNION
        SELECT s.timeseries_id FROM public.locations_metadata_instrument_connection_signals s
        JOIN public.locations_metadata_instrument_connections c USING (connection_id)
        WHERE c.instrument_metadata_id = NEW.metadata_id
      ) INTO series_ids;
    WHEN 'locations_metadata_instrument_connections' THEN
      SELECT array_agg(timeseries_id) INTO series_ids
      FROM public.locations_metadata_instrument_connection_signals
      WHERE connection_id = NEW.connection_id;
    ELSE
      series_ids := ARRAY[NEW.timeseries_id];
  END CASE;
  PERFORM public.assert_instrument_series_sources(series_ids);

  IF TG_TABLE_NAME = 'timeseries' THEN
    IF EXISTS (
      SELECT 1 FROM continuous.transmission_timeseries_mappings m
      JOIN public.locations_metadata_transmission_routes r USING (transmission_route_id)
      JOIN public.locations_metadata_transmission_setups s USING (transmission_setup_id)
      JOIN continuous.timeseries t USING (timeseries_id)
      WHERE t.timeseries_id = NEW.timeseries_id
        AND (t.timeseries_type <> 'basic' OR t.location_id <> s.location_id)
    ) THEN
      RAISE EXCEPTION 'Timeseries % must remain a basic series at its telemetry location.', NEW.timeseries_id
        USING ERRCODE = '23514';
    END IF;
  END IF;
  RETURN NULL;
END;
$$;

DROP TRIGGER check_locations_metadata_instrument_timeseries_overlap
  ON public.locations_metadata_instrument_timeseries;
DROP TRIGGER check_locations_metadata_instrument_timeseries_period_overlap
  ON public.locations_metadata_instruments;
DROP TRIGGER check_timeseries_dependents ON continuous.timeseries;

CREATE CONSTRAINT TRIGGER check_instrument_series_sources
AFTER INSERT OR UPDATE OF metadata_id, timeseries_id
ON public.locations_metadata_instrument_timeseries DEFERRABLE INITIALLY DEFERRED
FOR EACH ROW EXECUTE FUNCTION public.check_instrument_series_sources();

CREATE CONSTRAINT TRIGGER check_instrument_series_sources
AFTER INSERT OR UPDATE OF connection_id, timeseries_id, parameter_id
ON public.locations_metadata_instrument_connection_signals DEFERRABLE INITIALLY DEFERRED
FOR EACH ROW EXECUTE FUNCTION public.check_instrument_series_sources();

CREATE CONSTRAINT TRIGGER check_instrument_series_sources
AFTER UPDATE OF instrument_metadata_id, start_datetime, end_datetime
ON public.locations_metadata_instrument_connections DEFERRABLE INITIALLY DEFERRED
FOR EACH ROW EXECUTE FUNCTION public.check_instrument_series_sources();

CREATE CONSTRAINT TRIGGER check_instrument_series_sources
AFTER UPDATE OF location_id, sub_location_id, z_id, start_datetime, end_datetime
ON public.locations_metadata_instruments DEFERRABLE INITIALLY DEFERRED
FOR EACH ROW EXECUTE FUNCTION public.check_instrument_series_sources();

CREATE CONSTRAINT TRIGGER check_timeseries_dependents
AFTER UPDATE OF location_id, sub_location_id, z_id, parameter_id, timeseries_type
ON continuous.timeseries DEFERRABLE INITIALLY DEFERRED
FOR EACH ROW EXECUTE FUNCTION public.check_instrument_series_sources();

-- Check existing links before enabling the new invariants for future writes.
DO $$
BEGIN
  IF EXISTS (
    SELECT 1 FROM public.locations_metadata_instruments d
    JOIN public.locations_z z USING (z_id)
    WHERE z.location_id <> d.location_id OR
          (z.sub_location_id IS NOT NULL AND z.sub_location_id IS DISTINCT FROM d.sub_location_id)
  ) THEN
    RAISE EXCEPTION 'Existing instrument deployments have mismatched elevation/depth metadata.';
  END IF;
  PERFORM public.assert_instrument_series_sources(ARRAY(
    SELECT timeseries_id FROM public.locations_metadata_instrument_timeseries
    UNION
    SELECT timeseries_id FROM public.locations_metadata_instrument_connection_signals
  ));
END;
$$;

-- A component may be replaced without changing the provider platform setup.
DROP TRIGGER check_transmission_component_bounds
  ON public.locations_metadata_transmission_components;

ALTER TABLE public.locations_metadata_transmission_components
  ADD COLUMN start_datetime timestamptz,
  ADD COLUMN end_datetime timestamptz,
  ADD CHECK (end_datetime > start_datetime);

UPDATE public.locations_metadata_transmission_components c
SET start_datetime = s.start_datetime, end_datetime = s.end_datetime
FROM public.locations_metadata_transmission_setups s
WHERE c.transmission_setup_id = s.transmission_setup_id;

DROP INDEX public.locations_metadata_transmission_components_setup_component_role_key;
DROP INDEX public.locations_metadata_transmission_components_setup_primary_role_key;

ALTER TABLE public.locations_metadata_transmission_components
  ALTER COLUMN start_datetime SET NOT NULL,
  ADD CONSTRAINT telemetry_component_period_exclusion EXCLUDE USING gist (
    transmission_setup_id WITH =, component_metadata_id WITH =,
    transmission_component_role_id WITH =, tstzrange(start_datetime, end_datetime, '[)') WITH &&
  ) DEFERRABLE,
  ADD CONSTRAINT telemetry_primary_component_period_exclusion EXCLUDE USING gist (
    transmission_setup_id WITH =, transmission_component_role_id WITH =,
    tstzrange(start_datetime, end_datetime, '[)') WITH &&
  ) WHERE (is_primary) DEFERRABLE;

CREATE FUNCTION public.set_transmission_component_start()
RETURNS trigger LANGUAGE plpgsql SET search_path = pg_catalog AS $$
BEGIN
  IF NEW.start_datetime IS NULL THEN
    SELECT start_datetime INTO NEW.start_datetime
    FROM public.locations_metadata_transmission_setups
    WHERE transmission_setup_id = NEW.transmission_setup_id;
  END IF;
  RETURN NEW;
END;
$$;

CREATE TRIGGER set_transmission_component_start
BEFORE INSERT ON public.locations_metadata_transmission_components
FOR EACH ROW EXECUTE FUNCTION public.set_transmission_component_start();

CREATE FUNCTION public.assert_transmission_components(setup_id integer, deployment_id integer)
RETURNS void LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog AS $$
BEGIN
  IF EXISTS (
    SELECT 1
    FROM public.locations_metadata_transmission_components c
    JOIN public.locations_metadata_transmission_setups s USING (transmission_setup_id)
    JOIN public.locations_metadata_instruments d ON d.metadata_id = c.component_metadata_id
    LEFT JOIN instruments.instruments i USING (instrument_id)
    WHERE (c.transmission_setup_id = setup_id OR c.component_metadata_id = deployment_id)
      AND (s.location_id <> d.location_id OR
           NOT COALESCE(i.can_be_telemetry_component OR i.can_be_logger, FALSE) OR
           c.start_datetime < greatest(s.start_datetime, d.start_datetime) OR
           COALESCE(c.end_datetime, s.end_datetime, 'infinity'::timestamptz) >
             least(COALESCE(s.end_datetime, 'infinity'::timestamptz),
                   COALESCE(d.end_datetime, 'infinity'::timestamptz)) OR
           c.start_datetime >= COALESCE(c.end_datetime, s.end_datetime, 'infinity'::timestamptz))
  ) THEN
    RAISE EXCEPTION 'A telemetry component must be eligible and its assignment must fall within the setup and deployment at the same site.'
      USING ERRCODE = '23514';
  END IF;
END;
$$;

REVOKE EXECUTE ON FUNCTION public.assert_transmission_components(integer, integer) FROM PUBLIC;

CREATE OR REPLACE FUNCTION public.check_transmission_component_bounds()
RETURNS trigger LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog AS $$
BEGIN
  PERFORM public.assert_transmission_components(NEW.transmission_setup_id, NULL);
  RETURN NULL;
END;
$$;

CREATE CONSTRAINT TRIGGER check_transmission_component_bounds
AFTER INSERT OR UPDATE ON public.locations_metadata_transmission_components
DEFERRABLE INITIALLY DEFERRED FOR EACH ROW
EXECUTE FUNCTION public.check_transmission_component_bounds();

CREATE OR REPLACE FUNCTION public.check_transmission_setup_component_bounds()
RETURNS trigger LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog AS $$
BEGIN
  PERFORM public.assert_transmission_components(NEW.transmission_setup_id, NULL);
  IF EXISTS (
    SELECT 1 FROM public.locations_metadata_transmission_routes r
    JOIN public.locations_metadata_transmission_setups s USING (transmission_setup_id)
    WHERE s.transmission_setup_id = NEW.transmission_setup_id AND (
      greatest(s.start_datetime, r.start_datetime) >=
        least(COALESCE(s.end_datetime, 'infinity'::timestamptz),
              COALESCE(r.end_datetime, 'infinity'::timestamptz))
      OR EXISTS (
        SELECT 1 FROM continuous.transmission_timeseries_mappings m
        JOIN continuous.timeseries t USING (timeseries_id)
        WHERE m.transmission_route_id = r.transmission_route_id AND t.location_id <> s.location_id
      )
    )
  ) THEN
    RAISE EXCEPTION 'Transmission setup must overlap its routes and match the location of their mapped timeseries.'
      USING ERRCODE = '23514';
  END IF;
  RETURN NULL;
END;
$$;

CREATE OR REPLACE FUNCTION public.check_locations_metadata_instruments_transmission_dependents()
RETURNS trigger LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog AS $$
BEGIN
  IF EXISTS (
    SELECT 1 FROM public.locations_metadata_transmission_setups s
    JOIN public.locations_metadata_instruments d ON d.metadata_id = s.logger_metadata_id
    LEFT JOIN instruments.instruments i USING (instrument_id)
    WHERE s.logger_metadata_id = NEW.metadata_id
      AND (i.can_be_logger IS DISTINCT FROM TRUE OR s.location_id <> d.location_id OR
           s.start_datetime < d.start_datetime OR
           COALESCE(s.end_datetime, 'infinity'::timestamptz) > COALESCE(d.end_datetime, 'infinity'::timestamptz))
  ) THEN
    RAISE EXCEPTION 'A telemetry setup must fall within its logger deployment at the same site.'
      USING ERRCODE = '23514';
  END IF;
  PERFORM public.assert_transmission_components(NULL, NEW.metadata_id);
  RETURN NULL;
END;
$$;

COMMENT ON COLUMN public.locations_metadata_transmission_components.start_datetime IS
  'Component assignment start. Defaults to the start of its telemetry setup on insert.';
COMMENT ON COLUMN public.locations_metadata_transmission_components.end_datetime IS
  'Exclusive assignment end. NULL means the component remains assigned through the end of its setup.';

-- Each route version owns its complete parser and source-field mapping.
-- A missing bound inherits the setup bound, including for existing routes.
DROP INDEX public.locations_metadata_transmission_routes_setup_route_name_key;

ALTER TABLE public.locations_metadata_transmission_routes
  ADD COLUMN start_datetime timestamptz,
  ADD COLUMN end_datetime timestamptz,
  ADD CHECK (end_datetime > start_datetime),
  ADD CONSTRAINT telemetry_route_period_exclusion EXCLUDE USING gist (
    transmission_setup_id WITH =, route_name WITH =,
    tstzrange(start_datetime, end_datetime, '[)') WITH &&
  ) DEFERRABLE;

COMMENT ON COLUMN public.locations_metadata_transmission_routes.start_datetime IS
  'Version start, inclusive. NULL inherits the setup start.';
COMMENT ON COLUMN public.locations_metadata_transmission_routes.end_datetime IS
  'Version end, exclusive. NULL inherits the setup end.';
COMMENT ON TABLE continuous.transmission_timeseries_mappings IS
  'Source-field mappings for a route version. They are effective for the same period as that version.';

CREATE FUNCTION public.check_transmission_route_version()
RETURNS trigger LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog AS $$
BEGIN
  IF EXISTS (
    SELECT 1 FROM public.locations_metadata_transmission_routes r
    JOIN public.locations_metadata_transmission_setups s USING (transmission_setup_id)
    WHERE r.transmission_route_id = NEW.transmission_route_id AND (
      greatest(s.start_datetime, r.start_datetime) >=
        least(COALESCE(s.end_datetime, 'infinity'::timestamptz),
              COALESCE(r.end_datetime, 'infinity'::timestamptz))
      OR EXISTS (
        SELECT 1 FROM continuous.transmission_timeseries_mappings m
        JOIN continuous.timeseries t USING (timeseries_id)
        WHERE m.transmission_route_id = r.transmission_route_id AND t.location_id <> s.location_id
      )
    )
  ) THEN
    RAISE EXCEPTION 'Route period must overlap its setup, and its mappings must belong to the same site.'
      USING ERRCODE = '23514';
  END IF;
  RETURN NULL;
END;
$$;

CREATE CONSTRAINT TRIGGER check_transmission_route_version
AFTER INSERT OR UPDATE OF transmission_setup_id, start_datetime, end_datetime
ON public.locations_metadata_transmission_routes DEFERRABLE INITIALLY DEFERRED
FOR EACH ROW EXECUTE FUNCTION public.check_transmission_route_version();

-- Run with caller privileges, including the existing mapping edit policy.
CREATE FUNCTION public.revise_transmission_route(route_id integer, effective_at timestamptz)
RETURNS integer LANGUAGE plpgsql SET search_path = pg_catalog AS $$
DECLARE
  previous public.locations_metadata_transmission_routes%ROWTYPE;
  next_id integer;
  setup_start timestamptz;
  setup_end timestamptz;
BEGIN
  SELECT r.* INTO STRICT previous
  FROM public.locations_metadata_transmission_routes r
  WHERE r.transmission_route_id = route_id FOR UPDATE;
  SELECT s.start_datetime, s.end_datetime INTO STRICT setup_start, setup_end
  FROM public.locations_metadata_transmission_setups s
  WHERE s.transmission_setup_id = previous.transmission_setup_id;

  IF effective_at IS NULL OR effective_at <= greatest(previous.start_datetime, setup_start) OR
     effective_at >= least(COALESCE(previous.end_datetime, 'infinity'::timestamptz),
                           COALESCE(setup_end, 'infinity'::timestamptz)) THEN
    RAISE EXCEPTION 'The revision time must fall inside the selected route version.'
      USING ERRCODE = '23514';
  END IF;
  UPDATE public.locations_metadata_transmission_routes
  SET end_datetime = effective_at WHERE transmission_route_id = route_id;

  INSERT INTO public.locations_metadata_transmission_routes (
    transmission_setup_id, route_name, endpoint_identifier, message_format,
    schedule_reference_time_utc, transmit_interval_seconds, transmit_window_seconds,
    payload_size_bytes, route_config, note, start_datetime, end_datetime
  ) VALUES (
    previous.transmission_setup_id, previous.route_name, previous.endpoint_identifier, previous.message_format,
    previous.schedule_reference_time_utc, previous.transmit_interval_seconds, previous.transmit_window_seconds,
    previous.payload_size_bytes, previous.route_config, previous.note, effective_at, previous.end_datetime
  ) RETURNING transmission_route_id INTO next_id;

  INSERT INTO continuous.transmission_timeseries_mappings (
    transmission_route_id, source_field, timeseries_id, value_multiplier, value_offset,
    missing_values, mapping_config, enabled, note
  )
  SELECT next_id, source_field, timeseries_id, value_multiplier, value_offset,
         missing_values, mapping_config, enabled, note
  FROM continuous.transmission_timeseries_mappings
  WHERE transmission_route_id = route_id;
  RETURN next_id;
END;
$$;
