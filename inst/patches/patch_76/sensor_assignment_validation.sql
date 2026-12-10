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

DROP TRIGGER IF EXISTS check_sensor_current_assignment_slot ON instruments.instrument_sensor_event_slots;
DROP TRIGGER IF EXISTS check_sensor_current_assignment_event ON instruments.instrument_sensor_events;
DROP FUNCTION IF EXISTS instruments.check_sensor_current_assignment_slot();
DROP FUNCTION IF EXISTS instruments.check_sensor_current_assignment_event();

-- A single internal row serializes changes to the current projection.
-- Deferred validation checks the final state once for a normal transaction.
-- Databases that ran an earlier Patch 76 already have the guard row.
ALTER TABLE IF EXISTS information.sensor_assignment_validation SET SCHEMA instruments;

CREATE TABLE IF NOT EXISTS instruments.sensor_assignment_validation (
  singleton boolean PRIMARY KEY CHECK (singleton),
  pending boolean NOT NULL
);
REVOKE ALL ON instruments.sensor_assignment_validation FROM PUBLIC;
ALTER TABLE instruments.sensor_assignment_validation ENABLE ROW LEVEL SECURITY;
COMMENT ON TABLE instruments.sensor_assignment_validation IS
  'Internal transaction guard for validating current instrument probe assignments.';

CREATE OR REPLACE FUNCTION instruments.queue_current_sensor_assignment_check()
RETURNS trigger
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path TO pg_catalog
AS $function$
BEGIN
  INSERT INTO instruments.sensor_assignment_validation (singleton, pending)
  VALUES (true, true)
  ON CONFLICT (singleton) DO UPDATE SET pending = true;
  RETURN NULL;
END;
$function$;

CREATE OR REPLACE FUNCTION instruments.validate_current_sensor_assignments()
RETURNS trigger
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path TO pg_catalog
AS $function$
DECLARE
  duplicate_sensor_id integer;
BEGIN
  IF NOT EXISTS (
    SELECT FROM instruments.sensor_assignment_validation WHERE singleton AND pending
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

  UPDATE instruments.sensor_assignment_validation SET pending = false WHERE singleton;
  RETURN NULL;
END;
$function$;

REVOKE EXECUTE ON FUNCTION instruments.queue_current_sensor_assignment_check(),
  instruments.validate_current_sensor_assignments() FROM PUBLIC;

DROP TRIGGER IF EXISTS validate_current_sensor_assignments ON instruments.sensor_assignment_validation;
CREATE CONSTRAINT TRIGGER validate_current_sensor_assignments
  AFTER INSERT OR UPDATE ON instruments.sensor_assignment_validation
  DEFERRABLE INITIALLY DEFERRED
  FOR EACH ROW WHEN (NEW.pending)
  EXECUTE FUNCTION instruments.validate_current_sensor_assignments();

CREATE OR REPLACE TRIGGER queue_current_sensor_assignment_check
  AFTER INSERT OR UPDATE OR DELETE ON instruments.instrument_sensor_event_slots
  FOR EACH STATEMENT EXECUTE FUNCTION instruments.queue_current_sensor_assignment_check();
CREATE OR REPLACE TRIGGER queue_current_sensor_assignment_check
  AFTER INSERT OR UPDATE OR DELETE ON instruments.instrument_sensor_events
  FOR EACH STATEMENT EXECUTE FUNCTION instruments.queue_current_sensor_assignment_check();
CREATE OR REPLACE TRIGGER queue_current_sensor_assignment_check
  AFTER UPDATE OF date_retired ON instruments.sensors
  FOR EACH STATEMENT EXECUTE FUNCTION instruments.queue_current_sensor_assignment_check();

-- Validate any assignments already in the database under the revised view.
INSERT INTO instruments.sensor_assignment_validation (singleton, pending)
VALUES (true, true)
ON CONFLICT (singleton) DO UPDATE SET pending = true;
SET CONSTRAINTS instruments.validate_current_sensor_assignments IMMEDIATE;
SET CONSTRAINTS instruments.validate_current_sensor_assignments DEFERRED;
