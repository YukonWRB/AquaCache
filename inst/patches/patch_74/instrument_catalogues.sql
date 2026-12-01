-- Backfill shared make IDs using the patch 73 inventory and reference data.
CREATE UNIQUE INDEX instrument_makes_name_uidx
  ON instruments.instrument_makes (lower(btrim(make)));

ALTER TABLE instruments.instrument_makes
  ADD CONSTRAINT instrument_makes_no_placeholder_chk CHECK (lower(btrim(make)) <> '[unmapped manufacturer]');

INSERT INTO instruments.instrument_makes (make, description)
SELECT make, description FROM instruments.sensor_makes
WHERE lower(btrim(make)) <> 'blank'
ON CONFLICT (lower(btrim(make))) DO NOTHING;

CREATE TEMP TABLE patch_74_sensor_make_ids ON COMMIT DROP AS
SELECT old.make_id AS sensor_make_id, shared.make_id
FROM instruments.sensor_makes old
JOIN instruments.instrument_makes shared
  ON lower(btrim(shared.make)) = lower(btrim(old.make))
WHERE lower(btrim(old.make)) <> 'blank';

-- Preserve old slot events before removing the placeholder inventory record.
ALTER TABLE instruments.instrument_sensor_event_slots
  ADD COLUMN slot_state text,
  DROP CONSTRAINT instrument_sensor_event_slots_value_chk;

UPDATE instruments.instrument_sensor_event_slots
SET slot_state = 'empty', sensor_id = NULL
WHERE sensor_id IN (
  SELECT sensor_id FROM instruments.sensors WHERE lower(btrim(sensor_serial)) = 'blank'
);

UPDATE instruments.instrument_sensor_event_slots
SET slot_state = CASE WHEN sensor_id IS NULL THEN 'unknown' ELSE 'installed' END
WHERE slot_state IS NULL;

DELETE FROM instruments.sensors WHERE lower(btrim(sensor_serial)) = 'blank';
DELETE FROM instruments.sensor_models WHERE lower(btrim(model)) = 'blank';
DELETE FROM instruments.sensor_types WHERE lower(btrim(sensor_type)) = 'blank';

ALTER TABLE instruments.instrument_models ADD COLUMN make_id integer;
ALTER TABLE instruments.sensor_models ADD COLUMN make_id integer;

-- Stop if a database has conflated distinct products under one model ID.
-- Splitting that model requires deciding which assets belong to each product.
DO $$
DECLARE
  conflicts text;
BEGIN
  SELECT string_agg(model_label, ', ' ORDER BY model_label) INTO conflicts
  FROM (
    SELECT format('instrument %s (#%s)', m.model, m.model_id) AS model_label
    FROM instruments.instrument_models m
    JOIN instruments.instruments i ON i.instrument_model_id = m.model_id
    GROUP BY m.model_id HAVING count(DISTINCT i.instrument_make_id) > 1
    UNION ALL
    SELECT format('sensor %s (#%s)', m.model, m.model_id)
    FROM instruments.sensor_models m
    JOIN instruments.sensors s ON s.sensor_model = m.model_id
    JOIN pg_temp.patch_74_sensor_make_ids k ON k.sensor_make_id = s.sensor_make
    GROUP BY m.model_id HAVING count(DISTINCT k.make_id) > 1
  ) models;
  IF conflicts IS NOT NULL THEN
    RAISE EXCEPTION 'Split models with conflicting manufacturers before applying patch 74: %', conflicts;
  END IF;
END;
$$;

UPDATE instruments.instrument_models m
SET make_id = used.make_id
FROM (
  SELECT instrument_model_id, min(instrument_make_id) AS make_id
  FROM instruments.instruments GROUP BY instrument_model_id
) used
WHERE m.model_id = used.instrument_model_id;

UPDATE instruments.sensor_models m
SET make_id = used.make_id
FROM (
  SELECT s.sensor_model, min(k.make_id) AS make_id
  FROM instruments.sensors s JOIN pg_temp.patch_74_sensor_make_ids k ON k.sensor_make_id = s.sensor_make
  GROUP BY s.sensor_model
) used
WHERE m.model_id = used.sensor_model;

-- Reference-only clones have the same catalogues but no inventory to join.
-- These name pairs were observed in dev. OTT also documents the PLS-C as
-- its pressure, conductivity and temperature probe.
WITH known(model, make) AS (VALUES
  ('Axiom H1-R-G6-TLM', 'FTS'),
  ('EXO', 'YSI'),
  ('EXO2', 'YSI'),
  ('Level TROLL 400 (11m)', 'In-Situ'),
  ('Level TROLL 400 (60m)', 'In-Situ'),
  ('Levelogger 5', 'Solinst'),
  ('LTC F100/M30', 'Solinst'),
  ('LTC F30/M10', 'Solinst'),
  ('LTC M20', 'Solinst'),
  ('LTC M30', 'Solinst'),
  ('M30/C80', 'Solinst'),
  ('PLS-C', 'OTT'),
  ('ProDSS', 'YSI'),
  ('QiQuac M5.0', 'Fathom Scientific'),
  ('Tidbit v2', 'HOBO/Onset'),
  ('U24-001', 'HOBO/Onset')
)
UPDATE instruments.instrument_models m
SET make_id = k.make_id
FROM known JOIN instruments.instrument_makes k ON lower(btrim(k.make)) = lower(known.make)
WHERE m.make_id IS NULL AND lower(btrim(m.model)) = lower(known.model);

WITH known(model, make) AS (VALUES
  ('EXO', 'YSI'), ('PLS-C', 'OTT'), ('ProDSS', 'YSI'), ('T-HRECS', 'Fathom Scientific')
)
UPDATE instruments.sensor_models m
SET make_id = k.make_id
FROM known JOIN instruments.instrument_makes k ON lower(btrim(k.make)) = lower(known.make)
WHERE m.make_id IS NULL AND lower(btrim(m.model)) = lower(known.model);

DO $$
DECLARE
  missing_makes text;
BEGIN
  SELECT string_agg(model_label, ', ' ORDER BY model_label) INTO missing_makes
  FROM (
    SELECT format('instrument %s (#%s)', model, model_id) AS model_label
    FROM instruments.instrument_models WHERE make_id IS NULL
    UNION ALL
    SELECT format('sensor %s (#%s)', model, model_id)
    FROM instruments.sensor_models WHERE make_id IS NULL
  ) models;
  IF missing_makes IS NOT NULL THEN
    RAISE EXCEPTION 'Confirm manufacturers for these models before applying patch 74: %', missing_makes;
  END IF;
END;
$$;

ALTER TABLE instruments.instrument_models
  ALTER COLUMN make_id SET NOT NULL,
  ADD FOREIGN KEY (make_id) REFERENCES instruments.instrument_makes(make_id)
    ON UPDATE CASCADE ON DELETE RESTRICT,
  ADD UNIQUE (model_id, make_id);

ALTER TABLE instruments.sensor_models
  ALTER COLUMN make_id SET NOT NULL,
  DROP CONSTRAINT sensor_models_model_key,
  ADD FOREIGN KEY (make_id) REFERENCES instruments.instrument_makes(make_id)
    ON UPDATE CASCADE ON DELETE RESTRICT,
  ADD UNIQUE (model_id, make_id);

DROP INDEX instruments.sensor_models_model_normalized_uidx;
CREATE UNIQUE INDEX instrument_models_make_name_uidx
  ON instruments.instrument_models (make_id, lower(btrim(model)));
CREATE UNIQUE INDEX sensor_models_make_name_uidx
  ON instruments.sensor_models (make_id, lower(btrim(model)));

COMMENT ON COLUMN instruments.instrument_models.make_id IS
  'Manufacturer of this instrument model.';
COMMENT ON COLUMN instruments.sensor_models.make_id IS
  'Manufacturer of this sensor model.';

ALTER TABLE instruments.instruments
  ADD CONSTRAINT instruments_model_manufacturer_fkey FOREIGN KEY (instrument_model_id, instrument_make_id)
    REFERENCES instruments.instrument_models(model_id, make_id) DEFERRABLE;

ALTER TABLE instruments.sensors ADD COLUMN make_id integer;
UPDATE instruments.sensors s SET make_id = k.make_id
FROM pg_temp.patch_74_sensor_make_ids k WHERE k.sensor_make_id = s.sensor_make;

ALTER TABLE instruments.sensors
  DROP COLUMN sensor_make,
  ALTER COLUMN make_id SET NOT NULL,
  ADD CONSTRAINT sensors_serial_not_blank_chk CHECK (lower(btrim(sensor_serial)) <> 'blank'),
  ADD CONSTRAINT sensors_model_manufacturer_fkey FOREIGN KEY (sensor_model, make_id)
    REFERENCES instruments.sensor_models(model_id, make_id) DEFERRABLE;

DROP TABLE instruments.sensor_makes;

ALTER TABLE instruments.sensor_models
  ADD CONSTRAINT sensor_models_name_not_blank_chk CHECK (lower(btrim(model)) <> 'blank');
ALTER TABLE instruments.sensor_types
  ADD CONSTRAINT sensor_types_name_not_blank_chk CHECK (lower(btrim(sensor_type)) <> 'blank');

ALTER TABLE instruments.instrument_sensor_event_slots
  ALTER COLUMN slot_state SET NOT NULL,
  ADD CONSTRAINT instrument_sensor_slot_state_chk CHECK (
    (slot_state = 'installed' AND sensor_id IS NOT NULL) OR
    (slot_state IN ('empty', 'unknown') AND sensor_id IS NULL)
  );

COMMENT ON COLUMN instruments.instrument_sensor_event_slots.slot_state IS
  'Installed identifies a real sensor; empty means explicitly vacant; unknown records an unverified slot state.';

CREATE OR REPLACE VIEW instruments.instrument_sensor_current
WITH (security_invoker = true, security_barrier = true) AS
SELECT DISTINCT ON (e.instrument_id, s.slot_number)
       e.instrument_id, s.slot_number, s.sensor_id, p.sensor_serial, p.sensor_type,
       s.note, e.event_id, e.observer, e.obs_datetime, s.slot_state
FROM instruments.instrument_sensor_events e
JOIN instruments.instrument_sensor_event_slots s USING (event_id)
LEFT JOIN instruments.sensors p USING (sensor_id)
ORDER BY e.instrument_id, s.slot_number, e.obs_datetime DESC, e.event_id DESC;

CREATE OR REPLACE FUNCTION instruments.assert_sensor_current_assignment_is_unique(p_sensor_id integer)
RETURNS void LANGUAGE plpgsql SET search_path = pg_catalog AS $$
BEGIN
  IF (
    SELECT count(*) FROM instruments.instrument_sensor_current
    WHERE sensor_id = p_sensor_id AND slot_state = 'installed'
  ) > 1 THEN
    RAISE EXCEPTION 'Sensor % is currently assigned to multiple instrument slots.', p_sensor_id
      USING ERRCODE = '23505',
            HINT = 'Record a removal event for the old slot before assigning the sensor to a new slot.';
  END IF;
END;
$$;
