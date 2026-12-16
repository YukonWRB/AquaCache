-- Registry membership identifies calculations. Only mixed definitions allow
-- outside results to coexist with AquaCache's protected rows.
CREATE TABLE discrete.derived_parameters (
  parameter_id integer PRIMARY KEY REFERENCES public.parameters ON DELETE RESTRICT,
  calculation_type text NOT NULL CHECK (calculation_type IN ('weighted_sum','ratio','ion_sum','ion_balance')),
  allow_reported boolean NOT NULL DEFAULT false,
  -- Require a complete set from one origin for paired ion diagnostics.
  same_origin boolean NOT NULL DEFAULT false,
  expected_inputs integer NOT NULL CHECK (expected_inputs > 0),
  reporting_basis_id integer REFERENCES discrete.reporting_bases,
  active boolean NOT NULL DEFAULT false,
  description text NOT NULL CHECK (btrim(description) <> '')
);

CREATE TABLE discrete.derived_parameter_inputs (
  parameter_id integer REFERENCES discrete.derived_parameters ON DELETE CASCADE,
  input_parameter_id integer REFERENCES public.parameters ON DELETE RESTRICT,
  -- Ion sums convert precisely scoped source chemistry from mg/L to meq/L.
  sample_fraction_id integer REFERENCES discrete.sample_fractions,
  reporting_basis_id integer REFERENCES discrete.reporting_bases,
  endpoint_ph numeric,
  coefficient numeric NOT NULL DEFAULT 1
    CHECK (coefficient NOT IN (0, 'NaN', 'Infinity', '-Infinity')),
  denominator boolean NOT NULL DEFAULT false,
  required boolean NOT NULL DEFAULT true,
  PRIMARY KEY (parameter_id, input_parameter_id),
  CHECK (parameter_id <> input_parameter_id),
  CHECK (NOT denominator OR required)
);
CREATE INDEX derived_input_lookup ON discrete.derived_parameter_inputs(input_parameter_id);
COMMENT ON COLUMN discrete.derived_parameter_inputs.required IS
  'False permits a missing input to contribute zero. A present censored or ambiguous input still suppresses the calculation.';

-- result_type_id already distinguishes origins in results_analytical_identity.
-- Keep the existing Calculated value type, including for lab calculations.
CREATE UNIQUE INDEX result_types_aquacache ON discrete.result_types(result_type)
  WHERE result_type='aquacache';
INSERT INTO discrete.result_types(result_type)
SELECT 'aquacache' WHERE NOT EXISTS (
  SELECT FROM discrete.result_types WHERE result_type='aquacache'
);
DO $check$
BEGIN
  IF EXISTS (SELECT FROM discrete.results r JOIN discrete.result_types t USING(result_type_id)
             WHERE t.result_type='aquacache') THEN
    RAISE EXCEPTION 'The aquacache result type already has reported rows. Review before applying patch 80.';
  END IF;
END
$check$;

-- Deletion would cascade to all maintained results, including nested inputs.
CREATE FUNCTION discrete.guard_aquacache_type() RETURNS trigger
LANGUAGE plpgsql AS $fn$
BEGIN
  RAISE EXCEPTION 'The aquacache result type is reserved for derived results.';
END
$fn$;
CREATE TRIGGER protect_aquacache_type BEFORE DELETE OR UPDATE OF result_type_id,result_type
  ON discrete.result_types FOR EACH ROW WHEN (OLD.result_type='aquacache')
  EXECUTE FUNCTION discrete.guard_aquacache_type();

ALTER TABLE discrete.results
  ADD COLUMN derived_from integer[],
  ADD CONSTRAINT derived_provenance CHECK (
    derived_from IS NULL OR (cardinality(derived_from) > 0 AND no_source_update)
  );
COMMENT ON COLUMN discrete.results.derived_from IS
  'Source result IDs in input parameter order, maintained exclusively by AquaCache. NULL for independently reported results.';
-- Keep administrative rules audited. Remove any database-specific default
-- writer grants before exposing the catalogue for read-only discovery.
DO $acl$
DECLARE a record;
BEGIN
  FOR a IN
    SELECT DISTINCT c.oid::regclass AS tbl,
      CASE WHEN x.grantee = 0 THEN 'PUBLIC' ELSE x.grantee::regrole::text END AS who
    FROM pg_class c CROSS JOIN LATERAL aclexplode(c.relacl) x
    WHERE c.oid IN ('discrete.derived_parameters'::regclass,
                    'discrete.derived_parameter_inputs'::regclass)
      AND x.grantee <> c.relowner
  LOOP
    EXECUTE format('REVOKE ALL ON %s FROM %s',a.tbl,a.who);
  END LOOP;
END
$acl$;
GRANT SELECT ON discrete.derived_parameters, discrete.derived_parameter_inputs TO PUBLIC;
GRANT INSERT, UPDATE, DELETE ON discrete.derived_parameters, discrete.derived_parameter_inputs TO admin;
CREATE TRIGGER audit_derived_parameters AFTER INSERT OR UPDATE OR DELETE
  ON discrete.derived_parameters FOR EACH ROW EXECUTE FUNCTION audit.if_modified_func();
CREATE TRIGGER audit_derived_parameter_inputs AFTER INSERT OR UPDATE OR DELETE
  ON discrete.derived_parameter_inputs FOR EACH ROW EXECUTE FUNCTION audit.if_modified_func();
INSERT INTO audit.table_registry(schema_name,table_name,capture_mode,rationale,history_started_at,updated_at)
SELECT 'discrete', name, 'generic_insert_update_delete',
       'Rules for automatic sample calculations.',now(),now()
FROM (VALUES ('derived_parameters'),('derived_parameter_inputs')) AS t(name);

-- Never rely on a user-settable session flag. Internal writes run as the
-- function owner from a trigger. Parent sample cascades must still succeed.
CREATE FUNCTION discrete.guard_derived_result() RETURNS trigger
LANGUAGE plpgsql SET search_path = pg_catalog, public, discrete, pg_temp AS $fn$
BEGIN
  IF pg_trigger_depth() > 1 AND (current_user = 'postgres' OR
     (TG_OP = 'DELETE' AND NOT EXISTS (SELECT FROM discrete.samples WHERE sample_id = OLD.sample_id))) THEN
    IF TG_OP = 'DELETE' THEN RETURN OLD; END IF;
    RETURN NEW;
  END IF;
  RAISE EXCEPTION 'AquaCache maintains derived results. Edit the contributing measurements instead.';
END
$fn$;
CREATE TRIGGER protected_derived_insert BEFORE INSERT ON discrete.results
  FOR EACH ROW WHEN (NEW.derived_from IS NOT NULL) EXECUTE FUNCTION discrete.guard_derived_result();
CREATE TRIGGER protected_derived_update BEFORE UPDATE ON discrete.results
  FOR EACH ROW WHEN (OLD.derived_from IS NOT NULL OR NEW.derived_from IS NOT NULL)
  EXECUTE FUNCTION discrete.guard_derived_result();
CREATE TRIGGER protected_derived_delete BEFORE DELETE ON discrete.results
  FOR EACH ROW WHEN (OLD.derived_from IS NOT NULL) EXECUTE FUNCTION discrete.guard_derived_result();

CREATE FUNCTION discrete.derive_changed_samples() RETURNS trigger
LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog, public, discrete, pg_temp AS $fn$
DECLARE
  ids integer[] := '{}';
BEGIN
  IF TG_OP <> 'DELETE' THEN
    -- Validate once per batch, including direct entry on mixed parameters.
    IF EXISTS (
      SELECT FROM new_rows n JOIN discrete.result_types t USING(result_type_id)
      WHERE (t.result_type='aquacache') <> (n.derived_from IS NOT NULL)
    ) THEN
      RAISE EXCEPTION 'The aquacache result type is reserved for derived results.';
    END IF;
    IF EXISTS (SELECT FROM new_rows n JOIN discrete.derived_parameters d USING(parameter_id)
               WHERE NOT d.allow_reported AND n.derived_from IS NULL) THEN
      RAISE EXCEPTION 'Direct entry is disabled for derived parameters.';
    END IF;
    ids := ARRAY(SELECT DISTINCT n.sample_id FROM new_rows n
                 JOIN discrete.derived_parameter_inputs i ON i.input_parameter_id = n.parameter_id
                 WHERE n.derived_from IS NULL);
  END IF;
  IF TG_OP <> 'INSERT' THEN
    ids := ARRAY(SELECT unnest(ids) UNION
                 SELECT o.sample_id FROM old_rows o
                 JOIN discrete.derived_parameter_inputs i ON i.input_parameter_id = o.parameter_id
                 WHERE o.derived_from IS NULL);
  END IF;
  IF cardinality(ids) > 0 THEN
    PERFORM discrete.refresh_derived_results(ids);
  END IF;
  RETURN NULL;
END
$fn$;
REVOKE ALL ON FUNCTION discrete.derive_changed_samples() FROM PUBLIC;
CREATE TRIGGER derive_insert AFTER INSERT ON discrete.results REFERENCING NEW TABLE AS new_rows
  FOR EACH STATEMENT EXECUTE FUNCTION discrete.derive_changed_samples();
CREATE TRIGGER derive_update AFTER UPDATE ON discrete.results REFERENCING OLD TABLE AS old_rows NEW TABLE AS new_rows
  FOR EACH STATEMENT EXECUTE FUNCTION discrete.derive_changed_samples();
CREATE TRIGGER derive_delete AFTER DELETE ON discrete.results REFERENCING OLD TABLE AS old_rows
  FOR EACH STATEMENT EXECUTE FUNCTION discrete.derive_changed_samples();

-- A mixed pair must not render a scalar guideline ambiguous or be averaged
-- together. Preserve existing chemistry filters, explicit type preferences,
-- owner, grants and ambiguity checks among rows of the same origin.
DO $guidelines$
DECLARE
  definition text;
  needle text;
BEGIN
  definition := pg_get_functiondef(
    'discrete.get_sample_val(integer,integer,integer,integer,integer,integer,text,numeric,jsonb,integer)'::regprocedure);
  needle := 'CASE WHEN count(*) = 1 THEN max(r.result) ELSE NULL::NUMERIC END';
  IF strpos(definition,needle)=0 THEN
    RAISE EXCEPTION 'Unexpected get_sample_val definition in patch 80';
  END IF;
  EXECUTE replace(definition,needle,
    'CASE WHEN count(*) FILTER (WHERE r.derived_from IS NOT NULL) = 1 THEN max(r.result) FILTER (WHERE r.derived_from IS NOT NULL)
           WHEN count(*) = 1 THEN max(r.result) ELSE NULL::numeric END');

  definition := pg_get_functiondef('criteria.guideline_get_input_value(integer,integer)'::regprocedure);
  needle := 'END AS preference_rank';
  IF cardinality(string_to_array(definition,needle)) <> 4 THEN
    RAISE EXCEPTION 'Unexpected guideline_get_input_value definition in patch 80';
  END IF;
  EXECUTE replace(definition,needle,
    'END * 2 + CASE WHEN r.derived_from IS NOT NULL THEN 0 ELSE 1 END AS preference_rank');
END
$guidelines$;
