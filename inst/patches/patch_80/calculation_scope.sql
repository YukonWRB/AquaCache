-- Older installations of patch 80 generated liquid rows only.
ALTER TABLE discrete.derived_parameters ADD COLUMN duplicate_policy text NOT NULL
  DEFAULT 'skip' CHECK (duplicate_policy IN ('skip','mean','min','max'));
COMMENT ON COLUMN discrete.derived_parameters.duplicate_policy IS
  'Resolve repeated measurements separately for each input, before applying coefficients.';

CREATE TABLE discrete.derived_parameter_matrices (
  parameter_id integer REFERENCES discrete.derived_parameters ON DELETE CASCADE,
  matrix_state_id integer REFERENCES public.matrix_states ON DELETE RESTRICT,
  PRIMARY KEY (parameter_id, matrix_state_id)
);
COMMENT ON TABLE discrete.derived_parameter_matrices IS
  'Allowed matrices for each formula. All inputs and the output share one matrix per evaluation.';

DO $acl$
DECLARE a record;
BEGIN
  FOR a IN
    SELECT DISTINCT CASE WHEN x.grantee=0 THEN 'PUBLIC' ELSE x.grantee::regrole::text END AS who
    FROM pg_class c CROSS JOIN LATERAL aclexplode(c.relacl) x
    WHERE c.oid='discrete.derived_parameter_matrices'::regclass AND x.grantee <> c.relowner
  LOOP
    EXECUTE format('REVOKE ALL ON discrete.derived_parameter_matrices FROM %s',a.who);
  END LOOP;
END
$acl$;
GRANT SELECT ON discrete.derived_parameter_matrices TO PUBLIC;
GRANT INSERT, UPDATE, DELETE ON discrete.derived_parameter_matrices TO admin;
INSERT INTO audit.table_registry(schema_name,table_name,capture_mode,rationale,history_started_at,updated_at)
VALUES ('discrete','derived_parameter_matrices','generic_insert_update_delete',
        'Allowed matrices for automatic sample calculations.',now(),now());
CREATE TRIGGER audit_derived_parameter_matrices AFTER INSERT OR UPDATE OR DELETE
  ON discrete.derived_parameter_matrices FOR EACH ROW EXECUTE FUNCTION audit.if_modified_func();

INSERT INTO discrete.derived_parameter_matrices(parameter_id,matrix_state_id)
SELECT parameter_id,matrix_state_id FROM discrete.derived_parameters
CROSS JOIN public.matrix_states WHERE matrix_state_code='liquid';

DROP INDEX IF EXISTS discrete.results_derived_scope;
CREATE UNIQUE INDEX results_derived_scope ON discrete.results
  (sample_id, parameter_id, matrix_state_id, sample_fraction_id) NULLS NOT DISTINCT
  WHERE derived_from IS NOT NULL;
