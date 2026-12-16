-- Stage the registry in this transaction and validate/backfill once at the
-- end. Earlier 79 installations already have the statement triggers.
LOCK TABLE discrete.results IN SHARE ROW EXCLUSIVE MODE;
DROP TRIGGER IF EXISTS derive_on_definition ON discrete.derived_parameters;
DROP TRIGGER IF EXISTS derive_on_inputs ON discrete.derived_parameter_inputs;
DROP TRIGGER IF EXISTS derive_on_matrices ON discrete.derived_parameter_matrices;

ALTER TABLE discrete.derived_parameter_inputs
  ADD COLUMN omit_unusable boolean NOT NULL DEFAULT false,
  ADD CONSTRAINT required_input_must_be_usable CHECK (NOT (required AND omit_unusable));
COMMENT ON COLUMN discrete.derived_parameter_inputs.required IS
  'False permits absence. A present but unusable input suppresses the result unless omit_unusable is enabled.';
COMMENT ON COLUMN discrete.derived_parameter_inputs.omit_unusable IS
  'Omit unusable observations of an optional input before resolving duplicates. Never substitute detection limits.';
