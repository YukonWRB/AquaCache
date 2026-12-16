-- The exact spelling is unique and protected by derived_parameters.sql.
-- Reject lookalikes on both insert and rename, including tabs and newlines.
ALTER TABLE discrete.result_types ADD CONSTRAINT canonical_aquacache_type CHECK (
  result_type = 'aquacache' OR result_type !~* '^[[:space:]]*aquacache[[:space:]]*$'
);

-- A catalogue edit does not fire the results statement triggers. Keep the
-- identifiers used by the calculation engine stable while allowing edits to
-- descriptions and unrelated codes.
CREATE FUNCTION discrete.guard_calculation_code() RETURNS trigger
LANGUAGE plpgsql AS $fn$
BEGIN
  RAISE EXCEPTION 'The % code is reserved for AquaCache calculations.', TG_ARGV[0];
END
$fn$;

CREATE TRIGGER protect_calculated_type BEFORE DELETE OR UPDATE OF result_value_type_id,result_value_type
  ON discrete.result_value_types FOR EACH ROW
  WHEN (OLD.result_value_type = 'Calculated')
  EXECUTE FUNCTION discrete.guard_calculation_code('Calculated');

CREATE TRIGGER protect_derived_grades BEFORE DELETE OR UPDATE OF grade_type_code
  ON public.grade_types FOR EACH ROW WHEN (OLD.grade_type_code IN ('N','MISS'))
  EXECUTE FUNCTION discrete.guard_calculation_code('N or MISS');
CREATE TRIGGER protect_derived_approval BEFORE DELETE OR UPDATE OF approval_type_code
  ON public.approval_types FOR EACH ROW WHEN (OLD.approval_type_code = 'RR')
  EXECUTE FUNCTION discrete.guard_calculation_code('RR');

-- Unique constraints prevent another row from taking a protected code.
DO $check$
BEGIN
  IF NOT EXISTS (SELECT FROM discrete.result_value_types WHERE result_value_type='Calculated')
     OR (SELECT count(*) FROM public.grade_types WHERE grade_type_code IN ('N','MISS')) <> 2
     OR NOT EXISTS (SELECT FROM public.approval_types WHERE approval_type_code='RR') THEN
    RAISE EXCEPTION 'Patch 79 requires Calculated, grades N and MISS, and approval RR. Check the catalogue.';
  END IF;
END
$check$;
