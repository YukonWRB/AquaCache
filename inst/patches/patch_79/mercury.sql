-- Run inside patch 79, followed by validate_derivations.sql. As in ion_scope,
-- stage the complete rule before a single validation and historical backfill.
DO $mercury$
DECLARE
  output_id integer;
  methyl_id integer;
  mercury_id integer;
  total_id integer;
  liquid_id integer;
BEGIN
  IF EXISTS (SELECT FROM information.version_info WHERE item='EQWin mercury percentage retired') THEN
    RETURN;
  END IF;
  -- Resolve every identity before deleting anything. Ambiguous or missing
  -- catalogue entries abort the transaction rather than guessing by ID.
  SELECT parameter_id INTO STRICT output_id FROM public.parameters
    WHERE lower(param_name)='percentage of methyl mercury in total mercury'
      AND liquid_unit_id=(SELECT unit_id FROM public.units WHERE unit_name='%');
  SELECT parameter_id INTO STRICT methyl_id FROM public.parameters WHERE lower(param_name)='methylmercury(1+)';
  SELECT parameter_id INTO STRICT mercury_id FROM public.parameters WHERE lower(param_name)='mercury';
  SELECT sample_fraction_id INTO STRICT total_id FROM discrete.sample_fractions WHERE sample_fraction='total';
  SELECT matrix_state_id INTO STRICT liquid_id FROM public.matrix_states WHERE matrix_state_code='liquid';

  LOCK TABLE discrete.results, discrete.import_parameter_mappings IN SHARE ROW EXCLUSIVE MODE;
  DROP TRIGGER IF EXISTS derive_on_definition ON discrete.derived_parameters;
  DROP TRIGGER IF EXISTS derive_on_inputs ON discrete.derived_parameter_inputs;
  DROP TRIGGER IF EXISTS derive_on_matrices ON discrete.derived_parameter_matrices;
  DELETE FROM discrete.import_parameter_mappings WHERE parameter_id=output_id;
  DELETE FROM discrete.results WHERE parameter_id=output_id;

  INSERT INTO discrete.derived_parameters
    (parameter_id,calculation_type,expected_inputs,active,allow_reported,description)
  VALUES (output_id,'ratio',2,true,false,
          '100 times methylmercury divided by mercury, both expressed as Hg in the total fraction.');
  INSERT INTO discrete.derived_parameter_inputs
    (parameter_id,input_parameter_id,sample_fraction_id,denominator,required)
  VALUES (output_id,methyl_id,total_id,false,true),
         (output_id,mercury_id,total_id,true,true);
  INSERT INTO discrete.derived_parameter_matrices(parameter_id,matrix_state_id)
  VALUES (output_id,liquid_id);
  INSERT INTO information.version_info(item,version) VALUES ('EQWin mercury percentage retired','79');
END
$mercury$;
