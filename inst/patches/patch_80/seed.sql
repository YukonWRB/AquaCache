-- Resolve catalogue entries by name, never by another cluster's IDs.
-- Avoid repurposing a laboratory result on installations with direct data.
INSERT INTO public.parameters(param_name,description,liquid_unit_id,sample_fraction,plot_default_y_orientation)
SELECT 'nonylphenol, toxicity equivalents',
       'Nonylphenol plus half the sum of its mono-, di-, tri-, tetra- and pentaethoxylates.',
       liquid_unit_id,false,'normal'
FROM public.parameters WHERE param_name='nonylphenol'
AND NOT EXISTS (SELECT FROM public.parameters WHERE param_name='nonylphenol, toxicity equivalents');

DO $seed$
DECLARE
  rule record;
  output_id integer;
  basis integer;
  mixed boolean;
  sulfate_name text;
  dissolved_id integer;
  total_id integer;
  new_rules integer[] := '{}';
  upgrading boolean := (SELECT version='80' FROM information.version_info WHERE item='Last patch number');
BEGIN
  -- Historical catalogues use both Canadian and US spellings.
  SELECT param_name INTO sulfate_name FROM public.parameters
  WHERE param_name IN ('sulfate','sulphate') ORDER BY param_name DESC LIMIT 1;
  SELECT sample_fraction_id INTO STRICT dissolved_id FROM discrete.sample_fractions WHERE sample_fraction='dissolved';
  SELECT sample_fraction_id INTO STRICT total_id FROM discrete.sample_fractions WHERE sample_fraction='total';

  FOR rule IN SELECT * FROM (VALUES
    ('nonylphenol, toxicity equivalents','weighted_sum',
     ARRAY['nonylphenol','4-nonylphenol monoethoxylates','nonylphenol diethoxylate',
           '4-nonylphenol triethoxylate','4-nonylphenol tetraethoxylates','4-nonylphenol pentaethoxylates'],
     'Nonylphenol plus 0.5 times each available ethoxylate. Nonylphenol is required.'),
    ('sum of cations','ion_sum',ARRAY['calcium','magnesium','sodium','potassium'],
     'Major dissolved cations in meq/L. All four are required.'),
    ('sum of anions','ion_sum',ARRAY['alkalinity','chloride',sulfate_name,'nitrate'],
     'Total alkalinity at pH 4.5 as CaCO3 plus dissolved chloride, sulfate and nitrate as N, converted to meq/L.'),
    ('ion balance','ion_balance',ARRAY['sum of cations','sum of anions'],
     'Signed percent charge balance, 100 times (cations minus anions) divided by their sum.'),
    ('anion/cation ratio','ratio',ARRAY['sum of anions','sum of cations'],
     'Sum of anions divided by sum of cations in matching equivalent units.'),
    ('nitrogen inorganic (ammonia, nitrate, nitrite)','weighted_sum',
     ARRAY['ammonia (NH3) and ammonium (NH4+)','nitrate','nitrite'],
     'Total ammonia, nitrate and nitrite expressed as N in the same sample fraction.')
  ) AS rules(output_name,method,inputs,description)
  LOOP
    SELECT parameter_id INTO output_id FROM public.parameters WHERE param_name=rule.output_name;
    -- Earlier seeds skipped these two outputs if lab data or mappings existed.
    IF upgrading AND (rule.output_name NOT IN ('anion/cation ratio','nitrogen inorganic (ammonia, nitrate, nitrite)')
        OR EXISTS (SELECT FROM discrete.derived_parameters WHERE parameter_id=output_id)) THEN
      CONTINUE;
    END IF;
    IF output_id IS NULL OR (SELECT count(*) FROM public.parameters WHERE param_name=ANY(rule.inputs))
                              <> cardinality(rule.inputs) THEN
      RAISE WARNING 'Missing catalogue entries for %, skipping derivation.', rule.output_name;
      CONTINUE;
    END IF;
    mixed := rule.output_name <> 'nonylphenol, toxicity equivalents';
    IF NOT mixed AND (EXISTS (SELECT FROM discrete.results WHERE parameter_id=output_id)
       OR EXISTS (SELECT FROM discrete.import_parameter_mappings WHERE parameter_id=output_id)) THEN
      RAISE WARNING 'Keeping % available for existing data or mappings.', rule.output_name;
      CONTINUE;
    END IF;
    basis := CASE WHEN rule.inputs[1]='ammonia (NH3) and ammonium (NH4+)'
             THEN (SELECT reporting_basis_id FROM discrete.reporting_bases WHERE reporting_basis_code='as_n') END;
    INSERT INTO discrete.derived_parameters(parameter_id,calculation_type,expected_inputs,reporting_basis_id,description,allow_reported,same_origin)
    VALUES(output_id,rule.method,cardinality(rule.inputs),basis,rule.description,mixed,rule.method IN ('ratio','ion_balance'));
    new_rules := array_append(new_rules,output_id);
    INSERT INTO discrete.derived_parameter_inputs(parameter_id,input_parameter_id,coefficient,denominator,required,
                                                  sample_fraction_id,reporting_basis_id,endpoint_ph)
    SELECT output_id,p.parameter_id,
           -- mg/L to meq/L. Nitrate is expressed as N.
           CASE WHEN rule.method='ion_sum' THEN
             CASE names.input_name
               WHEN 'calcium' THEN 0.04990 WHEN 'magnesium' THEN 0.08226
               WHEN 'sodium' THEN 0.04350 WHEN 'potassium' THEN 0.02558
               WHEN 'alkalinity' THEN 0.01998 WHEN 'chloride' THEN 0.02821
               WHEN sulfate_name THEN 0.02082 WHEN 'nitrate' THEN 0.07139
             END
             WHEN rule.inputs[1]='nonylphenol' AND pos>1 THEN 0.5 ELSE 1 END,
           rule.method IN ('ratio','ion_balance') AND pos=2,
           rule.inputs[1]<>'nonylphenol' OR pos=1,
           CASE WHEN rule.method='ion_sum' THEN
             CASE WHEN names.input_name='alkalinity' THEN total_id ELSE dissolved_id END END,
           CASE WHEN rule.method='ion_sum' THEN
             (SELECT reporting_basis_id FROM discrete.reporting_bases
              WHERE reporting_basis_code=CASE names.input_name WHEN 'alkalinity' THEN 'as_caco3'
                                                               WHEN 'nitrate' THEN 'as_n' END) END,
           CASE WHEN names.input_name='alkalinity' THEN 4.5 END
    FROM unnest(rule.inputs) WITH ORDINALITY AS names(input_name,pos)
    JOIN public.parameters p ON p.param_name=names.input_name;
  END LOOP;
  IF cardinality(new_rules)>0 THEN
    INSERT INTO discrete.derived_parameter_matrices(parameter_id,matrix_state_id)
    SELECT id,matrix_state_id FROM unnest(new_rules) id
    CROSS JOIN public.matrix_states WHERE matrix_state_code='liquid';
  END IF;
  UPDATE discrete.derived_parameters d
  SET active=d.active OR d.parameter_id=ANY(new_rules),
      allow_reported=d.allow_reported OR p.param_name IN
        ('anion/cation ratio','nitrogen inorganic (ammonia, nitrate, nitrite)')
  FROM public.parameters p WHERE p.parameter_id=d.parameter_id
    AND (d.parameter_id=ANY(new_rules) OR p.param_name IN
         ('anion/cation ratio','nitrogen inorganic (ammonia, nitrate, nitrite)'));
END
$seed$;
