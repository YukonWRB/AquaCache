-- Preserve the fixed-suite time series. Extended results have their own
-- parameter IDs, so an independent lab result can never replace an ion sum.
DO $ions$
DECLARE
  base record;
  output_id integer;
  label text;
  liquid integer;
  dissolved integer;
  as_n integer;
  extras integer;
BEGIN
  IF (SELECT count(*) FROM discrete.derived_parameters d JOIN public.parameters p USING(parameter_id)
      WHERE (p.param_name,d.calculation_type) IN (('sum of cations','ion_sum'),('sum of anions','ion_sum'),
             ('ion balance','ion_balance'),('anion/cation ratio','ratio')) AND d.active) <> 4 THEN
    RAISE WARNING 'Incomplete active standard ion suite. Skipping extended calculations.';
    RETURN;
  END IF;
  IF (SELECT count(*) FROM public.parameters
      WHERE param_name IN ('lithium','strontium','barium','ammonium (NH4+)','fluoride','bromide','nitrite')
        AND (sample_fraction OR param_name='bromide')) <> 7 THEN
    RAISE WARNING 'Incomplete optional ion catalogue. Skipping extended calculations.';
    RETURN;
  END IF;
  SELECT matrix_state_id INTO STRICT liquid FROM public.matrix_states WHERE matrix_state_code='liquid';
  SELECT sample_fraction_id INTO STRICT dissolved FROM discrete.sample_fractions WHERE sample_fraction='dissolved';
  SELECT reporting_basis_id INTO STRICT as_n FROM discrete.reporting_bases WHERE reporting_basis_code='as_n';

  FOR base IN
    SELECT p.parameter_id,p.param_name,p.liquid_unit_id,d.calculation_type,d.expected_inputs,
           d.duplicate_policy,d.same_origin,info.description
    FROM (VALUES
      ('sum of cations','Major cations plus eligible dissolved lithium, strontium, barium and ammonium as N.'),
      ('sum of anions','Major anions plus eligible dissolved fluoride, nitrite as N and catalogue bromide.'),
      ('ion balance','Signed percent charge balance using the extended cation and anion sums.'),
      ('anion/cation ratio','Extended anion sum divided by extended cation sum.')
    ) info(name,description)
    JOIN public.parameters p ON p.param_name=info.name
    JOIN discrete.derived_parameters d ON d.parameter_id=p.parameter_id
    ORDER BY (d.calculation_type='ion_sum') DESC,p.parameter_id
  LOOP
    label := base.param_name || ', extended';
    -- Do not silently take ownership of an existing catalogue entry.
    IF EXISTS (SELECT FROM public.parameters WHERE param_name=label) THEN
      RAISE EXCEPTION 'Existing parameter % conflicts with the extended ion seed.',label;
    END IF;
    INSERT INTO public.parameters(param_name,description,liquid_unit_id,sample_fraction,plot_default_y_orientation)
    VALUES(label,base.description,base.liquid_unit_id,false,'normal') RETURNING parameter_id INTO output_id;

    INSERT INTO discrete.derived_parameters(parameter_id,calculation_type,expected_inputs,
                                            duplicate_policy,same_origin,description)
    VALUES(output_id,base.calculation_type,base.expected_inputs,base.duplicate_policy,
           base.same_origin,base.description);
    INSERT INTO discrete.derived_parameter_matrices VALUES(output_id,liquid);

    IF base.calculation_type='ion_sum' THEN
      -- Copy the standard chemistry once. Both suites then have independent,
      -- auditable definitions and trace directly to the raw measurements.
      INSERT INTO discrete.derived_parameter_inputs
        (parameter_id,input_parameter_id,sample_fraction_id,reporting_basis_id,
         endpoint_ph,coefficient,required,omit_unusable)
      SELECT output_id,input_parameter_id,sample_fraction_id,reporting_basis_id,
             endpoint_ph,coefficient,required,omit_unusable
      FROM discrete.derived_parameter_inputs WHERE parameter_id=base.parameter_id;

      -- mg/L to meq/L = absolute charge / molar mass of the reporting basis.
      -- The catalogue does not qualify bromide by fraction. Never substitute
      -- combined ammonia/ammonium for the explicitly ionic ammonium result.
      INSERT INTO discrete.derived_parameter_inputs
        (parameter_id,input_parameter_id,sample_fraction_id,reporting_basis_id,
         coefficient,required,omit_unusable)
      SELECT output_id,p.parameter_id,
             CASE WHEN p.sample_fraction THEN dissolved END,
             CASE WHEN ion.as_nitrogen THEN as_n END,ion.factor,false,true
      FROM (VALUES
        ('sum of cations','lithium',         0.14409,false),
        ('sum of cations','strontium',      0.02283,false),
        ('sum of cations','barium',         0.01456,false),
        ('sum of cations','ammonium (NH4+)',0.07139,true),
        ('sum of anions', 'fluoride',       0.05264,false),
        ('sum of anions', 'bromide',        0.01252,false),
        ('sum of anions', 'nitrite',        0.07139,true)
      ) ion(parent,name,factor,as_nitrogen)
      JOIN public.parameters p ON p.param_name=ion.name
      WHERE ion.parent=base.param_name AND (p.sample_fraction OR ion.name='bromide');
      GET DIAGNOSTICS extras = ROW_COUNT;
      IF extras <> (CASE WHEN base.param_name='sum of cations' THEN 4 ELSE 3 END) THEN
        RAISE EXCEPTION 'Missing or incompatible optional ion catalogue entries for %.',label;
      END IF;
      UPDATE discrete.derived_parameters SET expected_inputs=expected_inputs+extras
      WHERE parameter_id=output_id;
    ELSE
      INSERT INTO discrete.derived_parameter_inputs(parameter_id,input_parameter_id,denominator)
      SELECT output_id,ext.parameter_id,i.denominator
      FROM discrete.derived_parameter_inputs i
      JOIN public.parameters p ON p.parameter_id=i.input_parameter_id
      JOIN public.parameters ext ON ext.param_name=p.param_name || ', extended'
      WHERE i.parameter_id=base.parameter_id;
    END IF;
    UPDATE discrete.derived_parameters SET active=true WHERE parameter_id=output_id;
  END LOOP;
END
$ions$;
