-- Administrative changes are infrequent. Serialize them against result
-- writers, validate the complete active rules, and reconcile history at once.
CREATE OR REPLACE FUNCTION discrete.derive_after_rule_change() RETURNS trigger
LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog, public, discrete, pg_temp AS $fn$
BEGIN
  LOCK TABLE discrete.results IN SHARE ROW EXCLUSIVE MODE;
  IF EXISTS (SELECT FROM discrete.derived_parameters d JOIN discrete.results r USING(parameter_id)
             WHERE NOT d.allow_reported AND r.derived_from IS NULL)
     OR EXISTS (SELECT FROM discrete.derived_parameters d JOIN discrete.import_parameter_mappings USING(parameter_id)
                WHERE NOT d.allow_reported) THEN
    RAISE EXCEPTION 'Cannot reserve a parameter with direct results or import mappings.';
  END IF;
  -- Include disabled rules in cycle detection so they can safely be activated.
  IF EXISTS (
    WITH RECURSIVE dependencies(output_id,input_id) AS (
      SELECT parameter_id,input_parameter_id FROM discrete.derived_parameter_inputs
      UNION
      SELECT d.output_id,i.input_parameter_id FROM dependencies d
      JOIN discrete.derived_parameter_inputs i ON i.parameter_id=d.input_id
    )
    SELECT FROM dependencies WHERE output_id=input_id
  ) THEN
    RAISE EXCEPTION 'Circular dependency in derived parameters.';
  END IF;
  IF EXISTS (
    SELECT FROM discrete.derived_parameters d
    JOIN public.parameters p USING(parameter_id)
    LEFT JOIN discrete.derived_parameter_inputs i USING(parameter_id)
    LEFT JOIN public.parameters src ON src.parameter_id = i.input_parameter_id
    LEFT JOIN discrete.derived_parameter_matrices dm ON dm.parameter_id=d.parameter_id
    LEFT JOIN public.matrix_states m ON m.matrix_state_id=dm.matrix_state_id
    CROSS JOIN LATERAL (
      SELECT public.get_parameter_unit_id(p.parameter_id,m.matrix_state_id) AS output_unit,
             public.get_parameter_unit_id(src.parameter_id,m.matrix_state_id) AS input_unit
    ) resolved
    LEFT JOIN public.units u ON u.unit_id=resolved.input_unit
    WHERE d.active
    GROUP BY d.parameter_id,p.parameter_id,m.matrix_state_code,resolved.output_unit
    HAVING m.matrix_state_code IS NULL
       OR (d.calculation_type IN ('ion_sum','ion_balance') AND m.matrix_state_code <> 'liquid')
       OR count(i.input_parameter_id) <> d.expected_inputs
       OR (d.calculation_type = 'ratio' AND NOT bool_or(i.required AND NOT i.denominator))
       OR bool_or(i.denominator) <> (d.calculation_type IN ('ratio','ion_balance'))
       OR resolved.output_unit IS NULL OR count(resolved.input_unit) <> d.expected_inputs
       OR min(resolved.input_unit) <> max(resolved.input_unit)
       OR (d.calculation_type = 'weighted_sum' AND min(resolved.input_unit) <> resolved.output_unit)
       OR (d.calculation_type = 'ratio' AND (
             resolved.output_unit NOT IN (SELECT unit_id FROM public.units WHERE unit_name IN ('ratio','%'))
             OR (count(i.sample_fraction_id) > 0 AND (
                  NOT p.sample_fraction OR count(i.sample_fraction_id) <> d.expected_inputs
                  OR min(i.sample_fraction_id) <> max(i.sample_fraction_id)))))
       OR (d.calculation_type = 'ion_balance' AND (
             d.expected_inputs <> 2 OR NOT bool_and(i.required AND i.coefficient = 1)
             OR resolved.output_unit IS DISTINCT FROM (SELECT unit_id FROM public.units WHERE unit_name = '%')
             OR lower(min(u.unit_name)) <> 'meq/l'))
       OR (d.calculation_type = 'ion_sum' AND (
             lower((SELECT unit_name FROM public.units WHERE unit_id=resolved.output_unit)) <> 'meq/l'
             OR lower(min(u.unit_name)) <> 'mg/l'
             OR p.sample_fraction OR p.reporting_basis
             OR bool_or(i.coefficient <= 0 OR src.sample_fraction <> (i.sample_fraction_id IS NOT NULL)
                        OR src.reporting_basis <> (i.reporting_basis_id IS NOT NULL)
                        OR src.endpoint <> (i.endpoint_ph IS NOT NULL))))
       OR (d.calculation_type <> 'ion_sum' AND
           bool_or(src.sample_fraction <> p.sample_fraction OR src.reporting_basis <> p.reporting_basis
                   OR (d.calculation_type <> 'ratio' AND i.sample_fraction_id IS NOT NULL)
                   OR i.reporting_basis_id IS NOT NULL
                   OR i.endpoint_ph IS NOT NULL))
       OR p.reporting_basis <> (d.reporting_basis_id IS NOT NULL)
       OR p.result_target OR p.result_speciation OR p.endpoint
  ) THEN
    RAISE EXCEPTION 'Incomplete or incompatible derived parameter definition or matrix. Disable it before editing inputs.';
  END IF;
  PERFORM discrete.refresh_derived_results(NULL);
  RETURN NULL;
END
$fn$;
REVOKE ALL ON FUNCTION discrete.derive_after_rule_change() FROM PUBLIC;
CREATE OR REPLACE TRIGGER derive_on_definition AFTER INSERT OR UPDATE OR DELETE ON discrete.derived_parameters
  FOR EACH STATEMENT EXECUTE FUNCTION discrete.derive_after_rule_change();
CREATE OR REPLACE TRIGGER derive_on_inputs AFTER INSERT OR UPDATE OR DELETE ON discrete.derived_parameter_inputs
  FOR EACH STATEMENT EXECUTE FUNCTION discrete.derive_after_rule_change();

CREATE OR REPLACE TRIGGER derive_on_matrices AFTER INSERT OR UPDATE OR DELETE ON discrete.derived_parameter_matrices
  FOR EACH STATEMENT EXECUTE FUNCTION discrete.derive_after_rule_change();

-- Avoid silently changing a calculation's units or chemical scope between
-- definition validation and the first observation. Inactive rules are
-- checked again on activation.
CREATE OR REPLACE FUNCTION discrete.guard_derivation_catalogue() RETURNS trigger
LANGUAGE plpgsql SET search_path = pg_catalog, public, discrete, pg_temp AS $fn$
BEGIN
  IF EXISTS (
    SELECT FROM discrete.derived_parameters d
    LEFT JOIN discrete.derived_parameter_inputs i USING(parameter_id)
    WHERE d.active AND OLD.parameter_id IN (d.parameter_id,i.input_parameter_id)
  ) THEN
    RAISE EXCEPTION 'Disable the affected derived parameters before changing units or chemistry requirements.';
  END IF;
  RETURN NEW;
END
$fn$;
CREATE OR REPLACE TRIGGER guard_derivation_catalogue BEFORE UPDATE ON public.parameters
  FOR EACH ROW WHEN (
    (OLD.liquid_unit_id,OLD.solid_unit_id,OLD.gas_unit_id,OLD.not_applicable_unit_id,
     OLD.sample_fraction,OLD.reporting_basis,OLD.result_speciation,
     OLD.result_target,OLD.endpoint,OLD.analysis_conditions_required_keys,OLD.analysis_conditions_required_keys_by_matrix)
    IS DISTINCT FROM
    (NEW.liquid_unit_id,NEW.solid_unit_id,NEW.gas_unit_id,NEW.not_applicable_unit_id,
     NEW.sample_fraction,NEW.reporting_basis,NEW.result_speciation,
     NEW.result_target,NEW.endpoint,NEW.analysis_conditions_required_keys,NEW.analysis_conditions_required_keys_by_matrix)
  ) EXECUTE FUNCTION discrete.guard_derivation_catalogue();

-- Fire the statement trigger once with the complete registry, without
-- creating artificial row edits in the audit log.
UPDATE discrete.derived_parameters SET active=active WHERE false;
