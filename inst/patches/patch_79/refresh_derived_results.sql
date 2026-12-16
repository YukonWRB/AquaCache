-- Called by result and rule triggers. NULL means rebuild all samples
-- after a rule edit. Restricted rows must participate even for limited writers.
CREATE OR REPLACE FUNCTION discrete.refresh_derived_results(ids integer[]) RETURNS void
LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog, public, discrete, pg_temp
-- Plan for either a small indexed batch or the entire history, never an
-- average of both that makes single-sample corrections scan all results.
SET plan_cache_mode = force_custom_plan AS $fn$
DECLARE
  pending integer[];
  layer integer[];
  auto_type integer;
  calculated_type integer;
BEGIN
  IF ids IS NOT NULL THEN
    IF cardinality(ids) = 0 THEN RETURN; END IF;
    -- Serialize concurrent writers to different inputs of one sample. Take
    -- the calculation snapshot in the next command, after acquiring locks.
    PERFORM pg_advisory_xact_lock(79001, id) FROM unnest(ids) id ORDER BY id;
  END IF;

  SELECT result_type_id INTO STRICT auto_type FROM discrete.result_types WHERE result_type='aquacache';
  SELECT result_value_type_id INTO STRICT calculated_type
  FROM discrete.result_value_types WHERE result_value_type='Calculated';

  -- Remove retired outputs before evaluating any fallback to reported data.
  IF ids IS NULL THEN
    DELETE FROM discrete.results r WHERE r.derived_from IS NOT NULL
      AND NOT EXISTS (SELECT FROM discrete.derived_parameters d
                      WHERE d.parameter_id=r.parameter_id AND d.active);
  END IF;

  -- One set-based statement per dependency level. Each new statement sees
  -- changes made by the preceding level, including deletes and share changes.
  pending := ARRAY(SELECT parameter_id FROM discrete.derived_parameters WHERE active);
  WHILE cardinality(pending) > 0 LOOP
    layer := ARRAY(
      SELECT id FROM unnest(pending) AS id
      WHERE NOT EXISTS (SELECT FROM discrete.derived_parameter_inputs i
                        WHERE i.parameter_id=id AND i.input_parameter_id=ANY(pending))
    );
    IF cardinality(layer)=0 THEN RAISE EXCEPTION 'Circular dependency in derived parameters.'; END IF;
    pending := ARRAY(SELECT unnest(pending) EXCEPT SELECT unnest(layer));

    WITH rules AS (
      SELECT d.*, count(*) FILTER (WHERE i.required) AS needed
      FROM discrete.derived_parameters d
      JOIN discrete.derived_parameter_inputs i USING(parameter_id)
      WHERE d.parameter_id=ANY(layer)
      GROUP BY d.parameter_id
    ), candidates AS (
      SELECT r.sample_id,d.parameter_id,r.matrix_state_id,d.duplicate_policy,
             CASE WHEN d.calculation_type <> 'ion_sum' THEN r.sample_fraction_id END AS fraction,
             d.reporting_basis_id,d.calculation_type,d.needed,d.same_origin,
             i.input_parameter_id,i.required,i.denominator,r.result,i.coefficient,i.omit_unusable,
             r.result_id,r.result_type_id,r.result_type_id=auto_type AS automatic,r.share_with,
             r.result IS NOT NULL AND r.result NOT IN ('NaN','Infinity','-Infinity')
               AND r.result_condition_id IS NULL
               AND coalesce(g.grade_type_code,'') NOT IN ('N','MISS')
               AND a.approval_type_code IS DISTINCT FROM 'RR' AS usable,
             bool_or(r.result_type_id=auto_type) OVER (
               PARTITION BY r.sample_id,d.parameter_id,r.matrix_state_id,r.sample_fraction_id,r.parameter_id
             ) AS has_auto
      FROM rules d
      JOIN discrete.derived_parameter_inputs i USING(parameter_id)
      JOIN discrete.results r ON r.parameter_id=i.input_parameter_id
      JOIN discrete.derived_parameter_matrices dm
        ON dm.parameter_id=d.parameter_id AND dm.matrix_state_id=r.matrix_state_id
      LEFT JOIN public.grade_types g USING (grade_type_id)
      LEFT JOIN public.approval_types a USING (approval_type_id)
      WHERE (ids IS NULL OR r.sample_id=ANY(ids))
        AND ((d.calculation_type <> 'ion_sum' AND i.sample_fraction_id IS NULL)
             OR r.sample_fraction_id IS NOT DISTINCT FROM i.sample_fraction_id)
        AND r.reporting_basis_id IS NOT DISTINCT FROM coalesce(i.reporting_basis_id,d.reporting_basis_id)
        AND r.result_speciation_id IS NULL AND r.result_target_id IS NULL
        AND r.endpoint_mode IS NOT DISTINCT FROM CASE WHEN i.endpoint_ph IS NOT NULL THEN 'fixed' END
        AND r.endpoint_ph IS NOT DISTINCT FROM i.endpoint_ph
        AND r.analysis_conditions='{}'::jsonb
    ), ranked AS (
      -- Keep every eligible ID and restriction, even for min/max.
      SELECT c.*, count(*) FILTER (WHERE usable) OVER w AS eligible,
             row_number() OVER (w ORDER BY usable DESC,result_id) AS position,
             CASE duplicate_policy
               WHEN 'mean' THEN avg(result) FILTER (WHERE usable) OVER w
               WHEN 'min' THEN min(result) FILTER (WHERE usable) OVER w
               WHEN 'max' THEN max(result) FILTER (WHERE usable) OVER w
               ELSE result
             END * coefficient AS amount
      FROM candidates c
      WHERE (same_origin OR automatic=has_auto) AND (usable OR NOT omit_unusable)
      WINDOW w AS (PARTITION BY sample_id,parameter_id,matrix_state_id,fraction,
                                input_parameter_id,automatic)
    ), contributions AS (
      -- Ordinary rules prefer AquaCache per input. For paired sums, evaluate
      -- both sets independently and rank only complete, unambiguous pairs.
      SELECT DISTINCT ON (sample_id,parameter_id,matrix_state_id,fraction)
             sample_id,parameter_id,matrix_state_id,fraction AS sample_fraction_id,reporting_basis_id,
             array_agg(result_id ORDER BY input_parameter_id,result_id) AS sources,
             array_agg(result_id) FILTER (WHERE share_with IS DISTINCT FROM ARRAY['public_reader']::text[]) AS restricted,
             CASE calculation_type
               WHEN 'ratio' THEN
                 CASE WHEN public.get_parameter_unit_id(parameter_id,matrix_state_id) =
                           (SELECT unit_id FROM public.units WHERE unit_name='%')
                      THEN 100 ELSE 1 END
                                  * sum(amount) FILTER (WHERE position=1 AND NOT denominator)
                                  / nullif(sum(amount) FILTER (WHERE position=1 AND denominator),0)
               WHEN 'ion_balance' THEN 100 * sum(CASE WHEN denominator THEN -amount ELSE amount END) FILTER (WHERE position=1)
                                            / nullif(sum(amount) FILTER (WHERE position=1),0)
               ELSE sum(amount) FILTER (WHERE position=1)
             END AS value
      FROM ranked
      WHERE duplicate_policy='skip' OR usable OR eligible=0
      GROUP BY sample_id,parameter_id,matrix_state_id,fraction,reporting_basis_id,calculation_type,
               needed,(same_origin AND automatic)
      HAVING bool_and(duplicate_policy <> 'skip' OR position=1)
         -- All inputs may be optional for sums. A measured zero counts.
         AND count(*) FILTER (WHERE position=1 AND usable) > 0
         AND count(*) FILTER (WHERE required AND position=1)=needed
         -- An upstream calculation can accompany a reported input. Keep
         -- the existing consistency check across reported inputs.
         AND count(DISTINCT result_type_id) FILTER (WHERE NOT automatic) <= 1
         AND bool_and(usable)
      ORDER BY sample_id,parameter_id,matrix_state_id,fraction,(same_origin AND automatic) DESC
    ), desired AS MATERIALIZED (
      -- Public sources impose no restriction. Empty intersections stay private.
      SELECT c.*, CASE WHEN c.restricted IS NULL THEN ARRAY['public_reader']::text[]
                       ELSE ARRAY(
                         SELECT role_name
                         FROM discrete.results s, LATERAL unnest(s.share_with) u(role_name)
                         WHERE s.result_id = ANY(c.restricted)
                         GROUP BY role_name HAVING count(*) = cardinality(c.restricted)
                         ORDER BY role_name
                       ) END AS shares
      FROM contributions c
      WHERE c.value IS NOT NULL
    ), stale AS (
      DELETE FROM discrete.results r
      WHERE r.derived_from IS NOT NULL AND r.parameter_id=ANY(layer) AND (ids IS NULL OR r.sample_id = ANY(ids))
        AND NOT EXISTS (
          SELECT FROM desired d WHERE d.sample_id = r.sample_id AND d.parameter_id = r.parameter_id
            AND d.matrix_state_id=r.matrix_state_id
            AND d.sample_fraction_id IS NOT DISTINCT FROM r.sample_fraction_id
        )
    )
    INSERT INTO discrete.results AS r
      (sample_id, parameter_id, sample_fraction_id, reporting_basis_id, matrix_state_id,
       result_type_id, result_value_type_id, result, share_with, derived_from, no_source_update)
    SELECT d.sample_id,d.parameter_id,d.sample_fraction_id,d.reporting_basis_id,
           d.matrix_state_id,
           auto_type, calculated_type,
           d.value,d.shares,d.sources,true
    FROM desired d
    ON CONFLICT (sample_id, parameter_id, matrix_state_id, sample_fraction_id) WHERE derived_from IS NOT NULL
    DO UPDATE SET result = excluded.result,
                  result_value_type_id = excluded.result_value_type_id,
                  reporting_basis_id = excluded.reporting_basis_id, share_with = excluded.share_with,
                  derived_from = excluded.derived_from
     WHERE (r.result,r.result_value_type_id,r.reporting_basis_id,r.share_with,r.derived_from)
        IS DISTINCT FROM (excluded.result,excluded.result_value_type_id,excluded.reporting_basis_id,
                         excluded.share_with,excluded.derived_from);
  END LOOP;
END
$fn$;
REVOKE ALL ON FUNCTION discrete.refresh_derived_results(integer[]) FROM PUBLIC;
