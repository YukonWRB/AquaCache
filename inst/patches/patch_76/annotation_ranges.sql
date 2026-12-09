-- Stored annotation endpoints both identify covered instants. Normalize old
-- shared endpoints so the annotation starting there owns that timestamp.
CREATE FUNCTION continuous.annotation_range(start_at timestamptz, end_at timestamptz)
RETURNS tstzrange
LANGUAGE sql
IMMUTABLE STRICT PARALLEL SAFE
RETURN pg_catalog.tstzrange(start_at, end_at, '[]');

GRANT EXECUTE ON FUNCTION continuous.annotation_range(timestamptz, timestamptz) TO PUBLIC;
COMMENT ON FUNCTION continuous.annotation_range(timestamptz, timestamptz) IS
  'Annotation coverage includes both endpoints. Equal endpoints cover one observation.';

DO $placeholder_repairs$
DECLARE
  target text;
  id_column text;
  type_column text;
  added integer;
  removed integer;
BEGIN
  FOR target, id_column, type_column IN
    SELECT * FROM (VALUES ('grades', 'grade_id', 'grade_type_id'),
                          ('approvals', 'approval_id', 'approval_type_id'),
                          ('qualifiers', 'qualifier_id', 'qualifier_type_id')) AS tables(relation, id, type)
  LOOP
    -- Additional fragments copy provenance before the original row is edited.
    -- Its ID stays with the earliest surviving fragment.
    EXECUTE format(
      'INSERT INTO continuous.%I (timeseries_id, %I, start_datetime, end_datetime,
         no_source_update, created, created_by, modified, modified_by)
       SELECT annotation.timeseries_id, annotation.%I, plan.replacement_start, plan.replacement_end,
         annotation.no_source_update, annotation.created, annotation.created_by,
         annotation.modified, annotation.modified_by
       FROM continuous.%I annotation
       JOIN pg_temp.patch_76_annotation_plan plan ON annotation.%I = plan.target_id
       WHERE plan.annotation_table = $1 AND plan.action = ''split_placeholder''
         AND plan.fragment_number > 1',
      target, type_column, type_column, target, id_column
    ) USING target;
    GET DIAGNOSTICS added = ROW_COUNT;
    EXECUTE format(
      'DELETE FROM continuous.%I annotation
       USING pg_temp.patch_76_annotation_plan plan
       WHERE plan.action = ''discard_placeholder'' AND plan.annotation_table = $1
         AND annotation.%I = plan.target_id',
      target, id_column
    ) USING target;
    GET DIAGNOSTICS removed = ROW_COUNT;
    RAISE NOTICE 'Removed % covered placeholder(s) and added % split fragment(s) in continuous.%.',
      removed, added, target;
  END LOOP;
END;
$placeholder_repairs$;

-- A one-microsecond boundary edit can otherwise refresh the whole grade
-- period. Queue only the instants whose unusable-grade coverage can change.
CREATE TEMP TABLE calculated_daily_trigger_ranges (
  timeseries_id integer, start_dt timestamptz, end_dt timestamptz
) ON COMMIT DROP;

DO $grade_endpoints$
DECLARE
  saved_skip text := current_setting('continuous.skip_daily_refresh', true);
BEGIN
  PERFORM set_config('continuous.skip_daily_refresh', 'on', true);

  WITH shortened AS (
    UPDATE continuous.grades previous
    SET start_datetime = plan.replacement_start, end_datetime = plan.replacement_end
    FROM pg_temp.patch_76_annotation_plan plan
    WHERE plan.annotation_table = 'grades' AND previous.grade_id = plan.target_id
      AND plan.fragment_number = 1 AND plan.replacement_start IS NOT NULL
    RETURNING previous.timeseries_id, previous.grade_type_id,
              previous.start_datetime, previous.end_datetime
  )
  INSERT INTO pg_temp.calculated_daily_trigger_ranges
  SELECT s.timeseries_id,
         CASE WHEN s.start_datetime = s.end_datetime THEN s.start_datetime
              ELSE s.end_datetime + interval '1 microsecond' END,
         s.end_datetime + interval '1 microsecond'
  FROM shortened s
  JOIN public.grade_types t USING (grade_type_id)
  WHERE t.grade_type_code = 'N';

  PERFORM set_config('continuous.skip_daily_refresh', coalesce(saved_skip, 'off'), true);
END;
$grade_endpoints$;

DO $exclusive_annotations$
DECLARE
  target text;
  id_column text;
  revised integer;
BEGIN
  FOR target, id_column IN
    SELECT * FROM (VALUES ('approvals', 'approval_id'), ('owners', 'owner_id'),
                          ('contributors', 'contributor_id'), ('qualifiers', 'qualifier_id'))
      AS tables(relation, id)
  LOOP
    EXECUTE format(
      'UPDATE continuous.%I previous
       SET start_datetime = plan.replacement_start, end_datetime = plan.replacement_end
       FROM pg_temp.patch_76_annotation_plan plan
       WHERE plan.annotation_table = $1 AND previous.%I = plan.target_id
         AND plan.fragment_number = 1 AND plan.replacement_start IS NOT NULL',
      target, id_column
    ) USING target;
    GET DIAGNOSTICS revised = ROW_COUNT;
    RAISE NOTICE 'Revised % annotation period(s) in continuous.%.', revised, target;
  END LOOP;
END;
$exclusive_annotations$;

-- Finish the old deferred checks before replacing their exclusion indexes.
SET CONSTRAINTS continuous.grades_no_overlap, continuous.approvals_no_overlap,
  continuous.owners_no_overlap, continuous.contributors_no_overlap,
  continuous.qualifiers_no_overlap, continuous.check_special_qualifier_overlap IMMEDIATE;

DO $annotation_constraints$
DECLARE
  target text;
BEGIN
  FOREACH target IN ARRAY ARRAY['grades', 'approvals', 'owners', 'contributors'] LOOP
    EXECUTE format(
      'ALTER TABLE continuous.%I
         DROP CONSTRAINT %I,
         ADD CONSTRAINT %I EXCLUDE USING gist (
           timeseries_id WITH =,
           continuous.annotation_range(start_datetime, end_datetime) WITH &&
         ) DEFERRABLE INITIALLY DEFERRED',
      target, target || '_no_overlap', target || '_no_overlap'
    );
  END LOOP;
END;
$annotation_constraints$;

SET CONSTRAINTS continuous.grades_no_overlap, continuous.approvals_no_overlap,
  continuous.owners_no_overlap, continuous.contributors_no_overlap,
  continuous.qualifiers_no_overlap, continuous.check_special_qualifier_overlap DEFERRED;

DO $daily_annotation_endpoints$
DECLARE
  old_predicate constant text :=
    $pattern$m\.datetime[[:space:]]*>=[[:space:]]*g\.start_dt[[:space:]]+AND[[:space:]]+m\.datetime[[:space:]]*<[[:space:]]*g\.end_dt\M$pattern$;
  definition text := pg_get_functiondef(
    'continuous.measurements_calculated_daily_at(timestamptz,integer[],date,date)'::regprocedure
  );
BEGIN
  -- Preserve the historical calculation rule for dates before this migration.
  IF (SELECT count(*) FROM regexp_matches(definition, old_predicate, 'gi')) <> 1 THEN
    RAISE EXCEPTION 'Could not identify a unique historical daily grade endpoint predicate.'
      USING HINT = 'Compare the target definition of continuous.measurements_calculated_daily_at with the patch-75 definition.';
  END IF;
  EXECUTE regexp_replace(definition, old_predicate, format(
    '(m.datetime >= g.start_dt AND (m.datetime < g.end_dt OR
       (m.datetime = g.end_dt AND coalesce(p_as_of, now()) >= %L::timestamptz)))',
    to_char(transaction_timestamp() AT TIME ZONE 'UTC', 'YYYY-MM-DD"T"HH24:MI:SS.US"Z"')
  ), 'i');

  IF EXISTS (SELECT FROM pg_temp.calculated_daily_trigger_ranges) THEN
    PERFORM continuous.refresh_calculated_daily_from_ranges();
  END IF;
END;
$daily_annotation_endpoints$;

DROP TABLE pg_temp.calculated_daily_trigger_ranges;
