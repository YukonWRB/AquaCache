LOCK TABLE public.qualifier_types, continuous.qualifiers IN ACCESS EXCLUSIVE MODE;

-- Recheck cross-type conflicts after repair using the series/time index.
DO $qualifier_preflight$
DECLARE
  special_id integer;
  other_id integer;
BEGIN
  SELECT special.qualifier_id, other.qualifier_id
  INTO special_id, other_id
  FROM continuous.qualifiers special
  JOIN public.qualifier_types type USING (qualifier_type_id)
  JOIN LATERAL (
    SELECT other.qualifier_id
    FROM continuous.qualifiers other
    WHERE other.timeseries_id = special.timeseries_id
      AND other.qualifier_type_id <> special.qualifier_type_id
      AND other.start_datetime <= special.end_datetime
      AND other.end_datetime >= special.start_datetime
    LIMIT 1
  ) other ON true
  WHERE type.qualifier_type_code IN ('UNK', 'UNS')
  LIMIT 1;

  IF FOUND THEN
    RAISE EXCEPTION 'Existing qualifiers % and % overlap under the revised UNK/UNS rule.',
      special_id, other_id
      USING ERRCODE = '23P01',
            HINT = 'Review the conflicting qualifiers before applying patch 76.';
  END IF;
END;
$qualifier_preflight$;

DO $qualifier_constraint$
DECLARE
  placeholder_ids text;
BEGIN
  SELECT string_agg(qualifier_type_id::text, ', ' ORDER BY qualifier_type_id)
  INTO placeholder_ids
  FROM public.qualifier_types
  WHERE qualifier_type_code IN ('UNK', 'UNS')
  HAVING count(*) = 2;

  IF placeholder_ids IS NULL THEN
    RAISE EXCEPTION 'Patch 76 requires qualifier type codes UNK and UNS.';
  END IF;

  -- Resolve the reserved type IDs on this database. Keep their classification
  -- stable so the exclusion index can use only values from the indexed row.
  EXECUTE format(
    'ALTER TABLE public.qualifier_types ADD CONSTRAINT qualifier_types_placeholder_ids_chk
       CHECK (coalesce(qualifier_type_code IN (''UNK'', ''UNS''), false) = (qualifier_type_id IN (%s)))',
    placeholder_ids
  );

  -- Ordinary types have disjoint single-ID ranges. The two placeholder types
  -- use an unbounded range, which intersects every qualifier type range.
  EXECUTE format(
    'ALTER TABLE continuous.qualifiers
       DROP CONSTRAINT qualifiers_no_overlap,
       ADD CONSTRAINT qualifiers_no_overlap EXCLUDE USING gist (
         timeseries_id WITH =,
         (CASE WHEN qualifier_type_id IN (%s) THEN int8range(NULL, NULL)
               ELSE int8range(qualifier_type_id::bigint, qualifier_type_id::bigint, ''[]'')
          END) WITH &&,
         continuous.annotation_range(start_datetime, end_datetime) WITH &&
       ) DEFERRABLE INITIALLY DEFERRED',
    placeholder_ids
  );
END;
$qualifier_constraint$;

COMMENT ON CONSTRAINT qualifiers_no_overlap ON continuous.qualifiers IS
  'Periods cannot overlap within a qualifier type, or across types when either type is UNK or UNS. Endpoints are inclusive.';

DROP TRIGGER IF EXISTS check_special_qualifier_overlap ON continuous.qualifiers;
DROP TRIGGER IF EXISTS lock_qualifier_overlap_check ON continuous.qualifiers;
DROP FUNCTION IF EXISTS continuous.check_special_qualifier_overlap();
DROP FUNCTION IF EXISTS continuous.lock_qualifier_overlap_check();
DROP TABLE IF EXISTS information.qualifier_overlap_writes;
