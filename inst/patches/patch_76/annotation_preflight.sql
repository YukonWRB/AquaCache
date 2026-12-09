-- Read-only on the target database. Patch 76 recalculates the same plan under
-- lock. Ranges include both endpoints and the smallest stored step is 1 us.
WITH annotations AS NOT MATERIALIZED (
  SELECT 'grades' AS annotation_table, g.grade_id AS id, g.timeseries_id,
         t.grade_type_code::text AS code, g.start_datetime, g.end_datetime,
         g.no_source_update, g.modified
  FROM continuous.grades g JOIN public.grade_types t USING (grade_type_id)
  UNION ALL
  SELECT 'approvals', a.approval_id, a.timeseries_id, t.approval_type_code::text,
         a.start_datetime, a.end_datetime, a.no_source_update, a.modified
  FROM continuous.approvals a JOIN public.approval_types t USING (approval_type_id)
  UNION ALL
  SELECT 'qualifiers', q.qualifier_id, q.timeseries_id, t.qualifier_type_code::text,
         q.start_datetime, q.end_datetime, q.no_source_update, q.modified
  FROM continuous.qualifiers q JOIN public.qualifier_types t USING (qualifier_type_id)
  UNION ALL
  SELECT 'owners', owner_id, timeseries_id, organization_id::text,
         start_datetime, end_datetime, NULL::boolean, modified
  FROM continuous.owners
  UNION ALL
  SELECT 'contributors', contributor_id, timeseries_id, organization_id::text,
         start_datetime, end_datetime, NULL::boolean, modified
  FROM continuous.contributors
), pairs AS (
  SELECT a.annotation_table, a.timeseries_id,
         a.id AS first_id, a.code AS first_code,
         a.start_datetime AS first_start, a.end_datetime AS first_end,
         b.id AS second_id, b.code AS second_code,
         b.start_datetime AS second_start, b.end_datetime AS second_end,
         CASE
           WHEN a.code = 'UNK' AND a.start_datetime = a.end_datetime
             AND a.no_source_update IS FALSE AND a.modified IS NULL THEN a.id
           WHEN b.code = 'UNK' AND b.start_datetime = b.end_datetime
             AND b.no_source_update IS FALSE AND b.modified IS NULL THEN b.id
         END AS unedited_unk_point
  FROM annotations a
  JOIN LATERAL (
    SELECT b.id, b.code, b.start_datetime, b.end_datetime, b.no_source_update, b.modified
    FROM annotations b
    WHERE b.annotation_table = a.annotation_table AND b.timeseries_id = a.timeseries_id
      AND b.start_datetime BETWEEN a.start_datetime AND a.end_datetime
      AND (b.start_datetime, b.id) > (a.start_datetime, a.id)
      AND (a.annotation_table <> 'qualifiers' OR a.code = b.code
        OR a.code IN ('UNK', 'UNS') OR b.code IN ('UNK', 'UNS'))
    -- Keep the time bounds in the inner index probes.
    OFFSET 0
  ) b ON true
), overrides AS (
  -- Combine all known coverage before subtracting it from a placeholder.
  SELECT annotation_table, id, range_agg(tstzrange(known_start, known_end, '[]')) AS covered,
         array_agg(DISTINCT known_id ORDER BY known_id) AS known_ids
  FROM pairs x
  CROSS JOIN LATERAL (
    VALUES (x.first_id, x.first_code, x.second_id, x.second_code, x.second_start, x.second_end),
           (x.second_id, x.second_code, x.first_id, x.first_code, x.first_start, x.first_end)
  ) sides(id, code, known_id, known_code, known_start, known_end)
  WHERE code IN ('UNK', 'UNS') AND known_code NOT IN ('UNK', 'UNS')
  GROUP BY annotation_table, id
), fragments AS (
  SELECT a.annotation_table, a.id,
         CASE WHEN lower_inc(f.span) THEN lower(f.span)
              ELSE lower(f.span) + interval '1 microsecond' END AS start_datetime,
         CASE WHEN upper_inc(f.span) THEN upper(f.span)
              ELSE upper(f.span) - interval '1 microsecond' END AS end_datetime,
         (lower_inc(f.span) OR isfinite(lower(f.span))) AND
           (upper_inc(f.span) OR isfinite(upper(f.span))) AS representable
  FROM overrides o
  JOIN annotations a USING (annotation_table, id)
  CROSS JOIN LATERAL unnest(
    tstzmultirange(tstzrange(a.start_datetime, a.end_datetime, '[]')) - o.covered
  ) f(span)
), projected AS (
  SELECT a.annotation_table, a.id, a.start_datetime, a.end_datetime
  FROM annotations a
  WHERE NOT EXISTS (SELECT FROM overrides o WHERE (o.annotation_table, o.id) = (a.annotation_table, a.id))
  UNION ALL
  SELECT annotation_table, id, start_datetime, end_datetime FROM fragments
  WHERE representable AND start_datetime <= end_datetime
), projected_pairs AS (
  SELECT x.annotation_table, x.timeseries_id, x.first_id, x.first_code,
         a.start_datetime AS first_start, a.end_datetime AS first_end,
         x.second_id, x.second_code,
         b.start_datetime AS second_start, b.end_datetime AS second_end,
         x.unedited_unk_point,
         CASE
           WHEN a.start_datetime < a.end_datetime AND a.end_datetime = b.start_datetime
             AND isfinite(a.end_datetime) THEN a.id
           WHEN b.start_datetime < b.end_datetime AND b.end_datetime = a.start_datetime
             AND isfinite(b.end_datetime) THEN b.id
         END AS shorten_id
  FROM pairs x
  JOIN projected a ON (a.annotation_table, a.id) = (x.annotation_table, x.first_id)
  JOIN projected b ON (b.annotation_table, b.id) = (x.annotation_table, x.second_id)
  WHERE a.start_datetime <= b.end_datetime AND b.start_datetime <= a.end_datetime
), point_conflicts AS (
  SELECT annotation_table, id, count(*) AS n
  FROM (
    SELECT annotation_table, first_id AS id FROM projected_pairs
    WHERE shorten_id IS NULL AND first_start = first_end
    UNION ALL
    SELECT annotation_table, second_id FROM projected_pairs
    WHERE shorten_id IS NULL AND second_start = second_end
  ) points
  GROUP BY annotation_table, id
), older_import_points AS (
  -- Keep the previously approved resolution when both grades or approvals
  -- are placeholders: a lone, unedited UNK point at the start of an UNS period.
  SELECT x.annotation_table, x.unedited_unk_point AS id,
         ARRAY[CASE WHEN x.unedited_unk_point = x.first_id THEN x.second_id ELSE x.first_id END] AS retained_ids
  FROM projected_pairs x
  JOIN point_conflicts c ON (c.annotation_table, c.id) = (x.annotation_table, x.unedited_unk_point)
  WHERE c.n = 1 AND x.annotation_table IN ('grades', 'approvals')
    AND x.first_start = x.second_start
    AND ((x.unedited_unk_point = x.first_id AND x.second_code = 'UNS' AND x.second_start < x.second_end)
      OR (x.unedited_unk_point = x.second_id AND x.first_code = 'UNS' AND x.first_start < x.first_end))
), remaining_pairs AS (
  SELECT x.* FROM projected_pairs x
  WHERE NOT EXISTS (
    SELECT FROM older_import_points d
    WHERE d.annotation_table = x.annotation_table AND d.id IN (x.first_id, x.second_id)
  )
), endpoints AS (
  SELECT DISTINCT annotation_table, shorten_id AS id,
    CASE WHEN shorten_id = first_id THEN first_end ELSE second_end END AS end_datetime
  FROM remaining_pairs WHERE shorten_id IS NOT NULL
), affected AS (
  SELECT annotation_table, id FROM overrides
  UNION
  SELECT annotation_table, id FROM endpoints
  UNION
  SELECT annotation_table, id FROM older_import_points
), replacements AS (
  SELECT a.annotation_table, a.timeseries_id, a.id, a.code,
         a.start_datetime, a.end_datetime, coalesce(o.known_ids, d.retained_ids) AS retained_ids,
         CASE WHEN o.id IS NOT NULL THEN 'non_placeholder_precedence'
              WHEN d.id IS NOT NULL THEN 'same_start_unknown_point'
              ELSE 'shared_endpoint' END AS reason,
         p.start_datetime AS replacement_start,
         p.end_datetime - CASE WHEN e.id IS NULL THEN interval '0' ELSE interval '1 microsecond' END AS replacement_end,
         row_number() OVER row_parts AS fragment_number,
         count(p.id) OVER (PARTITION BY a.annotation_table, a.id) AS fragment_count
  FROM affected k
  JOIN annotations a USING (annotation_table, id)
  LEFT JOIN overrides o USING (annotation_table, id)
  LEFT JOIN older_import_points d USING (annotation_table, id)
  LEFT JOIN projected p ON (p.annotation_table, p.id) = (a.annotation_table, a.id) AND d.id IS NULL
  LEFT JOIN endpoints e ON (e.annotation_table, e.id, e.end_datetime) = (p.annotation_table, p.id, p.end_datetime)
  WINDOW row_parts AS (PARTITION BY a.annotation_table, a.id ORDER BY p.start_datetime, p.end_datetime)
), plan AS (
  SELECT annotation_table, timeseries_id,
         CASE WHEN fragment_count = 0 THEN 'discard_placeholder'
              WHEN fragment_count > 1 THEN 'split_placeholder'
              WHEN reason = 'shared_endpoint' THEN 'shorten_earlier_endpoint'
              ELSE 'trim_placeholder' END AS action,
         id AS target_id, fragment_number, replacement_start, replacement_end, retained_ids, reason,
         id AS first_id, code AS first_code, start_datetime AS first_start, end_datetime AS first_end,
         NULL::integer AS second_id, NULL::text AS second_code,
         NULL::timestamptz AS second_start, NULL::timestamptz AS second_end
  FROM replacements
  UNION ALL
  SELECT annotation_table, timeseries_id, 'review_overlap', NULL, NULL, NULL, NULL, NULL,
         'no_precedence_rule', first_id, first_code, first_start, first_end, second_id, second_code, second_start, second_end
  FROM remaining_pairs WHERE shorten_id IS NULL
  UNION ALL
  SELECT a.annotation_table, a.timeseries_id, 'review_overlap', NULL, NULL, NULL, NULL, o.known_ids,
         'open_infinite_endpoint', a.id, a.code, a.start_datetime, a.end_datetime, NULL, NULL, NULL, NULL
  FROM overrides o
  JOIN annotations a USING (annotation_table, id)
  WHERE EXISTS (
    SELECT FROM fragments f WHERE (f.annotation_table, f.id) = (a.annotation_table, a.id) AND NOT f.representable
  )
)
SELECT plan.*, l.location_code, p.param_name,
       target.no_source_update AS target_no_source_update, target.modified AS target_modified
FROM plan
LEFT JOIN continuous.timeseries s USING (timeseries_id)
LEFT JOIN public.locations l USING (location_id)
LEFT JOIN public.parameters p USING (parameter_id)
LEFT JOIN annotations target ON (target.annotation_table, target.id) = (plan.annotation_table, plan.target_id);
