ALTER TABLE public.location_types
  ADD COLUMN IF NOT EXISTS default_media_id integer
  REFERENCES public.media_types(media_id) ON UPDATE CASCADE ON DELETE RESTRICT;
COMMENT ON COLUMN public.location_types.default_media_id IS
  'Suggested media for new data at this location type. NULL leaves the choice to the user.';

-- Keep sample and series IDs intact. A uniqueness conflict aborts the whole patch.
DO $migration$
DECLARE
  retired_id integer;
  soil_id integer;
  solid_id integer;
BEGIN
  SELECT matrix_state_id INTO STRICT solid_id FROM public.matrix_states
  WHERE matrix_state_code = 'solid';
  SELECT media_id INTO STRICT soil_id FROM public.media_types WHERE media_type = 'soil';

  -- Lock before moving references so new ones cannot slip into a cascade.
  SELECT media_id INTO retired_id FROM public.media_types
  WHERE media_type = 'sediment, sub-surface' FOR UPDATE;
  IF FOUND THEN
    UPDATE discrete.samples SET media_id = soil_id WHERE media_id = retired_id;
    UPDATE continuous.timeseries SET media_id = soil_id WHERE media_id = retired_id;
    UPDATE discrete.import_profiles SET media_id = soil_id WHERE media_id = retired_id;
    UPDATE spatial.raster_series_index SET media_id = soil_id WHERE media_id = retired_id;
    UPDATE spatial.rasters_reference SET media_id = soil_id WHERE media_id = retired_id;
    UPDATE public.location_types SET default_media_id = soil_id
    WHERE default_media_id = retired_id;

    -- Keep one association when a guideline already covers both media.
    DELETE FROM criteria.guidelines_media_types old
    USING criteria.guidelines_media_types existing
    WHERE old.media_id = retired_id AND existing.media_id = soil_id
      AND old.guideline_id = existing.guideline_id;
    UPDATE criteria.guidelines_media_types SET media_id = soil_id WHERE media_id = retired_id;

    IF EXISTS (SELECT FROM discrete.samples WHERE media_id = retired_id)
       OR EXISTS (SELECT FROM continuous.timeseries WHERE media_id = retired_id) THEN
      RAISE EXCEPTION 'Cannot retire sediment while samples or time series still reference it';
    END IF;
    DELETE FROM public.media_types WHERE media_id = retired_id;
  END IF;

  INSERT INTO public.media_types (media_type, media_type_fr, default_matrix_state_id)
  SELECT label, label_fr, solid_id
  FROM (VALUES ('permafrost', U&'perg\00e9lisol'),
               ('ice (ex permafrost)', U&'glace (hors perg\00e9lisol)')) AS seed(label, label_fr)
  WHERE NOT EXISTS (SELECT FROM public.media_types WHERE media_type = label);
END
$migration$;

-- Preserve local overrides and leave ambiguous location types unset.
UPDATE public.location_types lt
SET default_media_id = mt.media_id
FROM (VALUES
  ('water well', 'groundwater'),
  ('spring/seep', 'seep'),
  ('river/stream', 'freshwater (surface)'),
  ('lake/pond', 'freshwater (surface)'),
  ('wetland', 'freshwater (surface)'),
  ('reservoir', 'freshwater (surface)'),
  ('canal/ditch drainage', 'freshwater (surface)'),
  ('ocean', 'ocean water'),
  ('estuary', 'ocean water'),
  ('sewer sanitary', 'wastewater'),
  ('meteorological station', 'atmospheric'),
  ('snowpack', 'snow')
) AS seed(location_type, media_type)
JOIN public.media_types mt ON mt.media_type = seed.media_type
WHERE lt.type = seed.location_type AND lt.default_media_id IS NULL;
