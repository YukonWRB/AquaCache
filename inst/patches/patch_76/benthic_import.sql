INSERT INTO discrete.import_sources (source_code, source_name, source_description)
VALUES ('benthic_workbook', 'Benthic laboratory workbook',
  'Worksheets containing observed invertebrate counts and published laboratory report values imported through AquaLink.')
ON CONFLICT (source_code) DO NOTHING;
