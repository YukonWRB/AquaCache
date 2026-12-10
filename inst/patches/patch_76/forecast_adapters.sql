ALTER TABLE public.source_adapter_capabilities
  ADD COLUMN IF NOT EXISTS forecast_update_fx text
    CONSTRAINT source_adapter_capabilities_forecast_update_valid
    CHECK (
      forecast_update_fx IS NULL OR (
        data_domain = 'continuous' AND btrim(forecast_update_fx) <> ''
      )
    );

COMMENT ON COLUMN public.source_adapter_capabilities.forecast_update_fx IS
  'AquaCache updater for a continuous forecast adapter. It accepts con, timeseries_ids, and assignment_ids, and returns per-series download and write counts. NULL keeps the usual import for the adapter data domain.';
