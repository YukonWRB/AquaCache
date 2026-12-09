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

INSERT INTO public.source_adapter_capabilities AS capabilities (
  source_fx, data_domain, adapter_kind, enabled, note, forecast_update_fx
) VALUES (
  'downloadECCCPrognos', 'continuous', 'standard', TRUE,
  'ECCC PROGNOS station forecasts written to continuous.forecasts.',
  'updateECCCPrognos'
)
ON CONFLICT (source_fx, data_domain) DO UPDATE
SET forecast_update_fx = EXCLUDED.forecast_update_fx
WHERE capabilities.forecast_update_fx IS DISTINCT FROM EXCLUDED.forecast_update_fx;
