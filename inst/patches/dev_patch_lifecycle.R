# Patch 72: station asset lifecycle metadata.
# Adds the columns and tables needed to hold station/asset lifecycle metadata
# (as kept in the WSS "Station Metadata Asset Lifecycle Management" workbook):
#  - instruments.instruments: free-text note, purchase reference, optional serial_no
#    (construction and power assets such as towers or solar panels often have none)
#  - instruments.instrument_costs: itemized cost lines per instrument
#  - instruments.instrument_documents: links instruments to files.documents
#  - instruments.instrument_models: make/type links and model catalogue specs
#  - public.locations_metadata_instruments: activation interval/window (power budgets)
#  - public.locations_metadata_instrument_timeseries: standing correction method
#  - continuous.transmission_timeseries_mappings: publish-direct flag and rationale
#  - public.locations: date established/discontinued, major/sub drainage
#  - public.location_associations: links between stations, including external ones
#  - instruments.instrument_types: generic asset types (antenna, battery, structure...)
patch_number <- 72L
if (DBI::dbGetQuery(con, "SELECT SESSION_USER")$session_user != "postgres") {
  stop("Patch 72 requires a postgres connection.")
}
if (dbTransCheck(con)) {
  stop("Finish the current transaction before applying Patch 72.")
}
last_patch <- DBI::dbGetQuery(
  con,
  "SELECT version FROM information.version_info WHERE item = 'Last patch number'"
)$version
if (length(last_patch) != 1L || last_patch != "71") {
  stop("Patch 72 must be applied to a database at Patch 71.")
}
required <- DBI::dbGetQuery(
  con,
  "SELECT
     to_regclass('instruments.instruments') IS NOT NULL AS has_instruments,
     to_regclass('instruments.instrument_models') IS NOT NULL AS has_models,
     to_regclass('instruments.suppliers') IS NOT NULL AS has_suppliers,
     to_regclass('files.documents') IS NOT NULL AS has_documents,
     to_regclass('public.locations_metadata_instrument_timeseries') IS NOT NULL AS has_deployment_timeseries,
     to_regclass('continuous.transmission_timeseries_mappings') IS NOT NULL AS has_transmission_mappings,
     to_regclass('audit.table_registry') IS NOT NULL AS has_audit_registry,
     to_regprocedure('audit.if_modified_func()') IS NOT NULL AS has_audit_function"
)
if (!all(unlist(required[1, ], use.names = FALSE))) {
  stop(
    "Patch 72 requires the instruments, files, deployment metadata, transmission and audit schema from earlier patches."
  )
}

# Copy table (and identity sequence) privileges from an existing sibling table,
# so new tables get the same role grants as the tables they sit beside.
copy_grants <- function(from_table, to_table, to_sequence = NULL) {
  grants <- DBI::dbGetQuery(
    con,
    "SELECT CASE WHEN acl.grantee = 0 THEN 'PUBLIC'
                 ELSE quote_ident(pg_get_userbyid(acl.grantee)) END AS grantee,
            acl.privilege_type, acl.is_grantable
     FROM pg_class c, LATERAL aclexplode(c.relacl) acl
     WHERE c.oid = to_regclass($1)
       AND acl.grantee <> c.relowner",
    params = list(from_table)
  )
  for (i in seq_len(nrow(grants))) {
    DBI::dbExecute(
      con,
      paste0(
        "GRANT ", grants$privilege_type[[i]], " ON TABLE ", to_table,
        " TO ", grants$grantee[[i]],
        if (grants$is_grantable[[i]]) " WITH GRANT OPTION" else ""
      )
    )
  }
  if (!is.null(to_sequence)) {
    writers <- unique(grants$grantee[grants$privilege_type == "INSERT"])
    for (grantee in writers) {
      DBI::dbExecute(
        con,
        paste0("GRANT USAGE, SELECT ON SEQUENCE ", to_sequence, " TO ", grantee)
      )
    }
  }
}

# Standard modified / modified_by / audit triggers used across the schema.
add_standard_triggers <- function(schema, table) {
  qualified <- paste0(schema, ".", table)
  DBI::dbExecute(
    con,
    paste0(
      "CREATE TRIGGER update_modify_time BEFORE UPDATE ON ", qualified,
      " FOR EACH ROW EXECUTE FUNCTION public.update_modified()"
    )
  )
  DBI::dbExecute(
    con,
    paste0(
      "CREATE TRIGGER trg_user_audit BEFORE UPDATE ON ", qualified,
      " FOR EACH ROW EXECUTE FUNCTION public.user_modified()"
    )
  )
  DBI::dbExecute(
    con,
    paste0(
      "CREATE TRIGGER audit_", table, "_trigger AFTER INSERT OR UPDATE OR DELETE ON ",
      qualified, " FOR EACH ROW EXECUTE FUNCTION audit.if_modified_func()"
    )
  )
}

active <- dbTransBegin(con)
tryCatch(
  {
    # --- instruments.instruments ------------------------------------------
    DBI::dbExecute(
      con,
      "ALTER TABLE instruments.instruments
         ADD COLUMN note TEXT,
         ADD COLUMN purchase_reference TEXT,
         ALTER COLUMN serial_no DROP NOT NULL"
    )
    DBI::dbExecute(
      con,
      "COMMENT ON COLUMN instruments.instruments.note IS
       'Free-text notes about this physical instrument or asset (purchase caveats, provenance, condition). Deployment-specific notes belong in public.locations_metadata_instruments.note.'"
    )
    DBI::dbExecute(
      con,
      "COMMENT ON COLUMN instruments.instruments.purchase_reference IS
       'Purchase order number, invoice number, or path to the purchase records folder. Use instruments.instrument_documents when the document itself is stored in files.documents.'"
    )
    DBI::dbExecute(
      con,
      "COMMENT ON COLUMN instruments.instruments.serial_no IS
       'Manufacturer serial number. Unique when present; NULL for assets without one (e.g. towers, standpipes, solar panels).'"
    )

    # --- instruments.instrument_costs -------------------------------------
    DBI::dbExecute(
      con,
      "CREATE TABLE instruments.instrument_costs (
         cost_id INTEGER GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY,
         instrument_id INTEGER NOT NULL
           REFERENCES instruments.instruments(instrument_id)
           ON UPDATE CASCADE ON DELETE CASCADE,
         description TEXT,
         amount NUMERIC NOT NULL,
         cost_date DATE,
         supplier_id INTEGER
           REFERENCES instruments.suppliers(supplier_id)
           ON UPDATE CASCADE ON DELETE SET NULL,
         note TEXT,
         created_by TEXT NOT NULL DEFAULT CURRENT_USER,
         modified_by TEXT,
         created TIMESTAMPTZ DEFAULT CURRENT_TIMESTAMP,
         modified TIMESTAMPTZ
       )"
    )
    DBI::dbExecute(
      con,
      "CREATE INDEX instrument_costs_instrument_id_idx
         ON instruments.instrument_costs (instrument_id)"
    )
    DBI::dbExecute(
      con,
      "COMMENT ON TABLE instruments.instrument_costs IS
       'Itemized costs for an instrument or asset (base unit, mounts, cables, shipping, taxes). instruments.purchase_price remains the headline total; these rows are the breakdown.'"
    )
    DBI::dbExecute(
      con,
      "COMMENT ON COLUMN instruments.instrument_costs.description IS
       'What the line item is, e.g. ''base unit'', ''aimable mount'', ''shipping''.'"
    )
    DBI::dbExecute(
      con,
      "COMMENT ON COLUMN instruments.instrument_costs.amount IS
       'Cost of the line item in CAD.'"
    )
    DBI::dbExecute(
      con,
      "COMMENT ON COLUMN instruments.instrument_costs.cost_date IS
       'Invoice or quote date for this line item.'"
    )

    # --- instruments.instrument_documents ---------------------------------
    DBI::dbExecute(
      con,
      "CREATE TABLE instruments.instrument_documents (
         instrument_id INTEGER NOT NULL
           REFERENCES instruments.instruments(instrument_id)
           ON UPDATE CASCADE ON DELETE CASCADE,
         document_id INTEGER NOT NULL
           REFERENCES files.documents(document_id)
           ON UPDATE CASCADE ON DELETE CASCADE,
         role TEXT,
         created_by TEXT NOT NULL DEFAULT CURRENT_USER,
         modified_by TEXT,
         created TIMESTAMPTZ DEFAULT CURRENT_TIMESTAMP,
         modified TIMESTAMPTZ,
         PRIMARY KEY (instrument_id, document_id)
       )"
    )
    DBI::dbExecute(
      con,
      "CREATE INDEX instrument_documents_document_id_idx
         ON instruments.instrument_documents (document_id)"
    )
    DBI::dbExecute(
      con,
      "COMMENT ON TABLE instruments.instrument_documents IS
       'Associative table linking instruments to documents in files.documents (purchase orders, quotes, invoices, manuals, calibration certificates).'"
    )
    DBI::dbExecute(
      con,
      "COMMENT ON COLUMN instruments.instrument_documents.role IS
       'How the document relates to the instrument, e.g. ''purchase order'', ''quote'', ''manual''.'"
    )

    # --- instruments.instrument_models (model catalogue) ------------------
    DBI::dbExecute(
      con,
      "ALTER TABLE instruments.instrument_models
         ADD COLUMN make_id INTEGER
           REFERENCES instruments.instrument_makes(make_id)
           ON UPDATE CASCADE ON DELETE RESTRICT,
         ADD COLUMN type_id INTEGER
           REFERENCES instruments.instrument_types(type_id)
           ON UPDATE CASCADE ON DELETE RESTRICT,
         ADD COLUMN current_firmware_version TEXT,
         ADD COLUMN list_price NUMERIC,
         ADD COLUMN list_price_date DATE,
         ADD COLUMN expected_life_years NUMERIC,
         ADD COLUMN calibration_requirements TEXT,
         ADD COLUMN power_active_max_ma NUMERIC,
         ADD COLUMN power_quiescent_max_ma NUMERIC,
         ADD COLUMN default_record_interval_seconds NUMERIC,
         ADD COLUMN default_activation_interval_seconds NUMERIC,
         ADD COLUMN default_activation_window_seconds NUMERIC,
         ADD CONSTRAINT instrument_models_positive_specs CHECK (
           (list_price IS NULL OR list_price >= 0) AND
           (expected_life_years IS NULL OR expected_life_years > 0) AND
           (power_active_max_ma IS NULL OR power_active_max_ma >= 0) AND
           (power_quiescent_max_ma IS NULL OR power_quiescent_max_ma >= 0) AND
           (default_record_interval_seconds IS NULL OR default_record_interval_seconds > 0) AND
           (default_activation_interval_seconds IS NULL OR default_activation_interval_seconds > 0) AND
           (default_activation_window_seconds IS NULL OR default_activation_window_seconds > 0)
         )"
    )
    model_comments <- c(
      make_id = "References instruments.instrument_makes(make_id). Nullable for existing rows; instruments.instruments.make remains authoritative per unit.",
      type_id = "References instruments.instrument_types(type_id). Default type for new instruments of this model.",
      current_firmware_version = "Latest firmware version known for this model. Compare with instruments.instruments.firmware_version to find out-of-date units.",
      list_price = "Most recent known unit price in CAD.",
      list_price_date = "Date of list_price (quote or invoice date).",
      expected_life_years = "Expected service life in years; used to suggest instruments.instruments.date_end_of_life.",
      calibration_requirements = "Manufacturer or program calibration requirements (interval, method).",
      power_active_max_ma = "Maximum current draw while active, in mA (manufacturer specification).",
      power_quiescent_max_ma = "Maximum quiescent (sleep) current draw, in mA (manufacturer specification).",
      default_record_interval_seconds = "Typical recording interval for this model, in seconds.",
      default_activation_interval_seconds = "Typical time between activations (power-ups) for this model, in seconds. Used for power budgets.",
      default_activation_window_seconds = "Typical time the instrument stays active per activation, in seconds. Used for power budgets."
    )
    for (column in names(model_comments)) {
      DBI::dbExecute(
        con,
        paste0(
          "COMMENT ON COLUMN instruments.instrument_models.", column, " IS ",
          DBI::dbQuoteString(con, model_comments[[column]])
        )
      )
    }

    # --- instruments.instrument_types: generic asset types ----------------
    DBI::dbExecute(
      con,
      "INSERT INTO instruments.instrument_types (type, description)
       SELECT v.type, v.description
       FROM (VALUES
         ('Antenna', 'GOES, GPS, cellular or radio antenna used in a telemetry setup.'),
         ('Battery', 'Station battery or battery bank.'),
         ('Solar panel', 'Photovoltaic panel used to charge station batteries.'),
         ('Charge controller', 'Solar/battery charge regulator.'),
         ('Enclosure', 'Logger, battery or equipment enclosure, gauge house or shelter.'),
         ('Structure', 'Tower, tripod and mast, standpipe, support stand, stilling well or staff gauge.'),
         ('Snow pillow', 'Snow pillow bladder and hardware, paired with a pressure transducer.'),
         ('Pump', 'Bilge or circulation pump, e.g. for standpipe antifreeze mixing.'),
         ('Camera', 'Trail or timelapse camera used for validation imagery.')
       ) AS v(type, description)
       WHERE NOT EXISTS (
         SELECT 1 FROM instruments.instrument_types t
         WHERE lower(t.type) = lower(v.type)
       )"
    )

    # --- public.locations_metadata_instruments ----------------------------
    DBI::dbExecute(
      con,
      "ALTER TABLE public.locations_metadata_instruments
         ADD COLUMN activation_interval_seconds NUMERIC,
         ADD COLUMN activation_window_seconds NUMERIC,
         ADD CONSTRAINT locations_metadata_instruments_activation_positive CHECK (
           (activation_interval_seconds IS NULL OR activation_interval_seconds > 0) AND
           (activation_window_seconds IS NULL OR activation_window_seconds > 0)
         )"
    )
    DBI::dbExecute(
      con,
      "COMMENT ON COLUMN public.locations_metadata_instruments.activation_interval_seconds IS
       'Time between activations (power-ups) of the instrument in this deployment, in seconds. NULL for always-on instruments (note ''constant'' in record_notes).'"
    )
    DBI::dbExecute(
      con,
      "COMMENT ON COLUMN public.locations_metadata_instruments.activation_window_seconds IS
       'How long the instrument stays powered per activation in this deployment, in seconds.'"
    )

    # --- public.locations_metadata_instrument_timeseries ------------------
    DBI::dbExecute(
      con,
      "ALTER TABLE public.locations_metadata_instrument_timeseries
         ADD COLUMN correction_method TEXT"
    )
    DBI::dbExecute(
      con,
      "COMMENT ON COLUMN public.locations_metadata_instrument_timeseries.correction_method IS
       'Standing correction applied to data from this deployment for this timeseries (automated formula and/or recurring manual corrections), e.g. ''offset/drift correction to field readings''.'"
    )

    # --- continuous.transmission_timeseries_mappings ----------------------
    DBI::dbExecute(
      con,
      "ALTER TABLE continuous.transmission_timeseries_mappings
         ADD COLUMN publish_direct BOOLEAN,
         ADD COLUMN publish_direct_note TEXT"
    )
    DBI::dbExecute(
      con,
      "COMMENT ON COLUMN continuous.transmission_timeseries_mappings.publish_direct IS
       'Whether values from this transmitted field may be published as received, without correction. NULL = not assessed.'"
    )
    DBI::dbExecute(
      con,
      "COMMENT ON COLUMN continuous.transmission_timeseries_mappings.publish_direct_note IS
       'Rationale for publish_direct, e.g. ''corrected before publication'', ''internal use''.'"
    )

    # --- public.locations -------------------------------------------------
    DBI::dbExecute(
      con,
      "ALTER TABLE public.locations
         ADD COLUMN date_established DATE,
         ADD COLUMN date_discontinued DATE,
         ADD COLUMN major_drainage TEXT,
         ADD COLUMN sub_drainage TEXT,
         ADD CONSTRAINT locations_established_before_discontinued CHECK (
           date_established IS NULL OR date_discontinued IS NULL OR
           date_established <= date_discontinued
         )"
    )
    location_comments <- c(
      date_established = "Date the monitoring station was established at this location.",
      date_discontinued = "Date the station was decommissioned. NULL while operating.",
      major_drainage = "Major drainage basin, e.g. 'Yukon', 'Arctic', 'Alsek'.",
      sub_drainage = "Sub-drainage within the major drainage, e.g. 'Southern Lakes', 'Pelly'."
    )
    for (column in names(location_comments)) {
      DBI::dbExecute(
        con,
        paste0(
          "COMMENT ON COLUMN public.locations.", column, " IS ",
          DBI::dbQuoteString(con, location_comments[[column]])
        )
      )
    }

    # --- public.location_associations -------------------------------------
    DBI::dbExecute(
      con,
      "CREATE TABLE public.location_associations (
         association_id INTEGER GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY,
         location_id INTEGER NOT NULL
           REFERENCES public.locations(location_id)
           ON UPDATE CASCADE ON DELETE CASCADE,
         associated_location_id INTEGER
           REFERENCES public.locations(location_id)
           ON UPDATE CASCADE ON DELETE CASCADE,
         external_station_name TEXT,
         external_station_code TEXT,
         external_organization INTEGER
           REFERENCES public.organizations(organization_id)
           ON UPDATE CASCADE ON DELETE SET NULL,
         association_type TEXT,
         note TEXT,
         created_by TEXT NOT NULL DEFAULT CURRENT_USER,
         modified_by TEXT,
         created TIMESTAMPTZ DEFAULT CURRENT_TIMESTAMP,
         modified TIMESTAMPTZ,
         CONSTRAINT location_associations_target CHECK (
           associated_location_id IS NOT NULL OR
           external_station_name IS NOT NULL OR
           external_station_code IS NOT NULL
         ),
         CONSTRAINT location_associations_not_self CHECK (
           associated_location_id IS DISTINCT FROM location_id
         )
       )"
    )
    DBI::dbExecute(
      con,
      "CREATE INDEX location_associations_location_id_idx
         ON public.location_associations (location_id)"
    )
    DBI::dbExecute(
      con,
      "CREATE INDEX location_associations_associated_location_id_idx
         ON public.location_associations (associated_location_id)"
    )
    DBI::dbExecute(
      con,
      "COMMENT ON TABLE public.location_associations IS
       'Relationships between a location and another station: another AquaCache location (associated_location_id) or an external station (external_station_name/code), such as a co-located station operated by another agency or the historical location of a moved station.'"
    )
    DBI::dbExecute(
      con,
      "COMMENT ON COLUMN public.location_associations.association_type IS
       'Kind of relationship, e.g. ''co-located'', ''historical location'', ''paired station'', ''replaced by''.'"
    )

    # Same row-level security as other location child tables (e.g.
    # public.locations_projects): rows follow the visibility of the parent location.
    DBI::dbExecute(
      con,
      "ALTER TABLE public.location_associations ENABLE ROW LEVEL SECURITY"
    )
    parent_visible <- "((location_id IS NULL) OR (EXISTS (
         SELECT 1 FROM public.locations l
         WHERE l.location_id = location_associations.location_id
           AND ((l.share_with @> ARRAY['public_reader'::text])
             OR (EXISTS (
               SELECT 1 FROM unnest(l.share_with) r(role_name)
               WHERE pg_has_role(CURRENT_USER, (r.role_name)::name, 'member'::text)
             ))))))"
    policies <- c(
      "CREATE POLICY parent_visibility_allow_select ON public.location_associations
         FOR SELECT USING (true)",
      "CREATE POLICY parent_visibility_allow_insert ON public.location_associations
         FOR INSERT WITH CHECK (true)",
      "CREATE POLICY parent_visibility_allow_update ON public.location_associations
         FOR UPDATE USING (true) WITH CHECK (true)",
      "CREATE POLICY parent_visibility_allow_delete ON public.location_associations
         FOR DELETE USING (true)",
      paste0(
        "CREATE POLICY parent_visibility_restrict ON public.location_associations
           AS RESTRICTIVE FOR SELECT USING ", parent_visible
      ),
      paste0(
        "CREATE POLICY parent_visibility_restrict_insert ON public.location_associations
           AS RESTRICTIVE FOR INSERT WITH CHECK ", parent_visible
      ),
      paste0(
        "CREATE POLICY parent_visibility_restrict_update ON public.location_associations
           AS RESTRICTIVE FOR UPDATE USING ", parent_visible,
        " WITH CHECK ", parent_visible
      ),
      paste0(
        "CREATE POLICY parent_visibility_restrict_delete ON public.location_associations
           AS RESTRICTIVE FOR DELETE USING ", parent_visible
      )
    )
    for (policy in policies) {
      DBI::dbExecute(con, policy)
    }

    # --- Triggers, grants and audit registration for new tables -----------
    add_standard_triggers("instruments", "instrument_costs")
    add_standard_triggers("instruments", "instrument_documents")
    add_standard_triggers("public", "location_associations")

    copy_grants(
      "instruments.instruments",
      "instruments.instrument_costs",
      "instruments.instrument_costs_cost_id_seq"
    )
    copy_grants("instruments.instruments", "instruments.instrument_documents")
    copy_grants(
      "public.locations_projects",
      "public.location_associations",
      "public.location_associations_association_id_seq"
    )

    DBI::dbExecute(
      con,
      "INSERT INTO audit.table_registry (
         schema_name, table_name, capture_mode, rationale,
         history_started_at, updated_at
       ) VALUES
         ('instruments', 'instrument_costs',
          'generic_insert_update_delete',
          'Hand-entered asset cost line items; history shows who changed financial records.',
          clock_timestamp(), clock_timestamp()),
         ('instruments', 'instrument_documents',
          'generic_insert_update_delete',
          'Hand-entered links between instruments and documents.',
          clock_timestamp(), clock_timestamp()),
         ('public', 'location_associations',
          'generic_insert_update_delete',
          'Hand-entered relationships between stations.',
          clock_timestamp(), clock_timestamp())
       ON CONFLICT (schema_name, table_name) DO UPDATE
       SET capture_mode = EXCLUDED.capture_mode,
           rationale = EXCLUDED.rationale,
           updated_at = EXCLUDED.updated_at"
    )

    DBI::dbExecute(
      con,
      "UPDATE information.version_info SET version = $1 WHERE item = 'Last patch number'",
      params = list(as.character(patch_number))
    )
    DBI::dbExecute(
      con,
      "UPDATE information.version_info SET version = $1
      WHERE item = 'AquaCache R package used for last patch'",
      params = list(as.character(utils::packageVersion("AquaCache")))
    )
    DBI::dbExecute(con, "COMMIT")
    active <- FALSE
    message(
      "Patch 72 applied: station asset lifecycle metadata (instrument costs, documents, model catalogue, deployment power settings, location lifecycle and associations)."
    )
  },
  error = function(e) {
    if (isTRUE(active)) {
      try(DBI::dbExecute(con, "ROLLBACK"), silent = TRUE)
    }
    stop(e)
  }
)
