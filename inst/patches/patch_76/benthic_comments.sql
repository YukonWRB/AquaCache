-- Database descriptions for the final benthic schema.

COMMENT ON TABLE discrete.benthic_sample_effort IS
  'Field collection protocol, habitat and effort for one discrete benthic sample. The sample record identifies the collection gear.';
COMMENT ON COLUMN discrete.benthic_sample_effort.sample_id IS
  'Discrete sample collected in the field. A sample can have one effort record.';
COMMENT ON COLUMN discrete.benthic_sample_effort.protocol_method_id IS
  'Collection protocol selected from discrete.protocols_methods.';
COMMENT ON COLUMN discrete.benthic_sample_effort.protocol_version IS
  'Version or edition of the collection protocol used for this sample.';
COMMENT ON COLUMN discrete.benthic_sample_effort.sampled_habitat IS
  'Habitat sampled, such as riffle, pool or estuarine sediment, as reported by the field team.';
COMMENT ON COLUMN discrete.benthic_sample_effort.sampled_area_m2 IS
  'Actual area sampled in square metres. For pooled grabs, enter the total area represented by the composite.';
COMMENT ON COLUMN discrete.benthic_sample_effort.sampling_duration_s IS
  'Actual active collection effort in seconds, such as kick or sweep time.';
COMMENT ON COLUMN discrete.benthic_sample_effort.field_mesh_um IS
  'Field collection mesh opening in micrometres. Record the lab sieve separately on the processing portion.';
COMMENT ON COLUMN discrete.benthic_sample_effort.grab_count IS
  'Number of field grabs represented by the sample, including the components of a pooled grab.';

COMMENT ON TABLE discrete.benthic_taxon_ranks IS
  'Controlled rank catalogue for formal taxonomy and operational identification groups.';
COMMENT ON COLUMN discrete.benthic_taxon_ranks.taxon_rank_id IS
  'Stable database-generated identifier used by taxa and reporting resolutions.';
COMMENT ON COLUMN discrete.benthic_taxon_ranks.taxon_rank IS
  'Unique lower-case rank name, such as family, species group or complex. The integer ID keeps references stable when the name changes.';

COMMENT ON TABLE discrete.benthic_taxa IS
  'Benthic taxonomic catalogue. Includes formal taxa and operational identification groups. Intermediate ranks may be omitted.';
COMMENT ON COLUMN discrete.benthic_taxa.taxon_id IS
  'Stable database-generated identifier for the taxon or identification group.';
COMMENT ON COLUMN discrete.benthic_taxa.parent_taxon_id IS
  'Closest parent recorded in this catalogue. NULL indicates a root.';
COMMENT ON COLUMN discrete.benthic_taxa.taxon_name IS
  'Catalogue name for the taxon or group. Raw observations preserve the label supplied by the lab separately.';
COMMENT ON COLUMN discrete.benthic_taxa.taxon_rank_id IS
  'Rank of the catalogue entry, referencing discrete.benthic_taxon_ranks.';
COMMENT ON COLUMN discrete.benthic_taxa.itis_tsn IS
  'Optional ITIS Taxonomic Serial Number verified at catalogue import. Lab-defined or unresolved groups may leave it blank. Preserve lab-specific identifiers on the reported observation.';

COMMENT ON TABLE discrete.benthic_analyses IS
  'One routine or quality-control lab result set for a discrete benthic sample. Record a correction as a new analysis linked to its predecessor.';
COMMENT ON COLUMN discrete.benthic_analyses.analysis_id IS
  'Stable database-generated identifier for this analysis and its processing portions, counts and reports.';
COMMENT ON COLUMN discrete.benthic_analyses.sample_id IS
  'Physical sample analyzed, referencing discrete.samples.';
COMMENT ON COLUMN discrete.benthic_analyses.lab_id IS
  'Laboratory responsible for the analysis, when identified.';
COMMENT ON COLUMN discrete.benthic_analyses.lab_sample_no IS
  'Sample identifier assigned by the laboratory, such as a CC number.';
COMMENT ON COLUMN discrete.benthic_analyses.lab_report_no IS
  'Reference number supplied for the laboratory report.';
COMMENT ON COLUMN discrete.benthic_analyses.taxonomist IS
  'Name of the analyst or taxonomist as supplied by the laboratory.';
COMMENT ON COLUMN discrete.benthic_analyses.analysis_datetime IS
  'Date and time the lab analyzed the sample, when known.';
COMMENT ON COLUMN discrete.benthic_analyses.reported_sample_label IS
  'Sample or site label as supplied in the source report. This can identify a sample before its monitoring location is matched.';
COMMENT ON COLUMN discrete.benthic_analyses.reported_collection_date IS
  'Collection date as supplied by the lab. This preserves date-only reporting independently of the sample timestamp.';
COMMENT ON COLUMN discrete.benthic_analyses.import_run_id IS
  'Optional import record with the source workbook and mapping. The workbook is also attached through discrete.sample_documents.';
COMMENT ON COLUMN discrete.benthic_analyses.source_sample_key IS
  'Optional identifier of the analysis block in the source import, such as a lab sample number and sheet.';
COMMENT ON COLUMN discrete.benthic_analyses.supersedes_analysis_id IS
  'Earlier version of the same analysis for the same sample and analysis kind.';
COMMENT ON COLUMN discrete.benthic_analyses.analysis_kind IS
  'Workflow category for routine analysis, QC recount, QC re-sort or QC identification.';
COMMENT ON COLUMN discrete.benthic_analyses.review_of_analysis_id IS
  'Earlier analysis checked by this QC result set. Review and replacement are distinct relationships.';
COMMENT ON COLUMN discrete.benthic_analyses.release_status IS
  'Draft or released status. Draft access follows the benthic analysis review policy and parent sample access.';
COMMENT ON COLUMN discrete.benthic_analyses.note IS
  'Additional lab, import or review context for this analysis.';
COMMENT ON COLUMN discrete.benthic_analyses.analysis_kind_key IS
  'Generated workflow key used to require a correction and its predecessor to have the same analysis kind.';
COMMENT ON COLUMN discrete.benthic_analyses.is_released IS
  'Generated flag used to verify whether an analysis is released.';
COMMENT ON COLUMN discrete.benthic_analyses.requires_released_predecessor IS
  'Generated flag set to true for a released correction. The foreign key requires its predecessor to be released.';

COMMENT ON TABLE discrete.benthic_count_portions IS
  'Material and effort represented by one set of observed counts. A single analysis may have separate sieve fractions, subsamples or targeted searches.';
COMMENT ON COLUMN discrete.benthic_count_portions.analysis_id IS
  'Benthic analysis that produced the processing portion.';
COMMENT ON COLUMN discrete.benthic_count_portions.portion_no IS
  'Positive portion number within the analysis. Portion 1 is created with each new analysis.';
COMMENT ON COLUMN discrete.benthic_count_portions.parent_portion_no IS
  'Earlier portion from which this portion was taken. Parent and child counts may overlap.';
COMMENT ON COLUMN discrete.benthic_count_portions.portion_kind IS
  'Processing scope, such as whole sample, sieve fraction, subsample or supplemental search.';
COMMENT ON COLUMN discrete.benthic_count_portions.portion_label IS
  'Lab-supplied identifier or description of this portion.';
COMMENT ON COLUMN discrete.benthic_count_portions.fraction_processed IS
  'Lab-reported fraction of the original sample or parent portion, on a scale from 0 to 1. The amounts can be used to calculate an unrounded fraction.';
COMMENT ON COLUMN discrete.benthic_count_portions.fraction_basis IS
  'Basis for the processed fraction, such as mass, volume, tray cells or organisms.';
COMMENT ON COLUMN discrete.benthic_count_portions.amount_processed IS
  'Numerator for the processed fraction, in the same units as the available amount.';
COMMENT ON COLUMN discrete.benthic_count_portions.amount_available IS
  'Denominator for the processed fraction, based on the original sample or parent portion as applicable.';
COMMENT ON COLUMN discrete.benthic_count_portions.amount_unit_id IS
  'Unit shared by the processed and available amounts. Counts of cells or organisms can use implicit count units.';
COMMENT ON COLUMN discrete.benthic_count_portions.target_count IS
  'Target number of organisms for a fixed-count sort.';
COMMENT ON COLUMN discrete.benthic_count_portions.subsampling_method IS
  'Subsampling procedure as described by the lab, when supplied.';
COMMENT ON COLUMN discrete.benthic_count_portions.sieve_size_um IS
  'Lab sieve opening in micrometres for this portion.';

COMMENT ON TABLE discrete.benthic_taxon_counts IS
  'Individuals observed in one processing portion. The lab identification is preserved alongside an optional catalogue match.';
COMMENT ON COLUMN discrete.benthic_taxon_counts.taxon_count_id IS
  'Stable database-generated identifier for this observed count row.';
COMMENT ON COLUMN discrete.benthic_taxon_counts.analysis_id IS
  'Benthic analysis that produced the observed count.';
COMMENT ON COLUMN discrete.benthic_taxon_counts.portion_no IS
  'Processing portion within the analysis that produced this count.';
COMMENT ON COLUMN discrete.benthic_taxon_counts.taxon_id IS
  'Catalogue match at the reported identification level. NULL preserves unmatched labels and catch-all groups.';
COMMENT ON COLUMN discrete.benthic_taxon_counts.reported_taxon_name IS
  'Identification label as supplied by the lab, including informal groups or catch-all labels.';
COMMENT ON COLUMN discrete.benthic_taxon_counts.reported_taxon_code IS
  'Original lab code or identifier for the reported taxon or group.';
COMMENT ON COLUMN discrete.benthic_taxon_counts.observed_count IS
  'Integer number of individuals observed in this portion. Zero is an explicit observation.';
COMMENT ON COLUMN discrete.benthic_taxon_counts.life_stage IS
  'Life stage or maturity label as supplied by the laboratory.';
COMMENT ON COLUMN discrete.benthic_taxon_counts.lab_flag IS
  'Laboratory qualifier as supplied, such as ND for a non-distinct taxon.';
COMMENT ON COLUMN discrete.benthic_taxon_counts.source_sheet IS
  'Name of the workbook sheet from which the count was read.';
COMMENT ON COLUMN discrete.benthic_taxon_counts.source_row_number IS
  'One-based row number in the source workbook or other tabular source.';
COMMENT ON COLUMN discrete.benthic_taxon_counts.source_column_number IS
  'One-based column number when the observation comes from a specific source cell.';

COMMENT ON TABLE discrete.benthic_reporting_resolutions IS
  'Controlled reporting resolutions for figures published by the lab.';
COMMENT ON COLUMN discrete.benthic_reporting_resolutions.reporting_resolution_id IS
  'Stable database-generated identifier used by lab-reported counts.';
COMMENT ON COLUMN discrete.benthic_reporting_resolutions.reporting_resolution IS
  'Unique resolution name or code, such as as identified or family. Editing it preserves links to existing reported counts.';
COMMENT ON COLUMN discrete.benthic_reporting_resolutions.target_taxon_rank_id IS
  'Nominal target rank, when applicable. An individual identification may be at a broader rank. NULL supports as-identified or mixed-rank reporting.';

COMMENT ON TABLE discrete.benthic_reported_counts IS
  'Lab-reported figures on the lab reporting basis, including whole-sample estimates and subtotals.';
COMMENT ON COLUMN discrete.benthic_reported_counts.reported_count_id IS
  'Stable database-generated identifier for this lab-reported figure.';
COMMENT ON COLUMN discrete.benthic_reported_counts.analysis_id IS
  'Benthic analysis to which this report figure applies.';
COMMENT ON COLUMN discrete.benthic_reported_counts.taxon_id IS
  'Catalogue match for a taxon-specific report figure, when resolved. Subtotals use NULL.';
COMMENT ON COLUMN discrete.benthic_reported_counts.reported_label IS
  'Taxon name, group label or subtotal caption as supplied in the lab report.';
COMMENT ON COLUMN discrete.benthic_reported_counts.reported_count IS
  'Numeric figure supplied by the lab. Estimated whole-sample counts may be fractional.';
COMMENT ON COLUMN discrete.benthic_reported_counts.reporting_resolution_id IS
  'Reporting resolution used for this figure, referencing discrete.benthic_reporting_resolutions when known.';
COMMENT ON COLUMN discrete.benthic_reported_counts.included_in_report_total IS
  'Whether the lab included this row in its main total. NULL indicates the report did not state this.';
COMMENT ON COLUMN discrete.benthic_reported_counts.is_subtotal IS
  'True for a reported subtotal or total that already includes other counts.';
COMMENT ON COLUMN discrete.benthic_reported_counts.source_sheet IS
  'Name of the workbook sheet holding the reported figure.';
COMMENT ON COLUMN discrete.benthic_reported_counts.source_row_number IS
  'One-based row number of the figure in the source.';
COMMENT ON COLUMN discrete.benthic_reported_counts.source_column_number IS
  'One-based column number of the figure in the source.';

COMMENT ON VIEW discrete.benthic_current_analyses IS
  'Released routine analyses without a released replacement, subject to sample and analysis access. Draft corrections and QC checks remain available in the analyses table.';

COMMENT ON VIEW discrete.benthic_taxon_totals IS
  'Observed counts at linked taxa and their ancestors within each portion of a current analysis, including explicit zeros. Ancestor and descendant totals overlap.';
COMMENT ON COLUMN discrete.benthic_taxon_totals.analysis_id IS
  'Current routine analysis that produced the observed counts.';
COMMENT ON COLUMN discrete.benthic_taxon_totals.portion_no IS
  'Processing portion within the analysis. Different portions can have different counting bases.';
COMMENT ON COLUMN discrete.benthic_taxon_totals.taxon_id IS
  'Catalogue taxon at which the observed counts are summarized.';
COMMENT ON COLUMN discrete.benthic_taxon_totals.direct_observed_count IS
  'Observed individuals assigned directly to this taxon, with zero for a taxon represented only by descendants.';
COMMENT ON COLUMN discrete.benthic_taxon_totals.total_observed_count IS
  'Sum of observed individuals assigned to this taxon or its descendants within the same portion.';

COMMENT ON VIEW discrete.benthic_analysis_review IS
  'One row per benthic analysis visible to the caller, with processing and count-row summaries and the accessible source attachment.';
COMMENT ON COLUMN discrete.benthic_analysis_review.analysis_id IS
  'Benthic analysis represented by this row.';
COMMENT ON COLUMN discrete.benthic_analysis_review.sample_id IS
  'Discrete field sample analyzed.';
COMMENT ON COLUMN discrete.benthic_analysis_review.reported_sample_label IS
  'Sample or site label as supplied in the lab report.';
COMMENT ON COLUMN discrete.benthic_analysis_review.reported_collection_date IS
  'Collection date as supplied in the lab report, at calendar-date precision.';
COMMENT ON COLUMN discrete.benthic_analysis_review.location_id IS
  'AquaCache monitoring location associated with the sample. NULL indicates an unresolved or unassigned location.';
COMMENT ON COLUMN discrete.benthic_analysis_review.lab_sample_no IS
  'Laboratory identifier for this physical sample.';
COMMENT ON COLUMN discrete.benthic_analysis_review.analysis_kind IS
  'Routine or quality-control workflow category.';
COMMENT ON COLUMN discrete.benthic_analysis_review.release_status IS
  'Draft or released state of the analysis.';
COMMENT ON COLUMN discrete.benthic_analysis_review.is_current IS
  'True for a released routine analysis with no released replacement.';
COMMENT ON COLUMN discrete.benthic_analysis_review.supersedes_analysis_id IS
  'Earlier analysis replaced by this correction when released.';
COMMENT ON COLUMN discrete.benthic_analysis_review.review_of_analysis_id IS
  'Earlier analysis checked by this QC result set.';
COMMENT ON COLUMN discrete.benthic_analysis_review.import_run_id IS
  'Upload and mapping record associated with this analysis, when available.';
COMMENT ON COLUMN discrete.benthic_analysis_review.source_document_id IS
  'Original import document ID when the document is attached to the sample and the caller can read it.';
COMMENT ON COLUMN discrete.benthic_analysis_review.source_document_name IS
  'Name of the accessible original import document.';
COMMENT ON COLUMN discrete.benthic_analysis_review.portion_count IS
  'Number of lab processing portions in this analysis.';
COMMENT ON COLUMN discrete.benthic_analysis_review.single_portion_fraction_processed IS
  'Lab-reported fraction processed when the analysis has exactly one portion.';
COMMENT ON COLUMN discrete.benthic_analysis_review.single_portion_sieve_size_um IS
  'Lab sieve opening in micrometres when the analysis has exactly one portion.';
COMMENT ON COLUMN discrete.benthic_analysis_review.observed_row_count IS
  'Number of observed-count rows across portions. This is a record count.';
COMMENT ON COLUMN discrete.benthic_analysis_review.reported_row_count IS
  'Number of lab-reported figures, including any stored subtotals.';


-- Current analyses projects named columns from the analyses table.
DO $current_analysis_comments$
DECLARE
  field record;
BEGIN
  FOR field IN
    SELECT v.attname, pg_catalog.col_description(a.attrelid, a.attnum) AS description
    FROM pg_catalog.pg_attribute v
    JOIN pg_catalog.pg_attribute a ON a.attname = v.attname
    WHERE v.attrelid = 'discrete.benthic_current_analyses'::regclass
      AND a.attrelid = 'discrete.benthic_analyses'::regclass
      AND v.attnum > 0 AND NOT v.attisdropped AND a.attnum > 0 AND NOT a.attisdropped
  LOOP
    EXECUTE format('COMMENT ON COLUMN discrete.benthic_current_analyses.%I IS %L',
      field.attname, field.description);
  END LOOP;
END;
$current_analysis_comments$;
