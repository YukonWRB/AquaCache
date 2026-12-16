# Patch 79 — location media defaults and stored derived parameters

## Location media

`location_media.sql` seeds optional suggestions in `public.location_types.default_media_id`.
For example, a water well suggests groundwater. Users can choose another medium.
The migration adds permafrost and ice (ex permafrost) as solids and moves
references from sediment, sub-surface to soil before removing the old entry.
Conflicting sample or time series identities roll back the entire patch.

## Stored derived parameters

Use the same parameter for the reported and computed values. A laboratory
or provider can label its own value `Calculated`. AquaCache assigns its own rows
the result type `aquacache` and the existing value type `Calculated`.
Resolve the ID by joining `discrete.result_types` on `result_type_id`.
The type is reserved for automatic calculations. Only these rows have a
nonempty `derived_from` array. Source synchronization distinguishes them
from lab and field results using the existing result type key. For manual entry and import mapping choices, use
`can_report` below. Keep all parameters in plot and report selectors.

Patch 79 rejects alternate spellings of `aquacache` that differ only in case
or surrounding whitespace. It protects the `Calculated` value type and the
exclusion codes `N` and `MISS` (grade) and `RR` (approval). Change the grade
or approval on the measurement to recalculate a sample. The patch stops if
required entries are missing or a conflicting origin already exists.
Upgrading an earlier installation of 79 assigns liquid to existing rules,
enables reported ratios and inorganic nitrogen, and adds either rule if the
earlier seed skipped it. The upgrade adds the extended ion suite and
reconciles historical results once after validating the full registry. A repeat
run on the current version makes no changes.

```sql
SELECT p.parameter_id, p.param_name, d.parameter_id IS NOT NULL AS has_calculation,
       coalesce(d.allow_reported, true) AS can_report, d.active, d.description AS calculation
FROM public.parameters p
LEFT JOIN discrete.derived_parameters d USING (parameter_id)
```

For plots and summaries, choose one origin per sample and chemical scope before
aggregating. Show both for quality review, labelled Reported and AquaCache.
The base table intentionally returns both rows. Scalar guidelines prefer the
visible AquaCache value within the matching scope. The guideline input helper
honours explicit result type preferences first. Same-origin ambiguity checks
still apply. Plot and report UI changes are separate work.

## Initial rules

The seed resolves names on each cluster. It preserves existing reported rows
and mappings for mixed parameters. For derived-only parameters it skips an
output with direct data or mappings, except for the EQWin mercury percentage.
The one-time migration deletes **all** results and import mappings for that
percentage alone, regardless of origin, then recalculates it from eligible
measurements. It records the retirement in `information.version_info` so
removing the definition later cannot cause a repeat cleanup.
Review migration warnings for missing
catalogue entries. The existing analytical uniqueness constraint already includes
`result_type_id` and remains intact. Allow for a results table lock and
historical backfill.

| Output | Inputs and rules |
| --- | --- |
| Percentage of Methyl Mercury in Total Mercury (1408, derived only) | 100 × methylmercury(1+) (1106) / mercury (1105). Both must be liquid, total fraction, and expressed on the same Hg mass basis. Missing inputs and zero denominators yield no result. |
| Nonylphenol, toxicity equivalents (new) | Nonylphenol (522) + 0.5 times each of 249, 523, 252, 251 and 250. Only the parent is required. An absent ethoxylate contributes zero. |
| Sum of cations (1149, mixed) | Dissolved calcium, magnesium, sodium and potassium converted to meq/L. |
| Sum of anions (1148, mixed) | Total alkalinity at fixed pH 4.5 as CaCO3 plus dissolved chloride, sulfate and nitrate as N converted to meq/L. |
| Ion balance (1255, mixed) | Signed percentage calculated as 100 × (cations − anions) / (cations + anions). A zero denominator yields no result. |
| Anion/cation ratio (15, mixed) | Sum of anions (1148) divided by sum of cations (1149). Both required. A zero denominator yields no result. |
| Nitrogen inorganic (1033, mixed) | Total ammonia (1031) + nitrate (1036) + nitrite (1037), all required in the same fraction and expressed as N. |
| Sum of cations, extended | Standard cation inputs plus eligible lithium, strontium, barium and ammonium. |
| Sum of anions, extended | Standard anion inputs plus eligible fluoride, bromide and nitrite. |
| Ion balance, extended | Signed percent balance using both extended sums. |
| Anion/cation ratio, extended | Extended anion sum divided by extended cation sum. |

IDs are from the dev catalogue on 2026-12-15. Nonylphenol inherits the parent
unit, **mg/L** on dev. Check the unit of any fixed guideline before using it.
The formula follows the supplied weights. It does not establish a regulatory
threshold or substitute a value for a non-detect.

## Major ion method

All four components of each sum are required. The anion rule uses alkalinity
as a proxy for carbonate species. It excludes individual carbonate targets
to avoid double counting. It accepts the catalogue's unqualified sulfate,
with either spelling, and requires nitrate expressed as nitrogen. The rules
are a major-ion approximation. A laboratory may include additional species
or handle censored results differently.

| Input in mg/L | Multiplier for meq/L |
| --- | ---: |
| Calcium | 0.04990 |
| Magnesium | 0.08226 |
| Sodium | 0.04350 |
| Potassium | 0.02558 |
| Alkalinity as CaCO3 | 0.01998 |
| Chloride | 0.02821 |
| Sulfate | 0.02082 |
| Nitrate as N | 0.07139 |

See the [USGS NWIS conversion tables](https://pubs.usgs.gov/of/2013/1054/pdf/OFR2013-1054_NWIS_ver5.pdf#page=703),
[USGS nitrate conversion](https://pubs.usgs.gov/pp/1422d/report.pdf#page=10)
and [USGS charge balance calculation](https://pubs.usgs.gov/of/2002/0383/report.pdf#page=14).
The specific set of required ions and fixed endpoint are AquaCache defaults.

For the ratio and balance, `same_origin` requires two AquaCache sums or two
reported sums from the same sample. Prefer the AquaCache pair. With only
one automatic sum, use the complete reported pair if available. Otherwise
leave the diagnostic absent. Two reported results can come from different
providers, so inspect source IDs when comparing laboratory methods.

## Extended ion method

Use the standard suite for comparisons across a fixed set of constituents.
The four extended parameters are exclusively calculated. Each sum starts
with a copy of the standard input definitions at installation. Later edits
to either suite are independent. The extended diagnostics use only extended
sums, never laboratory sums. Missing standard components still suppress the
corresponding extended sum. Without extra measurements the two calculated
suites can be numerically identical. Keep their series separate in reports.

| Optional input in mg/L | Fraction and reporting basis | Multiplier for meq/L |
| --- | --- | ---: |
| Lithium | Dissolved | 0.14409 |
| Strontium | Dissolved | 0.02283 |
| Barium | Dissolved | 0.01456 |
| Ammonium (NH4+) | Dissolved as N | 0.07139 |
| Fluoride | Dissolved | 0.05264 |
| Bromide | No fraction in the current catalogue, dissolved if fraction-enabled | 0.01252 |
| Nitrite | Dissolved as N | 0.07139 |

Multipliers use absolute charge divided by molar mass on the reporting
basis ([CIAAW atomic weights](https://www.ciaaw.org/atomic_weights4.htm)).
Combined ammonia/ammonium cannot establish the ionic fraction. Unspeciated
iron and manganese do not establish oxidation state. Alkalinity already
accounts for contributions from carbonate species.

The seven extra inputs set `required=false` and `omit_unusable=true`.
The engine omits censored, rejected and otherwise unusable optional rows
before resolving duplicates. It assigns no substitute concentration.
Inspect `derived_from` for actual coverage. Ambiguous eligible replicates
still follow the rule's duplicate policy. A missing optional species in the
database catalogue skips installation of the extended suite with a warning.

## Matrix selection and repeated measurements

Administrators select one or more rows in `discrete.derived_parameter_matrices`
for each active definition. Each row pairs a parameter ID with an allowed
matrix state ID. The seed enables liquid only. Weighted sums and ratios can
use other matrices if all parameters have compatible units in each selected
matrix. The ion sum and ion balance methods require liquid. Each calculation
uses one matrix at a time and writes that matrix to the output. Removing a
matrix removes its generated results. Deactivate a rule before removing its
last matrix.

Set `discrete.derived_parameters.duplicate_policy` per formula. The engine
resolves each input independently before applying its coefficient.

| Policy | Repeated matching measurements |
| --- | --- |
| `skip` (default) | Suppress the calculation when a matching input occurs more than once. |
| `mean` | Arithmetic mean of eligible values. |
| `min` | Lowest eligible value. |
| `max` | Highest eligible value. |

For the three aggregation options, all eligible measurements considered
contribute to provenance and sharing, including those compared for extrema.
Use these options only when measurements are comparable. Different labs or
methods can share a result type. Field and lab inputs cannot be pooled.

## Calculation contract

- Ordinary calculations match the matrix state, sample fraction, reporting basis
  and field/lab/unknown type across reported inputs. A nested AquaCache result
  can also contribute. Ion sums require specific fractions, bases
  and endpoints per component and have no output fraction. Additional
  speciation, target or analysis conditions are outside the seeded scope.
- Dependencies are evaluated in topological order. Cycles are rejected even
  for disabled rules. Ordinary rules prefer the generated row for each input.
  With `same_origin`, only complete sets of a single origin qualify. Follow
  each generated source's `derived_from` recursively to reach measurements.
- A condition (including a detection limit), missing or nonfinite value,
  grade N or MISS, or approval RR makes a measurement ineligible. A present
  input with no eligible measurements suppresses the output unless explicitly
  configured with `omit_unusable`. No grade or approval is inferred.
- Statement triggers refresh affected samples on inserts, updates and deletes.
  They lock affected sample keys in order under the normal READ COMMITTED
  isolation level. Rule changes reconcile historical rows synchronously, so
  schedule large catalogue edits outside peak import times.
- Outputs have value type Calculated and `no_source_update` set. The source
  result IDs are in `derived_from` in input parameter order. Join those IDs to
  `discrete.results` to inspect source measurements. The output keeps only
  roles shared by all restricted inputs. Normal sample visibility also applies.
  A change in source sharing recalculates the intersection.
- The database rejects direct writes to generated rows. Delete a sample
  through its parent record, or edit its source measurements. Deactivation
  removes generated results. Deleting the definition releases the parameter.
- Edit definitions and inputs together in a transaction. Start inactive,
  specify the expected input count, insert the inputs and allowed matrices,
  then activate.
  Weighted sums and ion sums can have entirely optional inputs. At least
  one usable measurement must contribute, including a measured zero.
  Missing inputs are skipped. Set `omit_unusable` to skip unusable optional
  measurements too. A weighted sum supports negative coefficients.
  Ratios need at least one mandatory numerator and mandatory denominator inputs
  marked with `denominator = true`. A percentage output automatically scales
  the ratio by 100. Use coefficients of 1 for a simple percentage. To restrict
  a ratio to one fraction, set it on every input. Otherwise leave all fractions
  unset to evaluate matching fractions separately. Ion balances require both sums.
  All three tables use `audit.general_log` for history.

## Additional catalogue candidates

The read-only dev review found no results or mappings for 15 or 1033. Eight
samples already paired 1148 with 1149. No nonylphenol measurements were
available there. The following decisions keep existing ingestion working.

| Candidate | Recommendation |
| --- | --- |
| Sodium adsorption ratio (16), ionic strength (1162) | Consider derived-only after specifying ion selection, concentration conversions and calculation method. Neither has direct results or mappings on dev. |
| Fecal coliform/streptococcus ratio (1206) | Candidate after confirming equivalent microbiological methods and units. No results or mappings. |
| DDT/DDD/DDE sum (774), methylnaphthalenes (495), organic nitrogen (1039) | Review existing import mappings before conversion. Each has a mapping despite zero stored results. |
| Hardness (100), BTEX (318), PAH (570), total xylenes (618), nitrate + nitrite (1034), benzo[a]pyrene equivalents (1470) | Preserve reported results and mappings. Consider mixed entry after confirming the calculation method. |
| Isotope ratios (8–14), total solids, analytical mixtures | A ratio or sum in a name can represent a laboratory measurement. Keep direct entry unless the method and component coverage support reconstruction. |
