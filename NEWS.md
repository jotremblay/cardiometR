# cardiometR (development version)

## Expected VO2

* The equation of the expected VO2 is now a setting, in Configure, Protocol. For
  cycling: ACSM (default), or the gross efficiency expected for a population
  (sedentary 18%, recreational 20%, competitive 21%, elite 23%, or another
  value). For a treadmill: Léger and Mercier, 2.209 + 3.163 × speed (default);
  its simplified form, 3.5 × speed; or ACSM.
* The stage table on the Quality tab, the expected line of the plots and the PDF
  figures use the same equation. The table and the PDF state it.
* The stage table no longer uses 250 + 10 × power. This equation ignored body
  mass.
* The stage table uses the measured power of each stage. Before, powers were
  rounded to a multiple of the increment, for example 265 W to 275 W.
* Treadmill tests have a stage table, and the nine-panel figure shows their VO2
  against speed.
* The VO2/W slope is compared with the ACSM slope, 10.8 mL/min/W, instead of 10.
  The accepted range becomes 9.2 to 12.4 mL/min/W, so the protocol score of a
  test near the old limits can change.
* `analyze_cpet()` reads the modality from the recorded signals when none is
  given. Before, it recorded treadmill tests as cycling.
* `calculate_expected_vo2_cycling()` and `calculate_expected_vo2_treadmill()`
  gain `equation`. `plot_cpet_panel()`, `plot_power()`,
  `assess_protocol_quality()` and `assess_quality()` gain `expected_equation`.
  `ReportConfig()` gains `expected_vo2_equation` and `expected_efficiency`.
  `expected_gross_efficiency()` is new and lists the sources of its values.

## Shiny app: new interface

* The Results tab opens on the peak values and a threshold scale, which places
  VT1 and VT2 between 0 and the peak VO2. The other results are divided into
  four views: overview, thresholds, comparison and stages.
* A header on every tab after Upload shows the participant, the test date, the
  effort level and the data quality score.
* The Upload tab starts on one large drop area and an example test. A file that
  cannot be read leaves a message on the page, with what to check.
* Tabs that need a test show a prompt to open one instead of empty cards.
* The section checklist is on the Report tab, beside the preview. The preview
  shows figures and thresholds only when the PDF will contain them, and lists
  the sections that the PDF leaves out.
* All interface text follows the language toggle, including quality
  recommendations (`assess_quality()` and `assess_data_quality()` gain a
  `language` argument, `"en"` by default).
* Text and status colours reach a contrast ratio of at least 4.5:1, statuses
  have a different icon as well as a different colour, and the layout adapts to
  a phone.

### Fixed in the app

* "Keep" on a detection method now changes the threshold that the method
  detected. Before, a method that detected only one threshold had no effect.
* The percentages of the peak VO2 at the thresholds use the same peak value
  everywhere. Two tables could differ by one point.
* A changed setting is marked, and "Reset" restores the initial values,
  including the modality and the protocol read from the file.
* The stage tables list every stage. They stopped at ten.
* A file dropped anywhere on the outlined area is read.
* The logo choices "Centre ÉPIC" and "None" are removed: the PDF ignored them.
* A saved test is no longer compared with itself. The saved summary now includes
  the test date, and only earlier tests are used.
* The report prints the longitudinal section when it is selected and an earlier
  test is saved. Before, the figure was never printed.
* The clinical notes checkbox is removed: notes were printed whether or not it
  was selected. The economy and pre-test checkboxes are removed too: the app has
  no field for their data, so those sections were never printed.
* A manual threshold correction is kept when a setting without effect on the
  detection changes, such as a report section or the language. When another
  averaging window or detection method removes it, a message says so.
* The heart rate and power of a corrected threshold come from exercise breaths
  only. They could come from recovery, at 0 W.
* The clinical notes and the maximal voluntary ventilation are cleared when
  another test is opened.
* The predicted maximal heart rate on the Quality tab uses the corrected age.
* The gas exchange plot is drawn. It was always empty.
* Treadmill tests and tests without power no longer show an error in the
  estimates, and keep the z-score of the peak VO2.
* The threshold sliders have a name and a value for screen readers. The arrow
  keys move them by one step, and the Tab key no longer changes their value.

* The laboratory logo is centred and fills its white square. The empty margins
  of the file are removed, so the logo is also larger in the PDF header.
* The smoothed plots no longer print "`geom_smooth()` using formula" in the
  console.

### Fixed in the PDF report

* The report names the method of each threshold when the two differ, so a
  corrected VT2 is identified as such.
* The threshold section is printed when only VT2 was detected.
* `generate_report()` gains `rpe` and `lactate`. The app passes the values
  entered on the Quality tab, so the PDF and the app give the same verdict on
  the effort.
* The PDF states a likely maximal effort. It printed "not confirmed" when the
  Quality tab showed "Likely Maximal".
* `assess_quality()` gains `criteria_data`, the data used for the effort
  criteria. The app passes the averaged data, as in the report.

## Bug fixes

* `compute_map_kuipers()` no longer treats a partial last stage as complete.
  `summarize_stages()` only reported the length of its summary window (for
  example 30 s) as `duration_s`, so every stage looked the same length and
  the last-stage fraction was always 1. `summarize_stages()` now also returns
  `stage_span_s`, the full stage duration, and `compute_map_kuipers()` uses it
  when present.
* `plot_predicted_comparison()` no longer errors when the participant's age
  is not a whole number (the subtitle formatted it with `%d`).
* The "averaging" and "peak VO2" lines of the report's analysis parameters
  now show the window used for peak detection (for example 30 s) instead of
  the sampling interval of an already-averaged file (for example 10 s).

## Import rewritten to read files in any language

The importer no longer assumes an English COSMED export with one fixed layout.
It works out what it is reading from the file's contents, so exports in French,
and exports configured with different columns, now import correctly.

* `read_cpet()` gains `sheet`, `mapping`, `units`, and `quiet`. It prints a
  summary of what it recognised, what it converted, and what it left out.
* New `preview_cpet_columns()` shows how a file's columns will be read without
  importing it, and suggests a name for anything it does not recognise.
* New `list_cpet_dialects()` lists the formats available, and
  `clear_dialect_cache()` picks up a format file you have just edited.
* A `CpetImportReport` is kept on the object and reached with
  `cpet_import_report()`. It records which format matched and why, where the
  data block was, what every column became, the units converted and by how
  much, the phase labels translated, and which participant details had to be
  found by falling back to a fixed position. `extract_stages()` and
  `average()` carry it across, so it survives the analysis.
* The upload tab has a collapsed "how this file was read" panel showing the
  same thing. It is the first place to look when a file half-imports.
* Delimited files are supported: CSV, TSV and separated text, with the
  separator worked out from the file and a decimal comma handled. A French CSV
  written with semicolons needs no configuration.
* Formats are described by YAML files under `inst/dialects`. Support for
  another cart, or for a local variation of an existing one, needs a new file
  rather than a change to the package. Files placed in the user's own
  configuration directory are picked up automatically.
* Column headers are matched in English and French at the same time. The
  language of a file is a property of the file, not of the interface language,
  so a French export opened in an English session reads correctly.
* Participant and test details are found by reading the label next to each
  value rather than by row number. A French Omnia export puts the protocol on
  row 13 and the ergometer on row 14, where the English export has them on
  rows 8 and 7, so fixed positions returned the wrong cells entirely.
* Units are read and converted to what the analysis expects. A cart reporting
  VO2 in L/min, or speed in m/s, is now handled instead of producing results
  that are wrong by a factor of a thousand while still looking plausible.
* Phase labels are translated to `rest`, `warmup`, `exercise` and `recovery`
  whatever the file's language. Previously a French file matched none of the
  English phase names, and every breath was silently treated as exercise,
  corrupting the stage table, the resting values, and threshold detection.
* `read_cosmed()` finds the data sheet whatever the export language calls it.
  Its `sheet` default changes from `"Data"` to `NULL`. The old default made
  `readxl` error outright on a French export.
* Time written as `hh:mm:ss` is parsed. `as.numeric()` returned `NA` for it,
  which emptied the whole table and then reported a missing column.

## Analysis and display fixes

* Analysis settings are no longer silently reset. Every `updateSelectInput()`
  in the settings module passed new `choices` without `selected`, and Shiny
  falls back to the first choice when told to do that. The observer that
  re-labels the dropdowns runs once at start-up, so before a user touched
  anything the averaging method had already flipped from rolling to time, and
  the athlete level from recreational to elite. The level list was also
  declared in a different order there, starting with elite, which is where the
  reset landed. Every participant was therefore compared against elite
  normative data, and switching language discarded any choice made since.
* Peak power output now gets its own normative comparison. It borrowed the
  z-score of maximal aerobic power, which is the same number only when the
  participant completes the final stage. When a test ends part way through a
  stage, as maximal tests usually do, the two diverge.
* The report preview names the sex rather than printing the stored code, so it
  reads "Male" or "Homme" instead of "M". The PDF was already correct.

* Resting values are now taken from the rest phase. `compute_resting_values()`
  selected breaths tagged `stage == 0`, but `extract_stages()` gives stage 0 to
  rest, warmup and recovery alike, so averaging the last minute of the leading
  block landed at the end of the warmup. On the bundled example that reported a
  resting VO2 of 2672 mL/min and a heart rate of 124 bpm, against true values of
  659 mL/min and 96 bpm. The reported duration was wrong the same way, covering
  the whole pre-exercise period rather than the rest block. Files with no phase
  column still fall back to the previous behaviour.
* Age is shown in whole years. COSMED stores it as a fraction, so a real export
  reads 31.2902181427408. That reached the participant panel, where it broke the
  layout, and the report. It also made `generate_report()` fail outright, since
  the predicted-values note formatted age with `%d`, which is an error in R for
  anything but a whole number. The precise value is unchanged on the object,
  where prediction equations and normative lookups still use it.

## Import fixes

* The test date is read from the file. It previously fell back to the current
  date without warning whenever the date arrived as an Excel serial, which was
  always, so every imported test was dated the day it was opened.
* The date of birth is read rather than discarded.
* Speed is imported. The column mapping looked for a column called `Speed`,
  which no COSMED export contains; the real one is `mark Speed`, in m/s.
  Treadmill running economy therefore never had a data source.
* Optional columns that are entirely missing or entirely zero are dropped at
  import. A cycle test carries an all-zero speed channel, and code that tested
  only whether the column existed read that as a treadmill test.
* `FeO2` and `FeCO2` survive import. They were renamed by the column mapping
  and then dropped by a whitelist immediately below it.
* `CpetMetadata` gains `modality`, read from the protocol and ergometer text in
  either language, so a protocol named in French is understood.

# cardiometR 0.6.0

* Added `NEWS.md`, `CONTRIBUTING.md`, and R-CMD-check GitHub Action.
* New vignettes: `s7-classes`, `reports`, `shiny-app`.
* Added `@examples` to the individual plot functions
  (`plot_v_slope`, `plot_ventilatory_equivalents`, `plot_gas_exchange`,
  `plot_heart_rate`, `plot_power`).
* Shiny: guard `mod_participant` save-edits with `req(cpet_data())`,
  route error toast through `tr("error_label")`, wrap hardcoded
  "Info" / "Breaths" via `tr()`, switch settings-badge tracking from
  `observe()` to `observeEvent()`.
* Documentation: fixed pkgdown URL, removed broken navbar link to
  non-existent visualization vignette, added `Language: en-US` to
  `DESCRIPTION`.

# cardiometR 0.1.0

Initial public release.

## Features

* COSMED Quark CPET Excel import via `read_cpet()` / `read_cosmed()`.
* S7 class hierarchy for type-safe CPET data: `Participant`, `CpetMetadata`,
  `CpetData`, `PeakValues`, `Thresholds`, `CpetAnalysis`, `ReportConfig`, and
  quality classes (`ExerciseQualityCriteria`, `ProtocolQuality`,
  `DataQualityReport`, `QualityAssessment`).
* Peak detection via 30 s rolling average per ATS/ACCP guidelines
  (`find_peaks()`).
* Ventilatory threshold methods: V-slope, VE/VO2, VE/VCO2, end-tidal gases
  (`detect_thresholds()`).
* Test quality assessment (`assess_quality()` and sub-assessments).
* Nine-panel clinical CPET plot (`plot_cpet_panel()`), plus individual
  plots and normative-comparison overlays.
* Bilingual (EN/FR) Typst PDF report via `generate_report()` /
  `ReportConfig`.
* Interactive Shiny application with EN/FR toggle (`run_app()`).
* Normative comparisons against FRIEND (general population) and CHEER
  (endurance athlete) registries.
