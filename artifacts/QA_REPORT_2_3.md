# StatLab 2.3.0 verification and scientific boundaries

## Changes

- One-way ANOVA can run with Tukey or Dunnett in a single explicit action. The omnibus table is retained separately from the pairwise table. Post-hoc is gated by omnibus significance by default; an explicit planned-comparison option disables the gate. CSV/XLSX and Results retain both stages; JSON round trips preserve them. Existing annotation generation continues to use the actual pairwise result family and its adjusted p-values.
- Required unit description and independence confirmation precede inference. Declared technical/dependent designs are rejected. Optional raw-unit IDs reject repeated units within/across groups. Changing selections or unit declarations, or reopening current/legacy projects, clears UI confirmation. Summary n must count independent experimental units.
- Current-selection diagnostics interpret exploratory Shapiro/Fligner flags and explain sample size, Q–Q plots, outliers, unequal variances and rank-test interpretation. There is no automatic Shapiro-based method switching. Summary inputs cannot provide raw diagnostics. SEM/CI figures disclose their independence assumption and the need to aggregate technical replicates.
- A portable ZIP includes run_analysis.R, project.json, exact R modules and renv.lock. It reproduces the current figure and the last confirmed analysis without the Shiny UI. Imported JSON is parsed, never sourced. No dependencies are installed automatically. Legacy analyses without recorded confirmation require a rerun in StatLab first.
- Compact omnibus tables, clearer result status, wrapped guidance, focus outlines and improved selection contrast. Both result stages and analysis context are cleared after scientific observation edits.

## Verification

The baseline passed 52 blocks / 526 R assertions before changes. The final suite passed **57 blocks / 549 assertions**, with 0 failures and 0 errors. Browser scenarios passed **17 new analysis checks and 25 main-workflow checks (42 total)**. Final executed counts and logs are retained in `tests-2.3.log`, `browser-analysis-2.3.log` and `browser-main-2.3.log`.

New R regressions verify raw and summary ANOVA/post-hoc against the existing independent calculation paths, adjusted family results, gated and explicitly planned comparisons, no duplicate omnibus exports, persistence of both tables, blocked technical/dependent/unconfirmed designs, repeated IDs, rejected summary IDs, diagnostic guidance and the independence note on SEM figures. A standalone exported bundle is extracted and actually executed, comparing p-values to the saved numerical analysis and checking PDF generation.

Browser verification uses actual native controls and downloads: ANOVA plus Tukey and Dunnett; retained omnibus and comparison tables; unconfirmed/technical/repeated-ID rejection; fresh confirmation on current and legacy project reopening; CSV/XLSX/JSON/ZIP exports; and JavaScript errors. The retained main workflow tests study/sex selection, split axes, PNG/SVG/PDF, project filters, explicit inference, pasted import, valid and invalid cell editing, added observations, additional endpoint mapping and 30 simultaneous studies. Legacy browser scripts explicitly fill/confirm the experimental unit in their synthetic positive test cases rather than bypassing the gate.

The downloaded browser ZIP is also run outside the application. P-values match the browser CSV exactly (maximum absolute difference 0 in the verified environment), and a nonempty PDF is regenerated. See `replay-2.3.log` and `replay-check-2.3.txt`.

The numerical engine `R/statistical_methods.R` is unchanged: SHA-256 `c7613a2b44ded6ec807d23724b1d3d1bf099d67890ddd5b9fce25b3ba07a6e30`. `zip` was already pinned/installed as an openxlsx dependency; it is now declared directly for portable archive generation. No package versions were changed.

Commands: `Rscript tests/run_tests.R`; start Shiny on a fixed localhost port, then use `STATLAB_URL=http://127.0.0.1:PORT node scripts/browser_analysis_23.cjs` and the same prefix with `scripts/browser_smoke.cjs`. Extract the downloaded ZIP and run `Rscript run_analysis.R` from its directory.

## Evidence and limits

[Combined analysis screenshot](analysis-2.3.png), [browser results CSV](analysis-2.3.csv), [XLSX](analysis-2.3.xlsx), [saved project](analysis-2.3.json), [reproducibility bundle](reproducibility-2.3.zip).

These safeguards do **not** infer or certify experimental independence. Unique IDs alone do not prove independence. Donors, cultures, preparations, plates, batches and wells require scientific interpretation. StatLab does not fit paired, repeated-measures, nested or mixed models and does not automatically aggregate technical replicates. Users must perform a prespecified biological-unit aggregation upstream or use an appropriate external model. Exploratory graphs remain possible; SEM/CI require valid independent n. There is no universal automatic test chooser.

The current selection's diagnostics may differ from the last executed analysis; this is explicitly labeled. Only the last analysis workflow is retained, not a complete analysis history. Graph Editor/browser results from older releases remain historical; the main regression and new analysis workflow were executed for this release, rather than claiming every previous browser scenario was rerun. Linux/Chromium is verified. Original experimental data, Windows/macOS and independent wet-lab design validation remain unverified.
