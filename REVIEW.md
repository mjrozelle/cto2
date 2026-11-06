# cto2 code review, November 2026 (v2.3.0 → v2.4.0)

Branch `review-2026-11`. Every finding below was reproduced in Stata unless it is marked otherwise. The tests live in `tests/`, and the benchmark used three real instruments (maize household and land, SASSO baseline) with synthetic CSV headers rebuilt from the variable names in the committed generated dofiles. No microdata was used.

## Outcome

| | v2.3.0 | v2.4.0 |
|---|---|---|
| `cto2.ado` lines | 1,929 | 1,334 |
| Comment lines | 186 | 64 |
| Runtime: household / land / baseline | 0.49 / 1.57 / 1.71 s | 0.32 / 0.40 / 0.27 s |
| Fixture checks | 23 pass, 7 fail; cto2 crashes on f02 and f03, so their checks never run | 73 of 73 pass |
| Real instruments, synthetic blank CSVs | reference | identical generated metadata and dataset structure (names, formats, labels). Values were not tested: the CSVs were blank apart from KEY, SubmissionDate and formdef_version. |

Generated dofiles change in layout: blocks are indented, the date code is shorter, and empty `char`/`notes` lines are left out. Their behaviour changes only where a bug was fixed.

## A. Correctness

| # | Finding | Status |
|---|---|---|
| A2 | Relevance chains were joined as `parent & child` with no parentheses: `${a}=1 or ${b}=1 & ${c}=2`. They are now written as `(parent) and (child)`. This affects `relevant`, `long_relevant`, `[logic]` and `[verbose_logic]`. | Fixed, reproduced |
| A3 | If a repeat began with a nested `begin_repeat`, its repetitions were counted from the child's names, came out as 0, and the reshape dofile crashed with `invalid syntax`. | Fixed, reproduced |
| A19 | `confirm variable` allowed abbreviation. When only a `label::English(en)` column existed, `label` matched `labelEnglishen`, which was then dropped and cto2 crashed. In generated code, a field missing from the export could match a longer variable name and get mislabelled without any message. `, exact` is now used everywhere. | Fixed, reproduced |
| A21 | A variable listed in both `deidvars()` and `frgetvars()` was copied back into the repeat datasets by `frget`. It is now removed from `frgetvars` with a warning. | Fixed, reproduced |
| A4 | cto2 crashed on instruments with no select fields (`type2` not found). | Fixed, reproduced |
| A5 | Empty instrument columns imported as numeric and `tostring` turned them into `"."`, which then became a relevance condition (or, under `rename`, a variable name). | Fixed, reproduced |
| A8 | Question text is written unquoted into `char`/`notes` lines. A `/*` in that text silently commented out the rest of the import dofile, and a backtick or ` //` caused similar damage. | Fixed, reproduced |
| A18 | The generated header ran `cap log close` and `set trace off`, which closed the log of any master do-file that called it. | Fixed, reproduced |
| A6 | Fixed file-handle names (`myfile`, `myfile2`) closed the user's own handles of the same name. They are now tempnames. | Fixed, reproduced |
| A9 | `deidvars()` did nothing without `reshapefile()`. The import dofile now drops those variables in that case. | Fixed |
| A10 | The reshape dofile's survey-level `keep` failed when an instrument field was absent from the export. It now keeps the intersection with the variables that exist. | Fixed (by reading the code; `keep` always errors on a missing name) |
| A11 | `dk/other/refused` used 1 to mean "not specified", so a real code of 1 was ignored. They are now optional numlists. | Fixed, reproduced |
| A12 | `r(N_questions)` counted group boundary rows (16 instead of 12 in f01). | Fixed, reproduced |
| A7 | After reshape, labels were taken only from instance `_1`; they now come from the first instance that exists. (The quoted label name I suspected was harmless.) | Fixed |
| A13-A17 | Version numbers disagreed across files, `destring formdef_version` was not wrapped in `capture`, `string()` was overridden for some types, a warning fired on every form without reason, and `codebook` without `savefolder` was only reported at the end. | Fixed |
| A20 | The whole body ran under `capture noisily`, so thousands of "(n real changes made)" lines buried the warnings. Most of the speed-up comes from fixing this. | Fixed |
| A1 | Suspected loss of precision in datetimes. | **Not a bug**: `replace` promotes to double. The code was simplified anyway. |

## B. Efficiency
- The two `levelsof` calls per choice row (cost growing with the square of the number of choice rows) became one sorted pass.
- Group parsing now walks the instrument once instead of twice, uses index-to-row maps instead of repeated `levelsof` lookups, and prefilters repeat counting with `ds stem_*`.
- select_multiple and geopoint expansion is vectorised: one `expand` plus a frame link to each list's options.
- Sheet checks use `import excel, describe`. `preserve`/`restore` of your data is gone, and so are leaked tempvars.
- **No Mata.** Runtimes are under half a second, so a second language would not pay for itself.

## C. Readability
- Four date/datetime generators collapsed into one template; the `YMD` branch was identical to the `else` branch.
- The duplicated relevance loops for groups and repeats were merged, and text sanitising lives in one helper.
- The reshape writer is built around an explicit list of ancestor repeats instead of interlocking index arithmetic.
- Dead code removed: `stub_vars`, `added_vars`, `today`/`todaystr`, unused locals, a dead check, and `ustrregexra(…, .)` (where `.` was the case-insensitivity flag, not an occurrence count).
- Changelog-style comments and comments that restated the next line were removed; comments that explain why something is done were kept.

## Pitfalls worth knowing (all reproduced)
- `frget` silently skips variables whose names start with `_`.
- `import delimited` truncates headers longer than 32 characters, and the variable label does not keep the full header either.
- An unquoted `/*` in a dofile line opens a block comment that runs until the next `*/`.

## Not changed, for your decision
- The generated import dofile still starts with `clear` and `frames reset`.
- `mvdecode _all` recodes the dk/refused/other codes in **every** numeric variable. The help file now says so.
- `cto2.pkg` lists `cto2.ado` three times. That file comes from `make`; regenerate it with `make.do`.
- `cto2_hfc` was not run end to end, because it needs status, enumerator and team fields and writes LaTeX. The suite does check every metadata column it reads.

## D. Upgrade designs (not built)
- **D1 Robust repeat handling.** Generated loops would match `^stem(_[0-9]+){depth}$` at run time instead of enumerating names, so a dofile survives a later export with more repeats. Nested repeats currently produce a Cartesian product of names (`land_import.do` has 12.7k lines).
  - Long names: since `import delimited` truncates and loses suffixes, detect when stem plus suffix exceeds 32 characters at generation time and either require a `new_name` stem or rename columns by position from the CSV header line.
  - The reshape dofile should write labels for each stub straight from the instrument.
- **D2 Richer metadata.**
  - New `survey_metadata` columns and chars for `constraint`, `constraint message`, `required`, `choice_filter`, `hint` and `appearance`, for cto2_hfc checks.
  - A `language()` option that picks `label::<lang>` on both sheets.
  - A warning when no label column is found.
- **D3 Stata-ready relevance.** Port and extend `_cto2_dummy_apply_rel` (`cto2_dummy.ado:5`) into a `[stata_logic]` char plus a `stata_relevant` column, with an "untranslatable" flag for constructs such as `indexed-repeat`, `once` and `jr:choice-name`. This builds on A2.
- **D4 Field-type coverage.**
  - `time` fields (`%tcHH:MM:SS`).
  - `or_other` text columns, which the reshape currently drops; confirm the SurveyCTO header name first.
  - Yes/No labels on select_multiple dummies.
  - Readable dummy labels (`<question>: <option>`), changed together with `cto2_hfc.ado:733` and `cto2_dummy.ado:736,1195`.
  - A `nonotes` option.
  - Optionally, `encode` string-valued choice lists, which are currently dropped.

## E. Family roadmap (November 2026)
These are based on a read-only survey of `cto2_hfc`, `cto2_dummy` and `cto2_inst`, and of the hand-written code around cto2 in `SASSO_code` and `maize_code`.

- **M1: cto2 v2.5, which takes over post-import boilerplate.**
  - Calculate fields typed from the data.
  - Missing values: several codes per type, applied only to numeric instrument fields.
  - `corrections()` CSV.
  - `duplicates()` and `keepif()` applied before reshape.
  - System and PII variable tagging through `char [cto2_role]`.
  - `prefix()` with a 32-character guard.
  - `gpsnames()`.
  - D1 and the rest of D4 come after.
- **M2: one metadata layer for the family.**
  - D2/D3 columns and a `choices_metadata.dta`.
  - `cto2_meta`, which re-attaches metadata after renames.
  - `cto2_diff`, which compares form versions or rounds, including choice codes that changed meaning.
  - `cto2_codebook`, a replication data dictionary that absorbs `cto2_inst`.
- **M3: `cto2_dummy` as an export simulator.**
  - Writes a SurveyCTO-shaped wide CSV from the cto2 metadata, so synthetic data runs through the real import, clean and construct pipeline.
  - Respects relevance and constraints.
  - Numeric repeat keys.
- **M4: `cto2_hfc` 1.0.**
  - Fix the existing bugs: `include()`, `success()`, `version`, `titlogic`, and `treatment` not passed through.
  - Add metadata-driven checks: duplicates, constraints, skip logic, outliers by enumerator, durations, DK/refused rates and progress.
  - Add `cto2_bc` back-check comparison.
  - Write an Excel workbook.
  - Run only on new submissions.
- **Optional.**
  - SurveyCTO API download and decryption. This touches credentials and identified data, so it is the user's call.
  - Coding of "other, specify" answers.

## F. M1 outcome: v2.5.0 (branch `m1-import`)

| Feature | Option | Default behaviour changed? |
|---|---|---|
| Every CSV column read as text, then typed by the instrument; columns not in the instrument are destringed when every value is numeric | none | **Yes.** This fixes two old bugs, both reproduced: text fields lost leading zeros (phone `076123456` became `"76123456"`), and decimals were stored as float (`1.123456789` became `1.123457`). |
| Missing-value recoding limited to instrument numeric fields (`[cto2_mv]`), with several codes per type allowed | `dk(-777 777)` etc. | **Yes.** GPS components, select_multiple indicators and columns not in the instrument are no longer recoded. |
| Calculate fields typed from their data | `autotype` | No (opt-in). Turning it on changes the types downstream code expects. |
| Role characteristics `[cto2_pii]`, `[cto2_meta]`, `[cto2_calc]`, kept through the reshape; metadata columns `pii`, `role_meta`, `role_calc`, `auto_numeric` | optional `pii` column in the instrument | Additive only |
| Corrections CSV in the same layout as `SASSO_code/corrections/` (key, variable, new_value, condition, reason; `DROP` rows) | `corrections()` | Opt-in |
| Filtering and de-duplication before the reshape | `keepif()`, `duplicates()`, `dupby()` | Opt-in |
| Geopoint suffixes | `gpsnames()` | Opt-in |

- **Tests.** Fixtures f05 and f06 were added. The suite passes 126 of 126 checks.
- **Real-instrument benchmark.** Run with synthetic blank CSVs on the maize household and land forms and the SASSO baseline. All three run end to end. Variable names and labels are identical to v2.4.0; storage types and display formats differ only because the data are blank. Runtimes are unchanged. Values on real exports have not been tested.
- **Not built: `prefix()`.** The maize 32-character problem arises at the construct stage (`frget *, prefix()`, `maize_code/ado/prefix_safe.ado`), not at import, so an import option would not remove that code. A standalone `cto2_prefix` (shorten deterministically and keep the original name in a char) belongs with M2's `cto2_meta`.
