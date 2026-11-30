*! cto2.ado - Stata module to import and minimally clean SurveyCTO data
*! Author: Michael Rozelle <michael.rozelle@wur.nl>
*! Version 2.5.0  Modified:  November 2026

// Drop all cto2 programs so that -run cto2.ado- redefines them during development
cap program drop cto2
cap program drop _cto2_validate
cap program drop _cto2_clean_text
cap program drop _cto2_parse_survey
cap program drop _cto2_parse_groups
cap program drop _cto2_parse_choices
cap program drop _cto2_expand_vars
cap program drop _cto2_build_commands
cap program drop _cto2_write_import
cap program drop _cto2_write_reshape
cap program drop _cto2_banner
cap program drop _cto2_write_corrections

*===============================================================================
*	Main Program
*===============================================================================

program define cto2, rclass

syntax, ///
	INSTname(string) /// filepath to the Excel survey instrument
	DATAname(string) /// filepath to the .csv data exported from SurveyCTO
	DOfile(string) /// filepath to the import dofile you want to create
	[RESHAPEfile(string) /// filepath to the reshape dofile you want to create
	IDENTIFIERS(namelist) /// survey unique identifier (usually "key")
	AMERICAN /// use if data were exported in MM/DD/YYYY format
	ISO /// use if data were exported in YYYY-MM-DD format
	SAVEfolder(string) /// filepath to the folder where all datasets should be saved
	FRGETVARS(namelist) /// variables you want to copy downstream to all reshaped datasets
	DEIDVARS(namelist) /// variables that identify respondents and need to be removed
	DK(numlist integer) /// value(s) used to indicate "don't know" responses
	OTHER(numlist integer) /// value(s) used to indicate "other (specify)" responses
	REFUSED(numlist integer) /// value(s) used to indicate "refused to answer" responses
	RENAME /// use if you have filled in the "new_name" column and wish to rename variables
	REPLACE /// use to replace existing dofiles
	NUMERIC(namelist) /// use to force specific variables to be read as numeric
	STRING(namelist) /// use to force specific variables to be read as string
	KEEP(namelist) /// use to "keep" survey-level variables generated outside the immediate survey
	AUTOtype /// type calculate fields from their data at import
	CORRections(string) /// CSV of corrections (key, variable, new_value[, condition])
	KEEPIF(string asis) /// keep only submissions meeting this condition
	DUPlicates(string) /// first, last or flag: handling of duplicate submissions
	DUPBY(namelist) /// variables identifying a respondent for duplicates() (default key)
	GPSnames(namelist min=4 max=4) /// suffixes for latitude, longitude, altitude, accuracy
	CODEBOOK] // export a CSV codebook to savefolder

version 17

local cto2_version 2.5.0

if "`iso'" != "" & "`american'" != "" {
	display as error "Options {bf:iso} and {bf:american} are mutually exclusive."
	exit 198
}
local datestyle "DMY"
if "`american'" != "" local datestyle "MDY"
if "`iso'" != "" local datestyle "YMD"

local want_reshape = ("`reshapefile'" != "")

if "`duplicates'" != "" & !inlist("`duplicates'", "first", "last", "flag") {
	display as error "Option {bf:duplicates()} must be {bf:first}, {bf:last} or {bf:flag}."
	exit 198
}
if "`dupby'" != "" & "`duplicates'" == "" {
	display as error "Option {bf:dupby()} requires {bf:duplicates()}."
	exit 198
}
if "`duplicates'" != "" & "`dupby'" == "" local dupby key

// frget would copy identifying variables back into the repeat datasets
local leaked : list frgetvars & deidvars
if "`leaked'" != "" {
	display as result "Warning: removed from {bf:frgetvars()} because listed in {bf:deidvars()}: `leaked'"
	local frgetvars : list frgetvars - deidvars
}
local original_frame `c(frame)'
tempname fh

// Body runs quietly (only -noisily display- messages show); cleanup always runs
capture noisily quietly {

	noisily display as text "Validating inputs..."

	_cto2_validate, ///
		instname("`instname'") dataname("`dataname'") dofile("`dofile'") ///
		reshapefile("`reshapefile'") savefolder("`savefolder'") ///
		dk("`dk'") other("`other'") refused("`refused'") ///
		corrections("`corrections'") ///
		`replace' `codebook' want_reshape(`want_reshape')

	tempname qs rawdata
	frame create `qs'
	frame create `rawdata'

	// Header row only: used to detect repeat counts from variable names
	frame `rawdata' {
		import delimited "`dataname'", clear bindquote(strict) ///
			case(preserve) rowrange(:1) maxquotedrows(unlimited)
	}

	noisily display as text "Parsing survey instrument..."

	_cto2_parse_survey, ///
		qsframe(`qs') instname("`instname'") `autotype' ///
		rename("`rename'") string("`string'") numeric("`numeric'")

	frame `qs': count if question_type > 0
	local n_questions = r(N)
	noisily display as text "  `n_questions' questions found."

	tempname groups
	frame create `groups'

	_cto2_parse_groups, ///
		qsframe(`qs') rawframe(`rawdata') groupsframe(`groups')

	frame `groups' {
		count if type == 1
		local n_groups = r(N)
		count if type == 2
		local n_repeats = r(N)
	}
	noisily display as text ///
		"  `n_groups' groups, `n_repeats' repeat groups."

	tempname choices
	frame create `choices'

	noisily display as text "Parsing choice lists..."

	_cto2_parse_choices, ///
		choicesframe(`choices') instname("`instname'") ///
		dk("`dk'") other("`other'") refused("`refused'")

	frame `choices' {
		levelsof list_name, local(choice_lists) clean
		local n_lists : word count `choice_lists'
	}
	noisily display as text "  `n_lists' choice lists."

	noisily display as text "Expanding variables..."

	_cto2_expand_vars, ///
		qsframe(`qs') choicesframe(`choices') ///
		groupsframe(`groups') gpsnames("`gpsnames'") ///
		rename("`rename'") n_repeats(`n_repeats')

	noisily display as text "Building cleaning commands..."

	_cto2_build_commands, ///
		qsframe(`qs') datestyle("`datestyle'")

	// --- Save metadata ---------------------------------------------------
	if "`savefolder'" != "" {

		cap mkdir "`savefolder'"

		// (not named `codebook': that local holds the CODEBOOK option)
		tempname cbframe
		frame copy `qs' `cbframe'
		frame `cbframe' {

			// One -cap drop- per variable: a single missing name would
			// otherwise make -cap drop- skip the whole list
			foreach v in vlist desired_vlist shape_vlist label_command ///
				format_command values_command notes_command char_command ///
				var_stub num_vars string_force numeric_force ///
				note repeat_count type name numeric_calculate string_calculate ///
				rename_command mv_eligible {
				cap drop `v'
			}
			cap drop __*

			if `n_repeats' > 0 {
				frame `groups' {
					local repeat_label 0 "Survey-level"
					forvalues i = 1/`c(N)' {
						if type[`i'] == 2 {
							local repeat_label `repeat_label' `=index[`i']' "`=label[`i']'"
						}
					}
				}
				label define repeat_label `repeat_label'
				cap label values repeat_group repeat_label
				cap label values within repeat_label
				cap label variable repetitions ///
					"number of repeats for repeat group this variable was in"
				cap label variable within ///
					"repeat group this repeated variable is nested inside"
			}

			frame `groups' {
				local group_label 0 "Survey-level"
				forvalues i = 1/`c(N)' {
					if type[`i'] == 1 {
						local group_label `group_label' `=index[`i']' "`=label[`i']'"
					}
				}
			}
			label define group_label `group_label'
			cap label values group group_label

			// Standard codebook variable names
			cap rename order var_uid
			cap rename desired_varname name
			cap rename labelStata varlabel
			cap rename labelEnglishen full_question
			cap rename type1 original_type
			cap rename type2 vallabel
			cap rename n order

			order order name varlabel

			label variable order "order of appearance in instrument"
			cap label variable within_order ///
				"order of appearance for variables generated by single line"
			label variable name "variable name"
			label variable question_type "question type"
			label variable varlabel "variable label"
			cap label variable vallabel "value label"
			cap label variable full_question "full question text in instrument"
			label variable repeat_group ///
				"lowest-level repeat group to which question belongs"
			label variable group ///
				"lowest-level group to which question belongs"
			cap label variable relevant ///
				"full set of relevancy conditions for this question"
			cap label variable original_type ///
				"variable type, as specified in instrument"
			cap label variable preloaded "preloaded variable"
			cap label variable pii "flagged in the instrument's pii column"
			cap label variable role_meta "SurveyCTO metadata field"
			cap label variable role_calc "calculate field"
			cap label variable auto_numeric "calculate typed from its data at import"
			label variable command "import dofile command for this variable"
			cap label variable var_uid "variable unique ID"

			save "`savefolder'/survey_metadata.dta", replace
		}

		frame `groups': save "`savefolder'/group_metadata.dta", replace

		if "`codebook'" != "" {
			tempname cb_export
			frame copy `cbframe' `cb_export'
			frame `cb_export' {
				cap keep order name varlabel original_type vallabel group repeat_group
				export delimited "`savefolder'/codebook.csv", replace
			}
			noisily display as text "  Codebook saved to `savefolder'/codebook.csv"
		}

		noisily display as text "Metadata saved to `savefolder'/"
	}

	noisily display as text "Writing import dofile..."

	// macval() keeps escaped globals (e.g. savefolder("\${clean_hf}"))
	// unexpanded, so they survive verbatim into the generated dofiles
	_cto2_write_import, ///
		qsframe(`qs') choicesframe(`choices') handle(`fh') ///
		dofile("`dofile'") dataname("`macval(dataname)'") ///
		instname("`instname'") datestyle("`datestyle'") ///
		dk("`dk'") other("`other'") refused("`refused'") ///
		deidvars("`deidvars'") want_reshape(`want_reshape') ///
		corrections("`macval(corrections)'") keepif(`macval(keepif)') ///
		duplicates("`duplicates'") dupby("`dupby'") ///
		version(`cto2_version')

	noisily display as text "  Created: `dofile'"

	if `want_reshape' {

		if `n_repeats' == 0 {
			noisily display as error ///
				"No repeat groups found in survey -- skipping reshape dofile."
		}
		else {
			noisily display as text "Writing reshape dofile..."

			_cto2_write_reshape, ///
				qsframe(`qs') groupsframe(`groups') handle(`fh') ///
				reshapefile("`reshapefile'") instname("`instname'") ///
				savefolder("`macval(savefolder)'") ///
				frgetvars("`frgetvars'") deidvars("`deidvars'") ///
				keep("`keep'") n_repeats(`n_repeats') ///
				version(`cto2_version')

			noisily display as text "  Created: `reshapefile'"
		}
	}

}

local rc = _rc
cap file close `fh'
cwf `original_frame'
if `rc' exit `rc'

return scalar N_questions = `n_questions'
return scalar N_groups = `n_groups'
return scalar N_repeats = `n_repeats'
return scalar N_choice_lists = `n_lists'

noisily display as text _n "{bf:cto2 complete.}"

end

*===============================================================================
*	Validate Inputs
*===============================================================================

program define _cto2_validate

syntax, instname(string) dataname(string) dofile(string) ///
	want_reshape(integer) ///
	[reshapefile(string) savefolder(string) dk(string) other(string) ///
	refused(string) corrections(string) REPLACE CODEBOOK]

confirm file "`instname'"
confirm file "`dataname'"
if "`corrections'" != "" confirm file "`corrections'"

foreach f in dofile reshapefile {
	if "``f''" == "" continue
	cap confirm file "``f''"
	if !_rc & "`replace'" == "" {
		display as error "File ``f'' already exists."
		display as error "Add option {bf:replace} if you wish to overwrite it."
		exit 602
	}
}

if `want_reshape' & "`savefolder'" == "" {
	display as error ///
		"Option {bf:savefolder()} is required when {bf:reshapefile()} is specified."
	exit 198
}

if "`codebook'" != "" & "`savefolder'" == "" {
	display as error "Option {bf:codebook} requires {bf:savefolder()}."
	exit 198
}

// List the workbook's sheets without reading them
import excel using "`instname'", describe
local sheets
forvalues i = 1/`r(N_worksheet)' {
	local sheets `sheets' `"`r(worksheet_`i')'"'
}
foreach s in survey choices {
	if !`: list s in sheets' {
		display as error ///
			`"Instrument file does not contain a "`s'" sheet: `instname'"'
		exit 601
	}
}

local mv_vals `dk' `other' `refused'
local mv_uniq : list uniq mv_vals
if `: list sizeof mv_vals' != `: list sizeof mv_uniq' {
	display as error ///
		"Options {bf:dk()}, {bf:other()}, and {bf:refused()} must have distinct values."
	exit 198
}

end

*===============================================================================
*	Helper: make instrument text safe to write into generated dofiles
*===============================================================================

// Text lands unquoted in -char- and -notes- lines, where a backtick starts a
// macro, "/*" opens a comment that swallows the rest of the dofile and " //"
// truncates the line. "$" becomes "#" so ${var} references are not expanded.
program define _cto2_clean_text

syntax varlist(string)

foreach v of local varlist {
	replace `v' = subinstr(`v', char(13), "", .)
	replace `v' = subinstr(`v', char(10), " ", .)
	replace `v' = subinstr(`v', `"""', "", .)
	replace `v' = subinstr(`v', "$", "#", .)
	replace `v' = subinstr(`v', char(96), "'", .)
	replace `v' = subinstr(`v', "/*", "/ *", .)
	replace `v' = subinstr(`v', "*/", "* /", .)
	replace `v' = subinstr(`v', " //", " /", .)
}

end

*===============================================================================
*	Parse Survey Sheet
*===============================================================================

program define _cto2_parse_survey

syntax, qsframe(string) instname(string) ///
	[rename(string) string(string) numeric(string) AUTOtype]

cwf `qsframe'

import excel "`instname'", firstrow clear sheet(survey)

egen _n_nonmiss = rownonmiss(_all), strok
drop if _n_nonmiss == 0
drop _n_nonmiss

if "`rename'" != "" local rencheck new_name

local keepvars
local missvars

foreach v in type name {
	cap confirm variable `v', exact
	if _rc {
		display as error "Required column '`v'' not found in survey sheet."
		exit 111
	}
	local keepvars `keepvars' `v'
}

foreach v in calculation relevant repeat_count `rencheck' {
	cap confirm variable `v', exact
	if _rc local missvars `missvars' `v'
	else local keepvars `keepvars' `v'
}

// Optional, non-standard column flagging personally identifying fields
cap confirm variable pii, exact
if _rc gen pii = ""
local keepvars `keepvars' pii

// Label columns: "label", "label::English(en)" (-> labelEnglishen) and
// "label::Stata" (-> labelStata), in any combination. -exact- matters:
// "label" would otherwise abbreviate to labelEnglishen.
foreach c in label labelEnglishen labelStata {
	cap confirm variable `c', exact
	local has_`c' = !_rc
}
if `has_label' & !`has_labelEnglishen' rename label labelEnglishen
else if `has_label' drop label
else if !`has_labelEnglishen' gen labelEnglishen = ""
if !`has_labelStata' gen labelStata = ""

keep `keepvars' labelEnglishen labelStata

if "`missvars'" != "" {
	noisily display as result ///
		"Warning: optional column(s) not found: `missvars'"
}

foreach v in calculation relevant repeat_count {
	cap confirm variable `v', exact
	if _rc gen `v' = ""
}

// Columns with no entries import as numeric; tostring turns them into "."
foreach v of varlist _all {
	tostring `v', replace force
	replace `v' = "" if `v' == "."
}

_cto2_clean_text labelEnglishen labelStata relevant repeat_count calculation
replace labelStata = labelEnglishen if labelStata == ""

replace type = strtrim(stritrim(type))
replace type = subinstr(type, " ", "_", .) ///
	if inlist(type, "begin group", "end group", "begin repeat", "end repeat")

replace name = strtrim(stritrim(subinstr(name, ".", "", .)))

gen byte _pii = !inlist(lower(strtrim(pii)), "", "0", "no", "false")
drop pii
rename _pii pii

// type1 = field type, type2 = choice list (select fields only)
split type
cap gen type2 = ""

// --- Question type classification -----------------------------------
gen preloaded = regexm(calculation, "^pulldata")
gen note = (type == "note")

local numeric_formulae index area number round count count-if sum ///
	sum-if min min-if max max-if distance-between int abs duration
local regex : subinstr local numeric_formulae " " "|", all
gen numeric_calculate = ustrregexm(calculation, "^(?:`regex')\(")

// Formulae that always return text; a leading quote is a string literal
local string_formulae concat substr substring join selected-at jr:choice-name ///
	string uuid format-date format-date-time lower upper trim linebreak ///
	choice-label plug-in-metadata
local regex : subinstr local string_formulae " " "|", all
gen string_calculate = ustrregexm(calculation, "^\s*(?:(?:`regex')\(|')")

// Everything else (arithmetic, if(), coalesce(), ...) can return either, so
// with -autotype- the import dofile decides from the data
gen byte auto_numeric = "`autotype'" != "" & type == "calculate" ///
	& !numeric_calculate & !string_calculate & !preloaded & calculation != ""

gen byte role_meta = inlist(type, "start", "end", "today", "deviceid", ///
	"subscriberid", "simserial", "phonenumber", "username") ///
	| inlist(type, "caseid", "audit", "text_audit", "text audit", "comments")
gen byte role_calc = inlist(type, "calculate", "calculate_here")

foreach mac in numeric string {
	if "``mac''" != "" {
		local force_regex : subinstr local `mac' " " "|", all
		gen `mac'_force = ustrregexm(name, "^(?:`force_regex')$")
	}
	else gen `mac'_force = 0
}

label define question_type_M ///
	1 "String" 2 "Select One" 3 "Select Multiple" ///
	4 "Numeric" 5 "Date" 6 "Datetime" 7 "GPS" ///
	-111 "Group Boundary" -222 "Note" -555 "Other"

gen question_type = .
label values question_type question_type_M

replace question_type = 1 if ///
	inlist(type, "text", "deviceid", "image", "geotrace", "photo", "audit", "text_audit") ///
	| inlist(type, "video", "signature", "barcode", "file", "text audit") ///
	| preloaded == 1 ///
	| (type == "calculate" & numeric_calculate == 0)
replace question_type = 2 if word(type, 1) == "select_one" & missing(question_type)
replace question_type = 3 if word(type, 1) == "select_multiple"
replace question_type = 5 if inlist(type, "date", "today")
replace question_type = 6 if inlist(type, "start", "end", "submissiondate")
replace question_type = 7 if type == "geopoint"
replace question_type = -111 if ///
	inlist(type, "begin_group", "end_group", "begin_repeat", "end_repeat")
replace question_type = -222 if note == 1

// Anything else is numeric; warn about types cto2 does not recognise
local known integer decimal range calculate calculate_here hidden ///
	username caseid phonenumber email simserial subscriberid comments
gen _known = 0
foreach t of local known {
	replace _known = 1 if type == "`t'"
}
levelsof type if missing(question_type) & !_known, clean local(unhandled)
if `"`unhandled'"' != "" {
	noisily display as result ///
		"Warning: unhandled field types (treated as numeric): `unhandled'"
}
replace question_type = 4 if missing(question_type)
drop _known

// User overrides win over automatic detection
replace question_type = 1 if string_force == 1 & question_type > 0
replace question_type = 4 if numeric_force == 1 & question_type > 0
replace auto_numeric = 0 if string_force == 1 | numeric_force == 1

count if ustrregexm(type, "or_other")
if r(N) > 0 {
	noisily display as result ///
		"Warning: or_other fields detected. Auto-generated _other columns need manual handling."
}

drop if question_type == -222

gen order = _n

end

*===============================================================================
*	Parse Group/Repeat Structure
*===============================================================================

program define _cto2_parse_groups

syntax, qsframe(string) rawframe(string) groupsframe(string)

frame `groupsframe' {
	clear
	gen int row_n = .
	gen int type = .
	gen strL name = ""
	gen strL label = ""
	gen strL repeat_count = ""
	gen int repetitions = .
	gen int instrument_row = .
	gen int index = .
	gen strL conditions = ""
	gen int within = .
	gen strL example_var = ""
	gen int layers_nested = 0
	gen strL keys = ""
	gen strL cumulative_con = ""
}

// --- One pass: innermost group/repeat of every row, one groups row per begin
// Stacks hold the indices of the open groups/repeats (0 = survey level).
cwf `qsframe'
sort order
gen group = 0
gen repeat_group = 0

local gstack 0
local rstack 0
local n_g 0
local n_r 0
local row 0

forvalues i = 1/`c(N)' {
	local t = type[`i']
	if "`t'" == "begin_group" {
		local parent = word("`gstack'", -1)
		local ++n_g
		local gstack `gstack' `n_g'
		local ++row
		local grow_`n_g' `row'
		frame post `groupsframe' (`row') (1) (name[`i']) (labelStata[`i']) ///
			(repeat_count[`i']) (.) (`i') (`n_g') (relevant[`i']) ///
			(`parent') ("") (0) ("") ("")
	}
	else if "`t'" == "begin_repeat" {
		local parent = word("`rstack'", -1)
		local ++n_r
		local rstack `rstack' `n_r'
		local ++row
		local rrow_`n_r' `row'
		frame post `groupsframe' (`row') (2) (name[`i']) (labelStata[`i']) ///
			(repeat_count[`i']) (.) (`i') (`n_r') (relevant[`i']) ///
			(`parent') ("") (0) ("key") ("")
	}
	else if "`t'" == "end_group" local gstack = ustrregexrf("`gstack'", " [0-9]+$", "")
	else if "`t'" == "end_repeat" local rstack = ustrregexrf("`rstack'", " [0-9]+$", "")

	if `n_g' | `n_r' {
		replace group = real(word("`gstack'", -1)) in `i'
		replace repeat_group = real(word("`rstack'", -1)) in `i'
	}
}

// --- Example variable: first real field after the begin row -------------
// A repeat's example must belong to that repeat itself (not a nested child),
// because its raw names are used to count the repeat's instances. GPS and,
// for groups, select_multiple are skipped to avoid suffix collisions.
frame `groupsframe' {
	forvalues g = 1/`c(N)' {
		local i = instrument_row[`g']
		local idx = index[`g']
		if type[`g'] == 1 local cond !inlist(question_type, 3, 7)
		else local cond question_type != 7 & repeat_group == `idx'
		frame `qsframe' {
			summarize order if order > `i' & question_type > 0 & `cond', meanonly
			local j = cond(r(N), r(min), `i' + 1)
			local ex = name[`j']
		}
		replace example_var = "`ex'" in `g'
	}
}

// --- Repeats: nesting chain, keys and repetitions from raw names --------
cwf `groupsframe'
forvalues g = 1/`c(N)' {

	if type[`g'] != 2 continue

	local stem = example_var[`g']
	local pattern `stem'
	local nest = within[`g']
	local layers 0
	while `nest' != 0 {
		local ++layers
		local prow `rrow_`nest''
		cap gen int nest_level_`layers' = .
		cap gen int nest_repeats_`layers' = .
		replace nest_level_`layers' = `nest' in `g'
		replace nest_repeats_`layers' = repetitions[`prow'] in `g'
		replace keys = keys + " " + name[`prow'] + "_key" in `g'
		// Any parent index: with ragged nesting var_2_3 can exist while
		// parent instance 1 has only 2 children
		local pattern `pattern'_[0-9]+
		local nest = within[`prow']
	}
	replace layers_nested = `layers' in `g'
	replace keys = keys + " " + name[`g'] + "_key" in `g'

	local max_num 0
	frame `rawframe': cap ds `stem'_*
	if !_rc {
		foreach var in `r(varlist)' {
			if ustrregexm("`var'", "^`pattern'_([0-9]+)$") {
				local max_num = max(`max_num', real(ustrregexs(1)))
			}
		}
	}
	replace repetitions = `max_num' in `g'
}

// --- Cumulative relevance: each condition parenthesised, joined by "and"
// so that an "or" inside a parent condition keeps its meaning
forvalues g = 1/`c(N)' {
	local t = type[`g']
	replace cumulative_con = cond(conditions != "", "(" + conditions + ")", "") in `g'
	local w = within[`g']
	while `w' != 0 {
		local prow = cond(`t' == 1, "`grow_`w''", "`rrow_`w''")
		local parent_con = conditions[`prow']
		if `"`parent_con'"' != "" {
			replace cumulative_con = "(`parent_con')" + ///
				cond(cumulative_con != "", " and " + cumulative_con, "") in `g'
		}
		local w = within[`prow']
	}
}

// Prepend group chains, then repeat chains, to each question's own relevance
frame `qsframe': gen byte _wrapped = 0
foreach t in 1 2 {
	local idvar = cond(`t' == 1, "group", "repeat_group")
	forvalues g = 1/`c(N)' {
		if type[`g'] != `t' continue
		local idx = index[`g']
		local con = cumulative_con[`g']
		if `"`con'"' == "" continue
		frame `qsframe' {
			replace relevant = "`con'" + cond(relevant != "", " and " + ///
				cond(_wrapped, relevant, "(" + relevant + ")"), "") ///
				if `idvar' == `idx'
			replace _wrapped = 1 if `idvar' == `idx'
		}
	}
}

// --- Verbose relevance: #{var} replaced by 'variable label' -------------
cwf `qsframe'
drop _wrapped
clonevar long_relevant = relevant

local referenced
forvalues i = 1/`c(N)' {
	local rel = relevant[`i']
	while ustrregexm(`"`rel'"', "#\{([A-Za-z0-9_]+)\}") {
		local tok = ustrregexs(1)
		local referenced `referenced' `tok'
		local rel : subinstr local rel "#{`tok'}" "", all
	}
}
local referenced : list uniq referenced

forvalues i = 1/`c(N)' {
	local vname = name[`i']
	if !`: list vname in referenced' continue
	local varlabel = labelStata[`i']
	replace long_relevant = ustrregexra(long_relevant, "#\{`vname'\}", "'`varlabel''")
}

cwf `groupsframe'
label define group_type 1 "Standard Group" 2 "Repeat Group", replace
label values type group_type

end

*===============================================================================
*	Parse Choices Sheet
*===============================================================================

program define _cto2_parse_choices

syntax, choicesframe(string) instname(string) ///
	[dk(string) other(string) refused(string)]

cwf `choicesframe'

import excel "`instname'", firstrow clear sheet(choices)

cap rename listname list_name

// Same label-column variants as the survey sheet; -exact- because "label"
// would otherwise abbreviate to labelStata/labelEnglishen
cap confirm variable label, exact
if _rc {
	local found 0
	foreach c in labelStata labelEnglishen {
		cap confirm variable `c', exact
		if !_rc & !`found' {
			rename `c' label
			local found 1
		}
	}
	if !`found' {
		display as error "No 'label' column found in choices sheet."
		exit 111
	}
}

keep list_name name label

egen _n_nonmiss = rownonmiss(_all), strok
drop if _n_nonmiss == 0
drop _n_nonmiss

foreach v of varlist _all {
	tostring `v', replace force
	replace `v' = "" if `v' == "."
	replace `v' = subinstr(subinstr(`v', char(10), "", .), char(13), "", .)
}

// Only numeric choice values can become value labels
drop if !regexm(name, "^[0-9\-]+$")

gen order = _n

// name1 = value used in -label define- (special missing codes mapped)
clonevar name1 = name
foreach pair in "dk .d" "refused .r" "other .o" {
	gettoken opt code : pair
	foreach c of local `opt' {
		replace name1 = strtrim("`code'") if name == "`c'"
	}
}

// SurveyCTO writes -777 as _777 in select_multiple dummy names
replace name = subinstr(name, "-", "_", 1)

_cto2_clean_text label
replace list_name = subinstr(list_name, " ", "", .)

end

*===============================================================================
*	Expand Variables (select_multiple, GPS)
*===============================================================================

program define _cto2_expand_vars

syntax, qsframe(string) choicesframe(string) groupsframe(string) ///
	n_repeats(integer) [rename(string) gpsnames(string)]

cwf `qsframe'
compress
drop if question_type < 0
sort order

gen within_order = .
clonevar original_name = name
clonevar desired_varname = name

if "`rename'" != "" {
	cap confirm variable new_name, exact
	if !_rc replace desired_varname = new_name if new_name != ""
	else noisily display as result ///
		"Warning: {bf:rename} specified but no 'new_name' column found."
}

// select_one gets no value labels and select_multiple cannot be expanded
// when the list is missing from the choices sheet
levelsof type2 if inlist(question_type, 2, 3), clean local(used_lists)
frame `choicesframe': levelsof list_name, clean local(defined_lists)
local missing_lists : list used_lists - defined_lists
if "`missing_lists'" != "" {
	noisily display as result ///
		"Warning: choice list(s) referenced but not found (or non-numeric): `missing_lists'"
}

// --- select_multiple: base string row plus one dummy row per option -----
// Row k+1 of an expanded question takes the list's k-th option (choices order).
// Helper names avoid a leading underscore: -frget- silently skips those.
tempname opts
frame copy `choicesframe' `opts'
frame `opts' {
	rename (list_name name label) (type2 optvalue optlabel)
	bysort type2 (order): gen optrank = _n
	by type2: gen noptions = _N
	keep type2 optrank noptions optvalue optlabel
}

gen optrank = 1 if question_type == 3
frlink m:1 type2 optrank, frame(`opts') generate(optlink)
frget noptions, from(optlink)
drop optlink
expand noptions + 1 if question_type == 3 & !missing(noptions)
bysort order: replace within_order = _n if question_type == 3

replace optrank = within_order - 1 if question_type == 3
replace optrank = . if optrank == 0
frlink m:1 type2 optrank, frame(`opts') generate(optlink)
frget optvalue optlabel, from(optlink)
replace labelStata = "#{" + desired_varname + "}: " + optlabel if !missing(optrank)
replace desired_varname = desired_varname + "_" + optvalue if !missing(optrank)
replace name = name + "_" + optvalue if !missing(optrank)
drop optlink optrank noptions optvalue optlabel

// --- geopoint: four components -----------------------------------------
expand 4 if question_type == 7
bysort order: replace within_order = _n if question_type == 7
gen _part = word("Accuracy Latitude Longitude Altitude", within_order) ///
	if question_type == 7
if "`gpsnames'" != "" {
	// gpsnames() lists suffixes as latitude longitude altitude accuracy
	gen _suffix = word("`: word 4 of `gpsnames''" + " " + ///
		"`: word 1 of `gpsnames''" + " " + "`: word 2 of `gpsnames''" + " " + ///
		"`: word 3 of `gpsnames''", within_order) if question_type == 7
	replace desired_varname = desired_varname + _suffix if question_type == 7
	drop _suffix
}
else replace desired_varname = desired_varname + _part if question_type == 7
replace name = name + _part if question_type == 7
replace labelStata = labelStata + ": " + _part if question_type == 7
drop _part

sort order within_order
assert desired_varname != ""

gen _vname_len = strlen(desired_varname)
count if _vname_len > 32
if r(N) > 0 {
	noisily display as error "Variable names exceed Stata's 32-character limit:"
	levelsof desired_varname if _vname_len > 32, clean local(toolong)
	foreach v in `toolong' {
		noisily display as error `"  `v' (`=strlen("`v'")' chars)"'
	}
	exit 198
}
drop _vname_len

bysort desired_varname (order within_order): gen _dup_count = _N
levelsof desired_varname if _dup_count > 1, clean local(dups)
if "`dups'" != "" {
	noisily display as result ///
		"Warning: duplicate variable names detected (keeping first occurrence):"
	foreach d in `dups' {
		noisily display as result "  `d'"
	}
}
by desired_varname: keep if _n == 1
drop _dup_count
sort order within_order
gen n = _n

// --- Wide names for repeat fields --------------------------------------
// Each nesting layer (outermost first, own repeat last) suffixes every
// name with _1 ... _count. shape_vlist keeps the stubs before the last
// layer, with a trailing underscore, for -reshape long-.
gen vlist = name
gen desired_vlist = desired_varname
gen shape_vlist = ""

if `n_repeats' > 0 {

	tempname rg_info
	frame copy `groupsframe' `rg_info'
	frame `rg_info' {
		keep if type == 2
		keep index repetitions within layers_nested
		rename index repeat_group
	}
	frlink m:1 repeat_group, frame(`rg_info')
	frget repetitions within layers_nested, from(`rg_info')
	drop `rg_info'

	frame `groupsframe' {
		forvalues g = 1/`c(N)' {
			if type[`g'] != 2 continue
			local r = index[`g']
			local counts
			forvalues l = `=layers_nested[`g']'(-1)1 {
				local counts `counts' `=nest_repeats_`l'[`g']'
			}
			local counts `counts' `=repetitions[`g']'

			frame `qsframe' {
				foreach c of local counts {
					if "`c'" == "." local c 0
					replace shape_vlist = ustrregexra(desired_vlist, "(\w+)", "$1_") ///
						if repeat_group == `r'
					gen _prev_v = vlist
					gen _prev_d = desired_vlist
					replace vlist = "" if repeat_group == `r'
					replace desired_vlist = "" if repeat_group == `r'
					forvalues k = 1/`c' {
						replace vlist = strtrim(vlist + " " + ///
							ustrregexra(_prev_v, "(\w+)", "$1_`k'")) if repeat_group == `r'
						replace desired_vlist = strtrim(desired_vlist + " " + ///
							ustrregexra(_prev_d, "(\w+)", "$1_`k'")) if repeat_group == `r'
					}
					drop _prev_v _prev_d
				}
			}
		}
	}

	drop if repetitions == 0 & repeat_group > 0
}

gen num_vars = wordcount(vlist)
gen var_stub = cond(num_vars == 1, vlist, "\`var'")

end

*===============================================================================
*	Build Cleaning Commands
*===============================================================================

program define _cto2_build_commands

syntax, qsframe(string) datestyle(string)

cwf `qsframe'

local brek = char(10)
local tab = char(9)
local lbanner = "*" + ("-") * 65

gen _tostring = ///
	"cap tostring " + var_stub + ", replace" + "`brek'" + ///
	`"cap replace "' + var_stub + `" = "" if "' + var_stub + `" == ".""'
gen format_command = ""
replace format_command = _tostring ///
	if (question_type == 1 & !auto_numeric) | (question_type == 3 & within_order == 1)
// autotype: the decision (cto2_num) is made once per field, before the block
replace format_command = ///
	"if \`cto2_num' cap destring " + var_stub + ", replace" + "`brek'" + ///
	"else {" + "`brek'" + ///
	"`tab'" + subinstr(_tostring, "`brek'", "`brek'`tab'", .) + "`brek'" + ///
	"}" ///
	if auto_numeric
drop _tostring
replace format_command = "cap destring " + var_stub + ", replace" ///
	if inlist(question_type, 2, 4, 7) | (question_type == 3 & within_order > 1)

// Dates (5) and datetimes (6): the parsed value replaces the string in place.
// An all-empty column already imports as numeric and only needs the format.
foreach spec in "5 date long `datestyle' %td" "6 clock double `datestyle'hms %tc" {
	tokenize `spec'
	replace format_command = ///
		"cap confirm string variable " + var_stub + "`brek'" + ///
		"if !_rc {" + "`brek'" + ///
		"`tab'gen `3' __cto2_t = `2'(" + var_stub + `", "`4'", 2030)"' + "`brek'" + ///
		"`tab'order __cto2_t, after(" + var_stub + ")" + "`brek'" + ///
		"`tab'drop " + var_stub + "`brek'" + ///
		"`tab'rename __cto2_t " + var_stub + "`brek'" + ///
		"}" + "`brek'" + ///
		"format " + var_stub + " `5'" ///
		if question_type == `1'
}

gen label_command = "label variable " + var_stub + `" ""' + labelStata + `"""'

gen values_command = "cap label values " + var_stub + " " + type2 ///
	if type2 != "" & inlist(question_type, 2, 4)

gen notes_command = cond(labelEnglishen != "", ///
	"cap notes " + var_stub + ": " + labelEnglishen, "")
replace notes_command = notes_command + cond(notes_command != "", "`brek'", "") + ///
	"cap notes " + var_stub + ": relevance conditions: " + relevant if relevant != ""

gen char_command = ///
	cond(labelEnglishen != "", "cap char " + var_stub + "[qtext] " + labelEnglishen + "`brek'", "") + ///
	cond(relevant != "", "cap char " + var_stub + "[logic] " + relevant + "`brek'" + ///
		"cap char " + var_stub + "[verbose_logic] " + long_relevant + "`brek'", "") + ///
	"cap char " + var_stub + "[preloaded] " + cond(preloaded == 1, "1", "0") + ///
	cond(pii, "`brek'cap char " + var_stub + "[cto2_pii] 1", "") + ///
	cond(role_meta, "`brek'cap char " + var_stub + "[cto2_meta] 1", "") + ///
	cond(role_calc, "`brek'cap char " + var_stub + "[cto2_calc] 1", "")

// Fields whose numeric values may carry dk/refused/other codes
gen byte mv_eligible = inlist(question_type, 2, 4) | auto_numeric
replace char_command = char_command + "`brek'cap char " + var_stub + "[cto2_mv] 1" ///
	if mv_eligible

// rename option (new_name column) or gpsnames(); in a repeat loop only the
// stem changes: name_1_2 -> new_1_2
gen rename_command = ""
replace rename_command = "rename " + var_stub + " " + desired_varname ///
	if num_vars == 1 & desired_varname != name
replace rename_command = ///
	`"cap rename \`var' \`=ustrregexrf("\`var'", "^"' + name + ///
	`"", ""' + desired_varname + `"")'"' ///
	if num_vars > 1 & desired_varname != name

// --- Assemble one block per variable ------------------------------------
gen body = format_command + "`brek'" + label_command + ///
	cond(values_command != "", "`brek'" + values_command, "") + ///
	cond(notes_command != "", "`brek'" + notes_command, "") + ///
	"`brek'" + char_command + ///
	cond(rename_command != "", "`brek'" + rename_command, "")

gen command = "`lbanner'" + "`brek'" + ///
	"*`tab'" + name + ": " + labelStata + "`brek'" + ///
	"`lbanner'" + "`brek'"

// autotype: numeric only if every instance parses, has no leading zero (IDs)
// and is short enough for double precision. All repeat instances get the
// same type so that -reshape- can stack them.
replace command = command + ///
	"local cto2_num 1" + "`brek'" + ///
	"foreach var in " + vlist + " {" + "`brek'" + ///
	"`tab'cap confirm string variable \`var', exact" + "`brek'" + ///
	"`tab'if _rc continue" + "`brek'" + ///
	"`tab'" + `"cap assert real(\`var') < . & !ustrregexm(\`var', "^-?0[0-9]") & ustrlen(\`var') < 16 if strtrim(\`var') != """' + "`brek'" + ///
	"`tab'if _rc local cto2_num 0" + "`brek'" + ///
	"}" + "`brek'" ///
	if auto_numeric

replace command = command + ///
	"cap confirm variable " + var_stub + ", exact" + "`brek'" + ///
	"if !_rc {" + "`brek'" + ///
	"`tab'" + subinstr(body, "`brek'", "`brek'`tab'", .) + "`brek'" + ///
	"}" ///
	if num_vars == 1

replace command = command + ///
	"foreach var in " + vlist + " {" + "`brek'" + ///
	"`tab'cap confirm variable \`var', exact" + "`brek'" + ///
	"`tab'if _rc continue" + "`brek'" + ///
	"`tab'" + subinstr(body, "`brek'", "`brek'`tab'", .) + "`brek'" + ///
	"}" ///
	if num_vars > 1

drop body

end

*===============================================================================
*	Write Import Dofile
*===============================================================================

program define _cto2_write_import

syntax, qsframe(string) choicesframe(string) handle(name) ///
	dofile(string) dataname(string) instname(string) ///
	datestyle(string) version(string) want_reshape(integer) ///
	[dk(string) other(string) refused(string) deidvars(string) ///
	corrections(string) keepif(string asis) duplicates(string) dupby(string)]

local fh `handle'
local stata_version = max(`c(stata_version)', 17)

file open `fh' using "`dofile'", write text replace

file write `fh' ///
	"/*" ///
	_n "Title: Import Dofile for `macval(instname)'" ///
	_n "Date Created: `c(current_date)'" ///
	_n "Author: `c(username)'" ///
	_n "Generated by: cto2 v`version'" ///
	_n "Note: This dofile was auto-generated. Edit with care." ///
	_n "*/" _n(2)

_cto2_banner `fh' "Setup"
file write `fh' "clear" _n "frames reset" _n "version `stata_version'" _n ///
	"set more off" _n "cap set maxvar 120000" _n(2)

_cto2_banner `fh' "Import"
file write `fh' ///
	`"import delimited "`macval(dataname)'", clear bindquote(strict) "' ///
	`"case(preserve) maxquotedrows(unlimited) stringcols(_all)"' _n(2)

// One -label define- per choice list, written in a single sorted pass
_cto2_banner `fh' "Labels"
frame `choicesframe' {
	drop if list_name == ""
	sort list_name order
	forvalues i = 1/`c(N)' {
		local first = (`i' == 1) | (list_name[`i'] != list_name[`i' - 1])
		local last = (`i' == _N) | (list_name[`i'] != list_name[`i' + 1])
		if `first' file write `fh' "label define " (list_name[`i']) " ///" _n
		file write `fh' _tab (name1[`i']) `" ""' (label[`i']) `"""' ///
			(cond(`last', "", " ///")) _n
		if `last' file write `fh' _n
	}
}

_cto2_banner `fh' "Clean"
frame `qsframe' {
	forvalues i = 1/`c(N)' {
		file write `fh' (command[`i']) _n(2)
	}
}

_cto2_banner `fh' "Survey Version"
file write `fh' "cap destring formdef_version, replace" _n ///
	`"cap label variable formdef_version "survey version""' _n ///
	"cap char formdef_version[cto2_meta] 1" _n(2)

_cto2_banner `fh' "Survey Unique ID"
file write `fh' "cap rename KEY key" _n `"label variable key "survey uid""' _n(2)

_cto2_banner `fh' "Submission Date"
file write `fh' "cap rename SubmissionDate submissiondate" _n ///
	"cap confirm string variable submissiondate" _n ///
	"if !_rc {" _n ///
	_tab `"gen double __cto2_t = clock(submissiondate, "`datestyle'hms", 2030)"' _n ///
	_tab "order __cto2_t, after(submissiondate)" _n ///
	_tab "drop submissiondate" _n ///
	_tab "rename __cto2_t submissiondate" _n ///
	"}" _n ///
	"cap format submissiondate %tc" _n ///
	`"cap label variable submissiondate "time of survey submission""' _n ///
	"cap char submissiondate[cto2_meta] 1" _n(2)

// Every column is read as text so that leading zeros and decimal precision
// survive; instrument fields were typed above, the rest (e.g. repeat _count
// columns) become numeric where every value is. Instrument fields all carry
// the [preloaded] char.
_cto2_banner `fh' "Columns Not in the Instrument"
file write `fh' "cap ds, not(char preloaded)" _n ///
	"if !_rc {" _n ///
	_tab "foreach v in \`r(varlist)' {" _n ///
	_tab _tab "cap destring \`v', replace" _n ///
	_tab "}" _n ///
	"}" _n(2)

if "`corrections'" != "" {
	_cto2_banner `fh' "Corrections"
	_cto2_write_corrections `fh' `"`macval(corrections)'"'
}

local mv
local sep
foreach pair in "dk .d" "refused .r" "other .o" {
	gettoken opt code : pair
	if "``opt''" == "" continue
	local mv `mv'`sep'``opt'' =`code'
	local sep " \ "
}
if "`mv'" != "" {
	// Only fields tagged by the instrument as numeric or select_one
	_cto2_banner `fh' "Replacing Missing Values"
	file write `fh' "cap ds, has(char cto2_mv)" _n ///
		"if !_rc {" _n ///
		_tab "cap ds \`r(varlist)', has(type numeric)" _n ///
		_tab "if !_rc mvdecode \`r(varlist)', mv(`mv')" _n ///
		"}" _n(2)
}

if `"`keepif'"' != "" {
	_cto2_banner `fh' "Submissions to Keep"
	file write `fh' `"keep if `macval(keepif)'"' _n(2)
}

if "`duplicates'" != "" {
	_cto2_banner `fh' "Duplicate Submissions"
	local nomiss : subinstr local dupby " " ", ", all
	file write `fh' "gen long __cto2_row = _n" _n ///
		"local cto2_order key" _n ///
		"cap confirm variable submissiondate, exact" _n ///
		"if !_rc local cto2_order submissiondate key" _n ///
		"bysort `dupby' (\`cto2_order'): gen __cto2_n = cond(missing(`nomiss'), 1, _N)" _n ///
		"count if __cto2_n > 1" _n ///
		`"display as text "duplicates on `dupby': \`r(N)' submissions in duplicated groups""' _n
	if "`duplicates'" == "first" {
		file write `fh' "by `dupby': drop if __cto2_n > 1 & _n > 1" _n
	}
	else if "`duplicates'" == "last" {
		file write `fh' "by `dupby': drop if __cto2_n > 1 & _n < _N" _n
	}
	else {
		file write `fh' "by `dupby': gen cto2_dup = cond(__cto2_n > 1, _n, 0)" _n ///
			`"label variable cto2_dup "order among duplicate submissions on `dupby' (0 = unique)""' _n
	}
	file write `fh' "sort __cto2_row" _n "drop __cto2_n __cto2_row" _n(2)
}

// With a reshape dofile, identifying variables are dropped there instead
if !`want_reshape' & "`deidvars'" != "" {
	_cto2_banner `fh' "De-identification"
	file write `fh' "foreach v in `deidvars' {" _n ///
		_tab "cap confirm variable \`v', exact" _n ///
		_tab "if !_rc drop \`v'" _n "}" _n
}

file close `fh'

end

*===============================================================================
*	Helper: section banner in a generated dofile
*===============================================================================

program define _cto2_banner

args fh title
local hbanner = "*" + ("=") * 65
file write `fh' "`hbanner'" _n "*" _tab "`title'" _n "`hbanner'" _n(2)

end

*===============================================================================
*	Helper: corrections block in the import dofile
*===============================================================================

// Same CSV layout as a hand-kept corrections log: key, variable, new_value,
// optional condition (an if-expression used instead of key) and any other
// columns (reason, ...), applied in file order. variable == "DROP" drops the
// matching submissions. Rows that match nothing, name a missing variable or
// give text for a numeric variable are reported, never applied.
program define _cto2_write_corrections

args fh path

file write `fh' ///
	"tempname cto2_corr" _n ///
	"frame create \`cto2_corr'" _n ///
	"frame \`cto2_corr' {" _n ///
	_tab `"import delimited "`macval(path)'", clear stringcols(_all) varnames(1) bindquote(strict)"' _n ///
	_tab "foreach col in key variable new_value {" _n ///
	_tab _tab "confirm variable \`col', exact" _n ///
	_tab "}" _n ///
	_tab "cap confirm variable condition, exact" _n ///
	_tab `"if _rc gen condition = """' _n ///
	_tab "local cto2_ncorr = _N" _n ///
	"}" _n ///
	"local cto2_applied 0" _n ///
	"local cto2_dropped 0" _n ///
	"local cto2_skipped 0" _n ///
	"forvalues i = 1/\`cto2_ncorr' {" _n ///
	_tab "frame \`cto2_corr' {" _n ///
	_tab _tab "local cto2_k = strtrim(key[\`i'])" _n ///
	_tab _tab "local cto2_v = strtrim(variable[\`i'])" _n ///
	_tab _tab "local cto2_nv = new_value[\`i']" _n ///
	_tab _tab "local cto2_if = condition[\`i']" _n ///
	_tab "}" _n ///
	_tab `"if \`"\`cto2_if'"' == "" {"' _n ///
	_tab _tab `"if "\`cto2_k'" == "" {"' _n ///
	_tab _tab _tab `"display as error "  corrections row \`i': no key or condition""' _n ///
	_tab _tab _tab "local ++cto2_skipped" _n ///
	_tab _tab _tab "continue" _n ///
	_tab _tab "}" _n ///
	_tab _tab `"local cto2_if \`"key == "\`cto2_k'""'"' _n ///
	_tab "}" _n ///
	_tab "qui count if \`cto2_if'" _n ///
	_tab "if r(N) == 0 {" _n ///
	_tab _tab `"display as error "  corrections row \`i': no matching submission""' _n ///
	_tab _tab "local ++cto2_skipped" _n ///
	_tab _tab "continue" _n ///
	_tab "}" _n ///
	_tab `"if "\`cto2_v'" == "DROP" {"' _n ///
	_tab _tab "drop if \`cto2_if'" _n ///
	_tab _tab "local ++cto2_dropped" _n ///
	_tab _tab "continue" _n ///
	_tab "}" _n ///
	_tab "cap confirm variable \`cto2_v', exact" _n ///
	_tab "if _rc {" _n ///
	_tab _tab `"display as error "  corrections row \`i': variable \`cto2_v' not found""' _n ///
	_tab _tab "local ++cto2_skipped" _n ///
	_tab _tab "continue" _n ///
	_tab "}" _n ///
	_tab "cap confirm string variable \`cto2_v', exact" _n ///
	_tab `"if !_rc qui replace \`cto2_v' = \`"\`cto2_nv'"' if \`cto2_if'"' _n ///
	_tab "else {" _n ///
	_tab _tab `"local cto2_val = cond(ustrregexm(\`"\`cto2_nv'"', "^\.[a-z]?\$"), "\`cto2_nv'", strtrim(string(real(\`"\`cto2_nv'"'), "%21.0g")))"' _n ///
	_tab _tab `"if "\`cto2_val'" == "." & !inlist(strtrim(\`"\`cto2_nv'"'), "", ".") {"' _n ///
	_tab _tab _tab `"display as error "  corrections row \`i': \`cto2_v' is numeric but the new value is not""' _n ///
	_tab _tab _tab "local ++cto2_skipped" _n ///
	_tab _tab _tab "continue" _n ///
	_tab _tab "}" _n ///
	_tab _tab "qui replace \`cto2_v' = \`cto2_val' if \`cto2_if'" _n ///
	_tab "}" _n ///
	_tab "local ++cto2_applied" _n ///
	"}" _n ///
	"frame drop \`cto2_corr'" _n ///
	`"display as text "corrections: \`cto2_applied' applied, \`cto2_dropped' drop rows, \`cto2_skipped' skipped (of \`cto2_ncorr')""' _n(2)

end

*===============================================================================
*	Write Reshape Dofile
*===============================================================================

program define _cto2_write_reshape

syntax, qsframe(string) groupsframe(string) handle(name) ///
	reshapefile(string) instname(string) ///
	savefolder(string) n_repeats(integer) version(string) ///
	[frgetvars(string) deidvars(string) keep(string)]

local fh `handle'
local lbanner = "*" + ("-") * 65
local file_short = ustrregexrf("`instname'", "^.*[/\\]", "")

// varlist_<r>: final variables of repeat r (0 = survey level);
// shapelist_<r>: reshape stubs of repeat r
forvalues r = 0/`n_repeats' {
	local varlist_`r'
	local shapelist_`r'
}
frame `qsframe' {
	forvalues i = 1/`c(N)' {
		local r = repeat_group[`i']
		local varlist_`r' `varlist_`r'' `=desired_varname[`i']'
		local shapelist_`r' `shapelist_`r'' `=shape_vlist[`i']'
	}
}
forvalues r = 0/`n_repeats' {
	local varlist_`r' : list varlist_`r' - deidvars
	local shapelist_`r' : list uniq shapelist_`r'
}

file open `fh' using "`reshapefile'", write text replace

file write `fh' ///
	"/*" ///
	_n "Title: Reshape Dofile for `file_short'" ///
	_n "Date Created: `c(current_date)'" ///
	_n "Author: `c(username)'" ///
	_n "Generated by: cto2 v`version'" ///
	_n "Note: This dofile was auto-generated. Edit with care." ///
	_n "*/" _n(2)

_cto2_banner `fh' "Variable Lists"
file write `fh' "local varlist_0 `varlist_0'" _n(2)

frame `groupsframe' {
	forvalues g = 1/`c(N)' {
		if type[`g'] != 2 continue
		local r = index[`g']
		local rrow_`r' `g'
		if repetitions[`g'] == 0 continue
		file write `fh' "local shape_`r' `shapelist_`r''" _n ///
			"local varlist_`r' `varlist_`r''" _n(2)
	}
}

_cto2_banner `fh' "Reshaping"
file write `fh' "frame rename default survey" _n ///
	`"label data "Survey-level data from `file_short'""' _n ///
	"local frgetvars `frgetvars'" _n(2)

// --- One section per repeat group ---------------------------------------
// Wide names carry one index per nesting level (outermost first), so the
// data are reshaped on the innermost index first, then outwards.
frame `groupsframe' {
	forvalues g = 1/`c(N)' {

		if type[`g'] != 2 | repetitions[`g'] == 0 continue

		local r = index[`g']
		local target = name[`g']
		local target_desc = label[`g']
		local layers = layers_nested[`g']

		// Enclosing repeats, innermost first
		local ancestors
		forvalues l = 1/`layers' {
			local a = nest_level_`l'[`g']
			local ancestors `ancestors' `=name[`rrow_`a'']'
		}
		local sources survey
		forvalues l = `layers'(-1)1 {
			local sources `sources' `: word `l' of `ancestors''
		}

		local hbanner = "*" + ("=") * 65
		file write `fh' "`hbanner'" _n ///
			"*" _tab "Repeat group '`target_desc'' (`target')" _n ///
			"`hbanner'" _n(2)

		// Labels of each stub, from the first wide instance that exists
		local lab_regex = (`layers' * "_[0-9]+") + "_"
		file write `fh' ///
			"local reshape_vars \`shape_`r''" _n ///
			"foreach var in \`reshape_vars' {" _n ///
			_tab `"local stub_var = ustrregexra("\`var'", "(`lab_regex')\$", "")"' _n ///
			_tab "cap ds \`var'*" _n ///
			_tab "foreach cand in \`r(varlist)' {" _n ///
			_tab _tab `"if !ustrregexm("\`cand'", "^\`var'[0-9]+\$") continue"' _n ///
			_tab _tab "local X_\`stub_var' : variable label \`cand'" _n ///
			_tab _tab "local L_\`stub_var' : value label \`cand'" _n ///
			_tab _tab "continue, break" _n ///
			_tab "}" _n ///
			"}" _n(2)

		file write `fh' ///
			"preserve" _n ///
			`"local regex_stubs = ustrregexra(strtrim(stritrim("\`shape_`r''")), " ", "|")"' _n ///
			"local reshaped_vars" _n ///
			"ds *" _n ///
			"foreach _v in \`r(varlist)' {" _n ///
			_tab `"if ustrregexm("\`_v'", "^((\`regex_stubs')\d+)\$") local reshaped_vars \`reshaped_vars' \`_v'"' _n ///
			"}" _n ///
			"keep \`reshaped_vars' key" _n(2)

		local all_keys key
		local level `target' `ancestors'
		local regex `""(_)\b", "_@""'
		foreach lv of local level {
			file write `fh' "`lbanner'" _n ///
				"*" _tab "long on the '`lv'' index" _n ///
				"`lbanner'" _n ///
				`"local reshape_vars = ustrregexra("\`reshape_vars'", `regex')"' _n ///
				"local reshape_vars : list uniq reshape_vars" _n ///
				"reshape long \`reshape_vars', i(`all_keys') j(`lv'_key)" _n ///
				"rename *_ *" _n(2)
			local all_keys `all_keys' `lv'_key
			local regex `""_[0-9]+_@ ?", "_@ ""'
		}

		file write `fh' ///
			`"local reshape_vars = ustrregexra("\`reshape_vars'", "_@", "")"' _n ///
			"frame put \`reshape_vars' `all_keys', into(`target')" _n ///
			"cwf `target'" _n ///
			"egen _n_nonmiss = rownonmiss(\`reshape_vars'), strok" _n ///
			"drop if _n_nonmiss == 0" _n ///
			"drop _n_nonmiss" _n ///
			"isid `all_keys'" _n(2) ///
			"ds" _n ///
			"local present \`r(varlist)'" _n ///
			"local keepvars : list varlist_`r' & present" _n ///
			"foreach var of local keepvars {" _n ///
			_tab `"cap label variable \`var' "\`X_\`var''""' _n ///
			_tab "cap label values \`var' \`L_\`var''" _n ///
			"}" _n ///
			"keep \`keepvars' `all_keys'" _n ///
			"frame survey: restore" _n(2)

		// frgetvars from the survey level and each enclosing repeat
		file write `fh' ///
			"local keys" _n ///
			"foreach frame in `sources' {" _n ///
			_tab `"local keys = cond("\`frame'" == "survey", "key", "\`keys' \`frame'_key")"' _n ///
			_tab "local toget" _n ///
			_tab "foreach var of local frgetvars {" _n ///
			_tab _tab "cap confirm variable \`var', exact" _n ///
			_tab _tab "if !_rc continue" _n ///
			_tab _tab "frame \`frame': cap confirm variable \`var', exact" _n ///
			_tab _tab "if !_rc local toget \`toget' \`var'" _n ///
			_tab "}" _n ///
			_tab `"if "\`toget'" == "" continue"' _n ///
			_tab "frlink m:1 \`keys', frame(\`frame')" _n ///
			_tab "frget \`toget', from(\`frame')" _n ///
			_tab "drop \`frame'" _n ///
			"}" _n(2)

		file write `fh' "compress" _n ///
			`"label data "`target_desc' data from `file_short'""' _n ///
			`"save "`macval(savefolder)'/`target'.dta", replace"' _n ///
			"cwf survey" _n ///
			"drop \`reshaped_vars'" _n(2)
	}
}

_cto2_banner `fh' "Survey-Level"
file write `fh' ///
	"ds" _n ///
	"local present \`r(varlist)'" _n ///
	"local keepvars \`varlist_0' key submissiondate formdef_version cto2_dup `keep'" _n ///
	"local keepvars : list keepvars & present" _n ///
	"keep \`keepvars'" _n ///
	"compress" _n ///
	`"label data "survey-level data from `file_short'""' _n ///
	`"save "`macval(savefolder)'/survey.dta", replace"' _n

file close `fh'

end
