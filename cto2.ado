*! cto2.ado - Stata module to import and minimally clean SurveyCTO data
*! Author: Michael Rozelle <michael.rozelle@wur.nl>
*! Version 2.4.0  Modified:  November 2026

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
	DK(numlist integer max=1) /// value used to indicate "don't know" responses
	OTHER(numlist integer max=1) /// value used to indicate "other (specify)" responses
	REFUSED(numlist integer max=1) /// value used to indicate "refused to answer" responses
	RENAME /// use if you have filled in the "new_name" column and wish to rename variables
	REPLACE /// use to replace existing dofiles
	NUMERIC(namelist) /// use to force specific variables to be read as numeric
	STRING(namelist) /// use to force specific variables to be read as string
	KEEP(namelist) /// use to "keep" survey-level variables generated outside the immediate survey
	CODEBOOK] // export a CSV codebook to savefolder

version 17

local cto2_version 2.4.0

if "`iso'" != "" & "`american'" != "" {
	display as error "Options {bf:iso} and {bf:american} are mutually exclusive."
	exit 198
}
local datestyle "DMY"
if "`american'" != "" local datestyle "MDY"
if "`iso'" != "" local datestyle "YMD"

local want_reshape = ("`reshapefile'" != "")
local original_frame `c(frame)'
tempname fh

// Body runs quietly (only -noisily display- messages show); cleanup always runs
capture noisily quietly {

	noisily display as text "Validating inputs..."

	_cto2_validate, ///
		instname("`instname'") dataname("`dataname'") dofile("`dofile'") ///
		reshapefile("`reshapefile'") savefolder("`savefolder'") ///
		dk("`dk'") other("`other'") refused("`refused'") ///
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
		qsframe(`qs') instname("`instname'") ///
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
		groupsframe(`groups') ///
		rename("`rename'") n_repeats(`n_repeats')

	noisily display as text "Building cleaning commands..."

	_cto2_build_commands, ///
		qsframe(`qs') datestyle("`datestyle'") ///
		rename("`rename'")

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
				note repeat_count type name numeric_calculate ///
				rename_command {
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
*	Phase 1: Validate Inputs
*===============================================================================

program define _cto2_validate

syntax, instname(string) dataname(string) dofile(string) ///
	want_reshape(integer) ///
	[reshapefile(string) savefolder(string) dk(string) other(string) ///
	refused(string) REPLACE CODEBOOK]

confirm file "`instname'"
confirm file "`dataname'"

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
	[rename(string) string(string) numeric(string)]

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

count if ustrregexm(type, "or_other")
if r(N) > 0 {
	noisily display as result ///
		"Warning: or_other fields detected. Auto-generated _other columns need manual handling."
}

drop if question_type == -222

gen order = _n

end

*===============================================================================
*	Phase 3: Parse Group/Repeat Structure
*===============================================================================

program define _cto2_parse_groups

syntax, qsframe(string) rawframe(string) groupsframe(string)

cwf `qsframe'
sort order

// --- Assign group/repeat IDs using stack approach --------------------
// Each row gets the ID of the *innermost* group/repeat it sits in
// (0 = survey level), tracked via stack locals.

gen group = 0
gen repeat_group = 0

local n_groups = 0
local n_repeats = 0
local groupstack 0
local repeatstack 0

forvalues i = 1/`c(N)' {

	if type[`i'] == "begin_group" {
		local ++n_groups
		local groupstack `groupstack' `n_groups'
	}
	else if type[`i'] == "end_group" {
		// Pop last element
		local wc : word count `groupstack'
		if `wc' > 1 {
			local groupstack_new
			forvalues w = 1/`=`wc'-1' {
				local groupstack_new `groupstack_new' `:word `w' of `groupstack''
			}
			local groupstack `groupstack_new'
		}
		else {
			local groupstack 0
		}
	}
	else if type[`i'] == "begin_repeat" {
		local ++n_repeats
		local repeatstack `repeatstack' `n_repeats'
	}
	else if type[`i'] == "end_repeat" {
		local wc : word count `repeatstack'
		if `wc' > 1 {
			local repeatstack_new
			forvalues w = 1/`=`wc'-1' {
				local repeatstack_new `repeatstack_new' `:word `w' of `repeatstack''
			}
			local repeatstack `repeatstack_new'
		}
		else {
			local repeatstack 0
		}
	}

	// Assign current innermost group/repeat
	replace group = real(word("`groupstack'", -1)) in `i'
	replace repeat_group = real(word("`repeatstack'", -1)) in `i'
}

// --- Build groups frame ---------------------------------------------
// Extract begin_group and begin_repeat rows into the groups frame
cwf `groupsframe'

// Define groups frame structure
frame `qsframe' {

	local n_groups = 0
	local n_repeats = 0
	local n_posted = 0
	local groupstack_idx 0
	local repeatstack_idx 0

	// Create groups frame with proper structure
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

	forvalues i = 1/`c(N)' {

		if type[`i'] == "begin_group" {

			local ++n_groups
			local groupstack_idx `groupstack_idx' `n_groups'

			// Find first real variable after this group boundary
			// Skip GPS (7) and select_multiple (3) to avoid suffix collisions
			local j = `i' + 1
			local found_example = 0
			while `j' <= `c(N)' & !`found_example' {
				local qt = question_type[`j']
				if `qt' > 0 & !inlist(`qt', 3, 7) {
					local found_example = 1
				}
				else {
					local ++j
				}
			}
			if !`found_example' local j = `i' + 1

			local parent = word("`groupstack_idx'", -2)
			if "`parent'" == "" local parent 0

			local ++n_posted
			frame post `groupsframe' (`n_posted') (1) (name[`i']) (labelStata[`i']) ///
				(repeat_count[`i']) (.) (`i') (`n_groups') ///
				(relevant[`i']) (`parent') (name[`j']) (0) ("") ("")

		}
		else if type[`i'] == "begin_repeat" {

			local ++n_repeats
			local repeatstack_idx `repeatstack_idx' `n_repeats'

			// Find first real variable
			local j = `i' + 1
			local found_example = 0
			while `j' <= `c(N)' & !`found_example' {
				local qt = question_type[`j']
				if `qt' > 0 & `qt' != 7 & repeat_group[`j'] == `n_repeats' {
					local found_example = 1
				}
				else {
					local ++j
				}
			}
			if !`found_example' local j = `i' + 1

			local parent = word("`repeatstack_idx'", -2)
			if "`parent'" == "" local parent 0

			local ++n_posted
			frame post `groupsframe' (`n_posted') (2) (name[`i']) (labelStata[`i']) ///
				(repeat_count[`i']) (.) (`i') (`n_repeats') ///
				(relevant[`i']) (`parent') (name[`j']) (0) ("key") ("")

		}
		else if type[`i'] == "end_group" {
			local wc : word count `groupstack_idx'
			if `wc' > 1 {
				local groupstack_new
				forvalues w = 1/`=`wc'-1' {
					local groupstack_new `groupstack_new' `:word `w' of `groupstack_idx''
				}
				local groupstack_idx `groupstack_new'
			}
			else {
				local groupstack_idx 0
			}
		}
		else if type[`i'] == "end_repeat" {
			local wc : word count `repeatstack_idx'
			if `wc' > 1 {
				local repeatstack_new
				forvalues w = 1/`=`wc'-1' {
					local repeatstack_new `repeatstack_new' `:word `w' of `repeatstack_idx''
				}
				local repeatstack_idx `repeatstack_new'
			}
			else {
				local repeatstack_idx 0
			}
		}
	}
}

// --- Count repetitions from raw data variable names -----------------
cwf `groupsframe'

local n_repeats = 0
count if type == 2
local n_repeats = `r(N)'

if `n_repeats' > 0 {

	// Get all variable names from raw data once (avoid frame switching in loop)
	frame `rawframe': ds *
	local all_raw_vars `r(varlist)'

	forvalues i = 1/`c(N)' {

		if type[`i'] != 2 continue

		local repeat_var = example_var[`i']

		// Walk up nesting to find actual data variable name
		local nest = within[`i']
		local layers = 0
		while `nest' != 0 {
			local ++layers
			replace layers_nested = `layers' in `i'

			// Match any parent repetition index -- with ragged nesting
			// (e.g. var_2_3 present but parent block 1 has only 2 repeats),
			// anchoring to _1 would undercount repetitions
			local repeat_var `repeat_var'_[0-9]+

			// Find the parent repeat group row
			levelsof row_n if type == 2 & index == `nest', clean local(parent_row)

			// Track nesting info
			cap gen int nest_level_`layers' = .
			replace nest_level_`layers' = `nest' in `i'

			// Add parent key to this group's key chain
			replace keys = keys + " " + name[`parent_row'] + "_key" in `i'

			cap gen int nest_repeats_`layers' = .
			replace nest_repeats_`layers' = repetitions[`parent_row'] in `i'

			local nest = within[`parent_row']
		}

		// Add own key
		replace keys = keys + " " + name[`i'] + "_key" in `i'

		// Count repetitions from pre-fetched variable list (no frame switch)
		local max_num = 0
		foreach var in `all_raw_vars' {
			if ustrregexm("`var'", "^`repeat_var'_([0-9]+)$") {
				local num = real(ustrregexra("`var'", ".*_(\d+)$", "$1"))
				if !missing(`num') & `num' > `max_num' local max_num = `num'
			}
		}

		replace repetitions = `max_num' in `i'
	}

	// Record max nesting depth
	sum layers_nested, meanonly
	local nest_layers = `r(max)'
}

// --- Build cumulative relevance conditions --------------------------
// For groups (type == 1)
forvalues i = `c(N)'(-1)1 {

	if type[`i'] != 1 continue

	replace cumulative_con = cond(conditions != "", "(" + conditions + ")", "") in `i'
	local w = within[`i']
	while `w' != 0 {
		// Find the row for this parent group
		levelsof row_n if type == 1 & index == `w', clean local(parent_row)
		if "`parent_row'" != "" {
			local parent_con = conditions[`parent_row']
			if "`parent_con'" != "" {
				replace cumulative_con = "(`parent_con')" + ///
					cond(cumulative_con != "", " and " + cumulative_con, "") in `i'
			}
			local w = within[`parent_row']
		}
		else {
			local w = 0
		}
	}
}

// For repeat groups (type == 2)
forvalues i = `c(N)'(-1)1 {

	if type[`i'] != 2 continue

	replace cumulative_con = cond(conditions != "", "(" + conditions + ")", "") in `i'
	local w = within[`i']
	while `w' != 0 {
		levelsof row_n if type == 2 & index == `w', clean local(parent_row)
		if "`parent_row'" != "" {
			local parent_con = conditions[`parent_row']
			if "`parent_con'" != "" {
				replace cumulative_con = "(`parent_con')" + ///
					cond(cumulative_con != "", " and " + cumulative_con, "") in `i'
			}
			local w = within[`parent_row']
		}
		else {
			local w = 0
		}
	}
}

// --- Apply group conditions back to questions -----------------------
// Each condition is parenthesised before joining with "and", so that
// "or" inside a parent condition keeps its meaning
cwf `qsframe'
gen byte _wrapped = 0

// Apply non-repeat group conditions
frame `groupsframe' {
	local g_n = `c(N)'
	forvalues i = 1/`g_n' {
		if type[`i'] == 1 {
			local g_idx = index[`i']
			local g_con = cumulative_con[`i']
			if "`g_con'" != "" {
				frame `qsframe' {
					replace relevant = "`g_con'" + ///
						cond(relevant != "", " and (" + relevant + ")", "") ///
						if group == `g_idx'
					replace _wrapped = 1 if group == `g_idx'
				}
			}
		}
	}
}

// Apply repeat group conditions
frame `groupsframe' {
	forvalues i = 1/`g_n' {
		if type[`i'] == 2 {
			local r_idx = index[`i']
			local r_con = cumulative_con[`i']
			if "`r_con'" != "" {
				frame `qsframe': replace relevant = "`r_con'" + ///
					cond(relevant != "", " and " + ///
					cond(_wrapped, relevant, "(" + relevant + ")"), "") ///
					if repeat_group == `r_idx'
			}
		}
	}
}

// --- Build verbose relevance (expand variable references) -----------
cwf `qsframe'
drop _wrapped
clonevar long_relevant = relevant

// Collect the set of variable names referenced in any relevance
// condition in one pass, so the replacement loop below only touches
// those questions (instead of a full-frame regex scan per question)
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
	replace long_relevant = ///
		ustrregexra(long_relevant, "#\{`vname'\}", "'`varlabel''")
}

// Add label for group type in groups frame
cwf `groupsframe'
label define group_type 1 "Standard Group" 2 "Repeat Group", replace
label values type group_type

end

*===============================================================================
*	Phase 4: Parse Choices Sheet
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
if "`dk'" != "" replace name1 = ".d" if name == "`dk'"
if "`refused'" != "" replace name1 = ".r" if name == "`refused'"
if "`other'" != "" replace name1 = ".o" if name == "`other'"

// SurveyCTO writes -777 as _777 in select_multiple dummy names
replace name = subinstr(name, "-", "_", 1)

_cto2_clean_text label
replace list_name = subinstr(list_name, " ", "", .)

end

*===============================================================================
*	Phase 5: Expand Variables (select_multiple, GPS)
*===============================================================================

program define _cto2_expand_vars

syntax, qsframe(string) choicesframe(string) groupsframe(string) ///
	n_repeats(integer) [rename(string)]

cwf `qsframe'
compress
drop if question_type < 0
sort order

gen within_order = .
clonevar original_name = name
clonevar desired_varname = name

if "`rename'" != "" {
	cap confirm variable new_name, exact
	if !_rc {
		replace desired_varname = new_name if !missing(new_name) & new_name != ""
	}
	else {
		noisily display as result ///
			"Warning: {bf:rename} specified but no 'new_name' column found."
	}
}

// --- Warn about choice lists missing from the choices sheet ---------
// (select_one gets no value labels; select_multiple cannot be expanded)
levelsof type2 if inlist(question_type, 2, 3), clean local(used_lists)
frame `choicesframe': levelsof list_name, clean local(defined_lists)
local missing_lists : list used_lists - defined_lists
if "`missing_lists'" != "" {
	noisily display as result ///
		"Warning: choice list(s) referenced but not found (or non-numeric): `missing_lists'"
}

// --- Expand select_multiple variables -------------------------------
gen n = _n
levelsof order if question_type == 3, clean local(mult_selects)

foreach i in `mult_selects' {

	levelsof n if order == `i', clean local(j)
	local vname = desired_varname[`j']
	local vallabel = type2[`j']

	frame `choicesframe' {
		levelsof order if list_name == "`vallabel'"
		local options `r(levels)'
		local levels = `r(r)'
		local expansion = `levels' + 1
	}

	expand `expansion' if order == `i'
	bysort order (within_order): replace within_order = _n if order == `i'

	local s = 1
	foreach row in `options' {

		local ++s
		frame `choicesframe': local value = name[`row']
		frame `choicesframe': local lab = label[`row']

		replace desired_varname = desired_varname + "_" + "`value'" ///
			if order == `i' & within_order == `s'
		replace name = name + "_" + "`value'" ///
			if order == `i' & within_order == `s'
		replace labelStata = "#{`vname'}: `lab'" ///
			if order == `i' & within_order == `s'
	}

	sort order within_order
	replace n = _n
}

// --- Expand GPS variables -------------------------------------------
levelsof order if question_type == 7, clean local(gps_vars)

foreach i in `gps_vars' {

	expand 4 if order == `i'
	bysort order (within_order): replace within_order = _n if order == `i'

	local s = 0
	foreach f in Accuracy Latitude Longitude Altitude {
		local ++s
		replace desired_varname = desired_varname + "`f'" ///
			if within_order == `s' & order == `i'
		replace name = name + "`f'" ///
			if within_order == `s' & order == `i'
		replace labelStata = labelStata + ": `f'" ///
			if within_order == `s' & order == `i'
	}
}

assert !missing(desired_varname)

// Validate variable name lengths (Stata 32-char limit)
gen _vname_len = strlen(desired_varname)
count if _vname_len > 32
if `r(N)' > 0 {
	noisily display as error "Variable names exceed Stata's 32-character limit:"
	levelsof desired_varname if _vname_len > 32, clean local(toolong)
	foreach v in `toolong' {
		noisily display as error `"  `v' (`=strlen("`v'")' chars)"'
	}
	drop _vname_len
	exit 198
}
drop _vname_len

// Warn about duplicate variable names, then keep first occurrence
bysort desired_varname (order): gen _dup_count = _N
count if _dup_count > 1
if `r(N)' > 0 {
	noisily display as result ///
		"Warning: duplicate variable names detected (keeping first occurrence):"
	levelsof desired_varname if _dup_count > 1, clean local(dups)
	foreach d in `dups' {
		noisily display as result "  `d'"
	}
}
drop _dup_count
bysort desired_varname (order): keep if _n == 1
sort order within_order
replace n = _n

// --- Build variable lists for reshape -------------------------------
gen vlist = name
gen desired_vlist = desired_varname
gen shape_vlist = ""

if `n_repeats' > 0 {

	// Get repeat group info into questions frame
	frame `groupsframe' {
		// Build a temporary dataset of repeat group info
		tempname rg_info
		frame copy `groupsframe' `rg_info'
		frame `rg_info' {
			keep if type == 2
			keep index repetitions within layers_nested
			rename index repeat_group

			// Also keep nesting variables
			cap ds nest_level_* nest_repeats_*
			if !_rc {
				local nest_vars `r(varlist)'
			}
		}
	}

	frlink m:1 repeat_group, frame(`rg_info')
	frget repetitions within layers_nested, from(`rg_info')
	cap frget `nest_vars', from(`rg_info')
	cap drop `rg_info'

	// Build vlist/desired_vlist with repeat numbering
	frame `groupsframe' {

		count if type == 2
		local n_rg = `r(N)'

		forvalues r = 1/`n_rg' {

			// Only process repeat groups that actually have repetitions
			levelsof repetitions if type == 2 & index == `r', clean local(reps)
			levelsof layers_nested if type == 2 & index == `r', clean local(layers)
			if "`layers'" == "" local layers 0

			forvalues l = `layers'(-1)0 {

				frame `qsframe' {

					tempvar prev_vlist prev_desired
					clonevar `prev_vlist' = vlist
					clonevar `prev_desired' = desired_vlist

					// Create shape stubs with trailing underscore
					replace shape_vlist = ///
						ustrregexra(`prev_desired', "(\w+)", "$1_") ///
						if repeat_group == `r'

					replace vlist = "" if repeat_group == `r'
					replace desired_vlist = "" if repeat_group == `r'
				}

				if `l' == 0 {
					local layer_repeats `reps'
				}
				else {
					frame `groupsframe' {
						levelsof nest_repeats_`l' if type == 2 & index == `r', ///
							clean local(layer_repeats)
					}
				}

				if "`layer_repeats'" == "" | "`layer_repeats'" == "." {
					local layer_repeats 0
				}

				forvalues c = 1/`layer_repeats' {
					frame `qsframe' {
						replace vlist = vlist + " " + ///
							ustrregexra(`prev_vlist', "(\b\w+\b)", "$1_`c' ") ///
							if repeat_group == `r'
						replace desired_vlist = desired_vlist + " " + ///
							ustrregexra(`prev_desired', "(\b\w+\b)", "$1_`c' ") ///
							if repeat_group == `r'
					}
				}
			}
		}
	}

	// Drop variables with 0 repetitions
	drop if repetitions == 0 & repeat_group > 0
}

// Build variable count and stub for command generation
gen num_vars = wordcount(vlist)
gen var_stub = cond(num_vars == 1, vlist, "\`var'")

// --- Build per-repeat-group variable lists --------------------------
// These are stored as locals via c_local for the write phases

end

*===============================================================================
*	Phase 6: Build Cleaning Commands
*===============================================================================

program define _cto2_build_commands

syntax, qsframe(string) datestyle(string) [rename(string)]

cwf `qsframe'

local brek = char(10)
local tab = char(9)
local tab2 `tab'`tab'
local hbanner = "*" + ("=") * 65
local lbanner = "*" + ("-") * 65

// --- Variable label command -----------------------------------------
gen label_command = "label variable " + var_stub + `" ""' + labelStata + `"""'

// --- Format/type command --------------------------------------------
gen format_command = ""

// String variables: tostring + clean missing dots
replace format_command = ///
	"cap tostring " + var_stub + ", replace" + "`brek'" + ///
	`"cap replace "' + var_stub + `" = "" if "' + var_stub + `" == ".""' ///
	if question_type == 1 | (question_type == 3 & within_order == 1)

// Numeric variables: destring
replace format_command = "cap destring " + var_stub + ", replace" ///
	if inlist(question_type, 2, 4, 7) ///
	| (question_type == 3 & within_order > 1)

// Date variables
if "`datestyle'" == "YMD" {
	// ISO format -- try YMD first
	replace format_command = ///
		"tempvar date" + "`brek'" + ///
		"clonevar \`date' = " + var_stub + "`brek'" + ///
		`"cap replace "' + var_stub + `" = """' + "`brek'" + ///
		"if _rc replace " + var_stub + " = ." + "`brek'" + ///
		"destring " + var_stub + ", replace" + "`brek'" + ///
		`"cap replace "' + var_stub + ///
		`" = date(\`date', "YMD", 2030) if !missing(\`date')"' + "`brek'" + ///
		`"format "' + var_stub + `" %td"' ///
		if question_type == 5
}
else {
	// DMY or MDY
	replace format_command = ///
		"tempvar date" + "`brek'" + ///
		"clonevar \`date' = " + var_stub + "`brek'" + ///
		`"cap replace "' + var_stub + `" = """' + "`brek'" + ///
		"if _rc replace " + var_stub + " = ." + "`brek'" + ///
		"destring " + var_stub + ", replace" + "`brek'" + ///
		`"cap replace "' + var_stub + ///
		`" = date(\`date', "`datestyle'", 2030) if !missing(\`date')"' + "`brek'" + ///
		`"format "' + var_stub + `" %td"' ///
		if question_type == 5
}

// Datetime variables
if "`datestyle'" == "YMD" {
	replace format_command = ///
		"tempvar date" + "`brek'" + ///
		"clonevar \`date' = " + var_stub + "`brek'" + ///
		`"cap replace "' + var_stub + `" = """' + "`brek'" + ///
		"if _rc replace " + var_stub + " = ." + "`brek'" + ///
		"destring " + var_stub + ", replace" + "`brek'" + ///
		`"cap replace "' + var_stub + ///
		`" = clock(\`date', "YMDhms", 2030) if !missing(\`date')"' + "`brek'" + ///
		`"format "' + var_stub + `" %tc"' ///
		if question_type == 6
}
else {
	replace format_command = ///
		"tempvar date" + "`brek'" + ///
		"clonevar \`date' = " + var_stub + "`brek'" + ///
		`"cap replace "' + var_stub + `" = """' + "`brek'" + ///
		"if _rc replace " + var_stub + " = ." + "`brek'" + ///
		"destring " + var_stub + ", replace" + "`brek'" + ///
		`"cap replace "' + var_stub + ///
		`" = clock(\`date', "`datestyle'hms", 2030) if !missing(\`date')"' + "`brek'" + ///
		`"format "' + var_stub + `" %tc"' ///
		if question_type == 6
}

// --- Value label command --------------------------------------------
gen values_command = "cap label values " + var_stub + " " + type2 ///
	if !missing(type2) & inlist(question_type, 2, 4)

// --- Notes command --------------------------------------------------
gen notes_command = "cap notes " + var_stub + ": " + labelEnglishen + ///
	"`brek'" + "cap notes " + var_stub + ": relevance conditions: " + relevant

// --- Characteristics command ----------------------------------------
gen char_command = ///
	"cap char " + var_stub + "[qtext] " + labelEnglishen + "`brek'" + ///
	"cap char " + var_stub + "[logic] " + relevant + "`brek'" + ///
	"cap char " + var_stub + "[verbose_logic] " + long_relevant + "`brek'" + ///
	"cap char " + var_stub + "[preloaded] " + cond(preloaded == 1, "1", "0")

// --- Rename command (if applicable) ----------------------------------
gen rename_command = ""
if "`rename'" != "" {
	cap confirm variable new_name, exact
	if !_rc {
		replace rename_command = ///
			`"cap rename "' + var_stub + ///
			`" \`=ustrregexrf(""' + var_stub + ///
			`"", "^"' + name + `"", ""' + desired_varname + `"")'"' ///
			if !missing(new_name) & new_name != name
	}
}

// --- Assemble full command ------------------------------------------
// Each variable block: wrapped in cap confirm variable / if !_rc { }
// For multi-value variables (repeat groups), use foreach loop

gen command = ""

// Single-variable commands: wrap in confirm/if block
replace command = ///
	"`lbanner'" + "`brek'" + ///
	"*`tab'" + name + ": " + labelStata + "`brek'" + ///
	"`lbanner'" + "`brek'" + ///
	"cap confirm variable " + var_stub + ", exact" + "`brek'" + ///
	"if !_rc {" + "`brek'" + ///
	"`tab'" + label_command + "`brek'" + ///
	"`tab'" + format_command + "`brek'" + ///
	cond(!missing(values_command), "`tab'" + values_command + "`brek'", "") + ///
	"`tab'" + notes_command + "`brek'" + ///
	"`tab'" + char_command + "`brek'" + ///
	"}" ///
	if num_vars == 1

// Multi-variable commands (repeat group vars): use foreach loop
// The rename command must sit *inside* the loop -- after it, \`var' is
// empty and the (captured) rename silently does nothing
replace command = ///
	"`lbanner'" + "`brek'" + ///
	"*`tab'" + name + ": " + labelStata + "`brek'" + ///
	"`lbanner'" + "`brek'" + ///
	"foreach var in " + vlist + " {" + "`brek'" + ///
	"`tab'" + "cap confirm variable \`var', exact" + "`brek'" + ///
	"`tab'" + "if _rc continue" + "`brek'" + ///
	"`tab'" + label_command + "`brek'" + ///
	"`tab'" + format_command + "`brek'" + ///
	cond(!missing(values_command), "`tab'" + values_command + "`brek'", "") + ///
	"`tab'" + notes_command + "`brek'" + ///
	"`tab'" + char_command + "`brek'" + ///
	cond(rename_command != "", "`tab'" + rename_command + "`brek'", "") + ///
	"}" ///
	if num_vars > 1

// Single-variable renames go after the confirm/if block
replace command = command + "`brek'" + rename_command ///
	if num_vars == 1 & rename_command != ""

end

*===============================================================================
*	Phase 7: Write Import Dofile
*===============================================================================

program define _cto2_write_import

syntax, qsframe(string) choicesframe(string) handle(name) ///
	dofile(string) dataname(string) instname(string) ///
	datestyle(string) version(string) want_reshape(integer) ///
	[dk(string) other(string) refused(string) deidvars(string)]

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
	`"case(preserve) maxquotedrows(unlimited)"' _n(2)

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
	`"cap label variable formdef_version "survey version""' _n(2)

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
	`"cap label variable submissiondate "time of survey submission""' _n(2)

local mv
local sep
foreach pair in "dk .d" "refused .r" "other .o" {
	gettoken opt code : pair
	if "``opt''" == "" continue
	local mv `mv'`sep'``opt'' =`code'
	local sep " \ "
}
if "`mv'" != "" {
	_cto2_banner `fh' "Replacing Missing Values"
	file write `fh' "mvdecode _all, mv(`mv')" _n(2)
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
*	Phase 8: Write Reshape Dofile
*===============================================================================

program define _cto2_write_reshape

syntax, qsframe(string) groupsframe(string) handle(name) ///
	reshapefile(string) instname(string) ///
	savefolder(string) n_repeats(integer) version(string) ///
	[frgetvars(string) deidvars(string) keep(string)]

local brek = char(10)
local tab = char(9)
local tab2 = "`tab'`tab'"
local hbanner = "*" + ("=") * 65
local lbanner = "*" + ("-") * 65

// Extract short instrument filename
local file_short = ustrregexrf("`instname'", "^.*[/\\]", "")

// --- Build variable lists -------------------------------------------
// varlist_0: survey-level variables
// varlist_i: variables for repeat group i
// shapelist_i: reshape stub variables for repeat group i

frame `qsframe' {

	// Survey-level variables
	local varlist_0
	forvalues i = 1/`c(N)' {
		if repeat_group[`i'] == 0 {
			local vn = desired_varname[`i']
			local varlist_0 `varlist_0' `vn'
		}
	}
	if "`deidvars'" != "" {
		local varlist_0 : list varlist_0 - deidvars
	}

	// Per-repeat-group variables
	forvalues rg = 1/`n_repeats' {

		local varlist_`rg'
		local shapelist_`rg'

		forvalues i = 1/`c(N)' {
			if repeat_group[`i'] == `rg' {
				local vn = desired_varname[`i']
				local varlist_`rg' `varlist_`rg'' `vn'

				local sv = shape_vlist[`i']
				if "`sv'" != "" {
					local shapelist_`rg' `shapelist_`rg'' `sv'
				}
			}
		}

		if "`deidvars'" != "" {
			local varlist_`rg' : list varlist_`rg' - deidvars
		}

		// Deduplicate shape list
		local shapelist_`rg' : list uniq shapelist_`rg'
	}
}

// --- Open file and write header -------------------------------------
local fh `handle'
file open `fh' using "`reshapefile'", write text replace

file write `fh' ///
	"/*" ///
	_n "Title: Reshape Dofile for `file_short'" ///
	_n "Date Created: `c(current_date)'" ///
	_n "Author: `c(username)'" ///
	_n "Generated by: cto2 v`version'" ///
	_n "Note: This dofile was auto-generated. Edit with care." ///
	_n "*/" _n(3)

// Variable list macros
file write `fh' ///
	"`hbanner'" ///
	_n "* 	Handy Macros" _n ///
	"`hbanner'" _n(2) ///
	"`lbanner'" _n ///
	"*	Reshapable Variables" _n ///
	"`lbanner'" _n(2)

file write `fh' `"local varlist_0 `varlist_0'"' _n(2)

frame `groupsframe' {
	forvalues i = 1/`c(N)' {
		if type[`i'] != 2 continue
		local idx = index[`i']
		local reps = repetitions[`i']
		if `reps' != 0 {
			file write `fh' "local shape_`idx' `shapelist_`idx''" _n(2)
			file write `fh' "local varlist_`idx' `varlist_`idx''" _n(2)
		}
	}
}

// --- Reshape section ------------------------------------------------
file write `fh' ///
	"`hbanner'" ///
	_n "* 	Reshaping" _n ///
	"`hbanner'" ///
	_n(2) "frame rename default survey" _n ///
	`"label data "Survey-level data from `file_short'""' _n(2) ///
	`"local frgetvars `frgetvars'"'

if "`deidvars'" != "" {
	file write `fh' _n `"local deidvars `deidvars'"'
}

// --- Write reshape commands for each repeat group -------------------
frame `groupsframe' {

	forvalues i = 1/`c(N)' {

		if type[`i'] != 2 continue
		if repetitions[`i'] == 0 continue

		local rg_idx = index[`i']
		local all_keys key
		local layers_nested = layers_nested[`i']
		local target_desc = label[`i']
		local target_name = name[`i']
		local counter = -1
		local lab_regex = (`layers_nested' * "_[0-9]+") + "_"
		local previous_frames

		forvalues k = `layers_nested'(-1)0 {

			local ++counter

			if `k' == `layers_nested' {

				local prev_desc "Survey-Level"
				local prev_name survey
				local prev_key "key"
				local regex `""(_)\b", "_@""'

				file write `fh' ///
					_n(2) ///
					"`hbanner'" _n ///
					"*	Reshape to level of '`target_desc''" _n ///
					"`hbanner'" _n(2) ///
					`"local reshape_vars \`shape_`rg_idx''"' _n ///
					"foreach var in \`reshape_vars' {" _n ///
					_tab `"local stub_var = ustrregexra("\`var'", "(`lab_regex')\$", "")"' _n ///
					_tab "cap ds \`var'*" _n ///
					_tab "foreach cand in \`r(varlist)' {" _n ///
					_tab _tab `"if !ustrregexm("\`cand'", "^\`var'[0-9]+\$") continue"' _n ///
					_tab _tab "local X_\`stub_var' : variable label \`cand'" _n ///
					_tab _tab "local L_\`stub_var' : value label \`cand'" _n ///
					_tab _tab "continue, break" _n ///
					_tab "}" _n ///
					"}"
			}
			else {

				if `counter' == 1 {
					local prev_desc `target_desc'
					local prev_name `target_name'
				}
				else {
					local u = `k' + 1
					local w_idx = nest_level_`u'[`i']
					levelsof row_n if type == 2 & index == `w_idx', clean local(w)
					local prev_desc = label[`w']
					local prev_name = name[`w']
				}

				local prev_key `prev_name'_key
				local regex `""_[0-9]+_@ ?", "_@ ""'
			}

			if `counter' == 0 {
				local to `i'
				local previous_frames survey
			}
			else {
				local p = `k' + 1
				local pf_idx = nest_level_`p'[`i']
				levelsof row_n if type == 2 & index == `pf_idx', clean local(pf_row)
				local prev_frame = name[`pf_row']
				local to_idx = nest_level_`counter'[`i']
				levelsof row_n if type == 2 & index == `to_idx', clean local(to)
				local previous_frames `previous_frames' `prev_frame'
			}

			local to_desc = label[`to']
			local to_name = name[`to']
			local to_key `to_name'_key

			file write `fh' ///
				_n(2) ///
				"`lbanner'" _n ///
				"*	Reshape to level of '`to_desc'' from '`prev_desc''" _n ///
				"`lbanner'" _n(2) ///
				`"local reshape_vars = ustrregexra("\`reshape_vars'", `regex')"' _n ///
				`"local reshape_vars : list uniq reshape_vars"' _n(2)

			if `k' == `layers_nested' {

				// Use ds instead of findregex (dependency removed)
				file write `fh' ///
					`"preserve"' _n(2) ///
					`"local regex_stubs = ustrregexra(strtrim(stritrim("\`shape_`rg_idx''")), " ", "|")"' _n ///
					`"local reshaped_vars"' _n ///
					`"ds *"' _n ///
					`"foreach _v in \`r(varlist)' {"' _n ///
					_tab `"if ustrregexm("\`_v'", "^((\`regex_stubs')\d+)$") {"' _n ///
					_tab _tab `"local reshaped_vars \`reshaped_vars' \`_v'"' _n ///
					_tab "}" _n ///
					"}" _n ///
					`"keep \`reshaped_vars' `all_keys'"' _n(2)
			}

			// Reshape long + rename trailing underscores (Stata 17 syntax)
			file write `fh' ///
				"reshape long \`reshape_vars', i(`all_keys') j(`to_key')" _n ///
				`"rename *_ *"' _n

			local all_keys `all_keys' `to_key'

			if `k' == 0 {

				// Drop empty obs (replaces missings dropobs)
				file write `fh' ///
					`"local reshape_vars = ustrregexra("\`reshape_vars'", "_@", "")"' _n ///
					"frame put \`reshape_vars' `all_keys', into(`target_name')" _n ///
					"cwf `target_name'" _n ///
					`"egen _n_nonmiss = rownonmiss(\`reshape_vars'), strok"' _n ///
					`"drop if _n_nonmiss == 0"' _n ///
					`"drop _n_nonmiss"' _n ///
					"isid `all_keys'" _n(2) ///
					"ds" _n ///
					"local present \`r(varlist)'" _n ///
					"local keepvars : list varlist_`rg_idx' & present" _n ///
					`"foreach var of local keepvars {"' _n ///
					_tab `"cap label variable \`var' "\`X_\`var''""' _n ///
					_tab `"cap label values \`var' \`L_\`var''"' _n ///
					"}" _n ///
					"keep \`keepvars' `all_keys'" _n(2) ///
					`"frame survey: restore"' _n(2)

				// frget from parent frames
				file write `fh' ///
					`"local j = 0"' _n ///
					`"foreach frame in `previous_frames' {"' _n(2) ///
					_tab `"local ++j"' _n ///
					_tab `"if \`j' == 1 local keys key"' _n ///
					_tab `"else local keys \`keys' \`frame'_key"' _n(2) ///
					_tab `"if "\`frgetvars'" != "" {"' _n(2) ///
					_tab _tab `"local toget"' _n ///
					_tab _tab `"foreach var in \`frgetvars' {"' _n(2) ///
					_tab _tab _tab `"cap confirm variable \`var', exact"' _n ///
					_tab _tab _tab `"if !_rc continue"' _n(2) ///
					_tab _tab _tab `"frame \`frame': cap confirm variable \`var', exact"' _n ///
					_tab _tab _tab `"if !_rc local toget \`toget' \`var'"' _n(2) ///
					_tab _tab "}" _n(2) ///
					_tab _tab `"if "\`toget'" != "" {"' _n(2) ///
					_tab _tab _tab `"frlink m:1 \`keys', frame(\`frame')"' _n ///
					_tab _tab _tab `"frget \`toget', from(\`frame')"' _n ///
					_tab _tab _tab `"drop \`frame'"' _n(2) ///
					_tab _tab "}" _n(2) _tab "}" _n(2) "}" _n(2)

				// Save
				file write `fh' "compress" _n ///
					`"label data "`target_desc' data from `file_short'""' _n ///
					`"save "`macval(savefolder)'/`target_name'.dta", replace"' _n(2) ///
					"cwf survey" _n ///
					`"drop \`reshaped_vars'"'
			}
		}
	}
}

// Survey-level save
file write `fh' _n(2) ///
	"`hbanner'" ///
	_n "* 	Survey-Level" _n ///
	"`hbanner'" _n(2) ///
	"ds" _n ///
	"local present \`r(varlist)'" _n ///
	"local keepvars \`varlist_0' key submissiondate formdef_version `keep'" _n ///
	"local keepvars : list keepvars & present" _n ///
	"keep \`keepvars'" _n ///
	"compress" _n ///
	`"label data "survey-level data from `file_short'""' _n ///
	`"save "`macval(savefolder)'/survey.dta", replace"' _n

file close `fh'

end
