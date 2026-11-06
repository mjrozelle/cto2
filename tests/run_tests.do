/*
run_tests.do -- regression tests for cto2 on the synthetic fixtures.

Usage (from the repo root, batch mode):
	stata-mp -b do tests/run_tests.do                 test the repo's cto2.ado
	stata-mp -b do tests/run_tests.do <adodir>        test the cto2.ado in <adodir>
	stata-mp -b do tests/run_tests.do . update        also refresh tests/golden/

Each check prints PASS/FAIL and the run ends with a failure count (rc 9 if any
fail). Generated dofiles are compared to tests/golden/, ignoring the header
lines that carry the date, user name and absolute paths.
Run tests/make_fixtures.do first if tests/fixtures/ is empty.
*/

version 17
clear all
args adodir update
if "`adodir'" == "" | "`adodir'" == "." local adodir "`c(pwd)'"

global T "`c(pwd)'/tests"
global cto2_fail 0
adopath ++ "`adodir'"
discard
cap mkdir "$T/out"
cap mkdir "$T/golden"
* named log: generated v2.3.0 dofiles run "cap log close", which kills the
* unnamed batch log
cap log close cto2tests
log using "$T/out/run_tests.log", text replace name(cto2tests)

* _t label : command   -- run command, record PASS/FAIL without stopping
cap program drop _t
program define _t
	gettoken label 0 : 0
	gettoken colon 0 : 0, parse(":")
	cap `0'
	if _rc {
		di as error "FAIL: `label'"
		global cto2_fail = $cto2_fail + 1
	}
	else di as text "PASS: `label'"
end

* _golden name  -- compare $T/out/name to $T/golden/name, skipping header lines
cap program drop _golden
program define _golden
	args name update
	if "`update'" != "" {
		copy "$T/out/`name'" "$T/golden/`name'", replace
		di as text "GOLDEN updated: `name'"
		exit
	}
	cap confirm file "$T/golden/`name'"
	if _rc {
		di as error "FAIL: golden `name' missing (run with update)"
		global cto2_fail = $cto2_fail + 1
		exit
	}
	tempname a b
	file open `a' using "$T/out/`name'", read text
	file open `b' using "$T/golden/`name'", read text
	local diff 0
	local ln 0
	file read `a' la
	file read `b' lb
	while !r(eof) {
		local ++ln
		if !ustrregexm(`"`macval(la)'"', "^(Title|Date Created|Author):") ///
			& `"`macval(la)'"' != `"`macval(lb)'"' {
			di as error `"  `name' line `ln' differs"'
			local diff 1
			continue, break
		}
		file read `a' la
		file read `b' lb
	}
	file close `a'
	file close `b'
	if `diff' {
		di as error "FAIL: golden `name'"
		global cto2_fail = $cto2_fail + 1
	}
	else di as text "PASS: golden `name'"
end

which cto2

*-------------------------------------------------------------------------------
*	f01_basic: flat form, all field types, rename, codebook
*-------------------------------------------------------------------------------

* A user file handle named like cto2's old internal handle must survive
cap file close myfile
file open myfile using "$T/out/handle.txt", write text replace

cap noi cto2, instname("$T/fixtures/f01_basic.xlsx") ///
	dataname("\${T}/fixtures/f01_basic.csv") dofile("$T/out/f01_import.do") ///
	savefolder("$T/out/f01") rename codebook dk(-777) other(-555) replace
local rc = _rc
_t "f01 cto2 runs" : assert `rc' == 0
_t "f01 user file handle survives" : file write myfile "ok" _n
cap file close myfile

if !`rc' {
	_t "f01 N_questions excludes group boundaries" : assert r(N_questions) == 12
	cap noi do "$T/out/f01_import.do"
	_t "f01 import dofile runs" : assert _rc == 0

	_t "f01 datetimes stored as double" : confirm double variable start end submissiondate
	_t "f01 start exact to the second" : ///
		assert start[1] == clock("06/11/2026 08:00:01", "DMYhms")
	_t "f01 submissiondate exact" : ///
		assert submissiondate[3] == clock("07/11/2026 12:15:45", "DMYhms")
	_t "f01 date parsed" : assert plant_date[1] == td(01may2026)
	_t "f01 rename applied" : confirm variable resp_age
	_t "f01 dk recoded" : assert consent[2] == .d
	_t "f01 value label attached" : assert "`: value label consent'" == "yesno"
	_t "f01 select_multiple dummy numeric" : confirm numeric variable crops_1
	_t "f01 gps expanded" : confirm numeric variable gpsLatitude gpsAccuracy
	_t "f01 numeric calculate" : confirm numeric variable calc_num
	_t "f01 string calculate" : confirm string variable calc_str
	_t "f01 group relevance parenthesised" : ///
		assert `"`: char area[logic]'"' == "(#{consent}=1 or #{age}>17) and (#{age}<90)"
	_t "f01 nested relevance chain" : assert `"`: char crops[logic]'"' == ///
		"(#{consent}=1 or #{age}>17) and (#{age}<90) and (#{consent}=1)"
	cap ds __*
	_t "f01 no leftover __ variables" : assert _rc != 0

	_t "f01 codebook exported" : confirm file "$T/out/f01/codebook.csv"
	use "$T/out/f01/survey_metadata.dta", clear
	_t "f01 metadata contract" : confirm variable varlabel repeat_group ///
		within_order question_type var_uid long_relevant relevant vallabel preloaded
	_golden f01_import.do `update'
}

*-------------------------------------------------------------------------------
*	f02_repeats: simple, nested/ragged, nested-first repeat, missing fields
*-------------------------------------------------------------------------------

cap noi cto2, instname("$T/fixtures/f02_repeats.xlsx") ///
	dataname("\${T}/fixtures/f02_repeats.csv") dofile("$T/out/f02_import.do") ///
	reshapefile("$T/out/f02_reshape.do") savefolder("\${T}/out/f02") ///
	frgetvars(hhname) other(-555) replace
local rc = _rc
_t "f02 cto2 runs" : assert `rc' == 0

if !`rc' {
	_t "f02 four repeat groups" : assert r(N_repeats) == 4
	use "$T/out/f02/group_metadata.dta", clear
	_t "f02 metadata contract" : confirm variable index keys row_n repetitions
	_t "f02 members repetitions" : assert repetitions == 3 if name == "members"
	_t "f02 plots repetitions (first field is a nested repeat)" : ///
		assert repetitions == 2 if name == "plots"
	_t "f02 plot_crops repetitions" : assert repetitions == 2 if name == "plot_crops"
	_t "f02 nested keys format" : ///
		assert keys == "key plots_key plot_crops_key" if name == "plot_crops"
	_t "f02 harvests repetitions (third level)" : assert repetitions == 2 if name == "harvests"

	cap noi do "$T/out/f02_import.do"
	_t "f02 import dofile runs" : assert _rc == 0
	cap noi do "$T/out/f02_reshape.do"
	_t "f02 reshape dofile runs" : assert _rc == 0

	cap use "$T/out/f02/members.dta", clear
	if !_rc {
		_t "f02 members N" : assert _N == 4
		_t "f02 members id" : isid key members_key
		_t "f02 members label kept" : assert "`: variable label m_age'" == "Member age"
		_t "f02 members frget" : confirm string variable hhname
		_t "f02 members dummy" : confirm numeric variable m_crops_1
	}
	else _t "f02 members.dta saved" : error 601

	cap use "$T/out/f02/plots.dta", clear
	if !_rc {
		_t "f02 plots N" : assert _N == 3
		_t "f02 plots id" : isid key plots_key
		_t "f02 plots plot_size" : confirm numeric variable plot_size
	}
	else _t "f02 plots.dta saved" : error 601

	cap use "$T/out/f02/plot_crops.dta", clear
	if !_rc {
		_t "f02 plot_crops N" : assert _N == 4
		_t "f02 plot_crops id" : isid key plots_key plot_crops_key
		_t "f02 plot_crops value label after reshape" : ///
			assert "`: value label pc_crop'" == "crops"
		_t "f02 plot_crops frget" : confirm string variable hhname
	}
	else _t "f02 plot_crops.dta saved" : error 601

	cap use "$T/out/f02/harvests.dta", clear
	if !_rc {
		_t "f02 harvests N" : assert _N == 5
		_t "f02 harvests id" : isid key plots_key plot_crops_key harvests_key
		_t "f02 harvests value" : assert h_kg == 12 if plots_key == 1 & plot_crops_key == 1 & harvests_key == 2 & key == "uuid:b1"
		_t "f02 harvests frget" : confirm string variable hhname
	}
	else _t "f02 harvests.dta saved" : error 601

	cap use "$T/out/f02/survey.dta", clear
	if !_rc {
		_t "f02 survey vars" : confirm variable hhname n_members key
		cap confirm variable m_age_1
		_t "f02 survey has no wide repeat vars" : assert _rc != 0
	}
	else _t "f02 survey.dta saved" : error 601

	_golden f02_import.do `update'
	_golden f02_reshape.do `update'
}

*-------------------------------------------------------------------------------
*	f03_edge: no selects, empty relevant, special characters, refused(1), deid
*-------------------------------------------------------------------------------

cap noi cto2, instname("$T/fixtures/f03_edge.xlsx") ///
	dataname("\${T}/fixtures/f03_edge.csv") dofile("$T/out/f03_import.do") ///
	dk(-777) refused(1) deidvars(q_a) replace
local rc = _rc
_t "f03 cto2 runs without select fields" : assert `rc' == 0

if !`rc' {
	_t "f03 N_questions" : assert r(N_questions) == 6
	cap noi do "$T/out/f03_import.do"
	_t "f03 import dofile runs" : assert _rc == 0
	_t "f03 code after /* in question text still runs" : ///
		assert "`: variable label q_f'" == "Count of items"
	_t "f03 question text kept in char" : ///
		assert strpos(`"`: char q_b[qtext]'"', "Price per kg") == 1
	_t "f03 empty relevant gives empty logic" : assert `"`: char q_c[logic]'"' == ""
	_t "f03 dk recoded" : assert q_b[1] == .d
	_t "f03 refused code of 1 recoded" : assert q_f[1] == .r
	_t "f03 other values untouched" : assert q_d[2] == -999
	_t "f03 date parsed" : assert q_e[1] == td(06nov2026)
	cap confirm variable q_a
	_t "f03 deidvars dropped without reshape" : assert _rc != 0
	_golden f03_import.do `update'
}

*-------------------------------------------------------------------------------
*	f04_flat_repeat: one repeat group, no nesting
*-------------------------------------------------------------------------------

cap noi cto2, instname("$T/fixtures/f04_flat_repeat.xlsx") ///
	dataname("\${T}/fixtures/f04_flat_repeat.csv") dofile("$T/out/f04_import.do") ///
	reshapefile("$T/out/f04_reshape.do") savefolder("$T/out/f04") ///
	frgetvars(village) deidvars(village) replace
local rc = _rc
_t "f04 cto2 runs" : assert `rc' == 0

if !`rc' {
	cap noi do "$T/out/f04_import.do"
	_t "f04 import dofile runs" : assert _rc == 0
	cap noi do "$T/out/f04_reshape.do"
	_t "f04 reshape dofile runs" : assert _rc == 0
	cap use "$T/out/f04/visits.dta", clear
	if !_rc {
		_t "f04 visits N" : assert _N == 3
		_t "f04 visits id" : isid key visits_key
		_t "f04 visits value label" : assert "`: value label v_done'" == "yesno"
		cap confirm variable village
		_t "f04 deidvars not copied into repeat data by frget" : assert _rc != 0
	}
	else _t "f04 visits.dta saved" : error 601
	cap use "$T/out/f04/survey.dta", clear
	if !_rc {
		cap confirm variable village
		_t "f04 deidvars dropped from survey level" : assert _rc != 0
	}
	_golden f04_import.do `update'
	_golden f04_reshape.do `update'
}

*-------------------------------------------------------------------------------

di _n as result "cto2 tests finished: $cto2_fail failure(s)"
log close cto2tests
if $cto2_fail exit 9
