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
*	f05_types: autotype, several dk codes, pii/meta/calc roles
*-------------------------------------------------------------------------------

cap noi cto2, instname("$T/fixtures/f05_types.xlsx") ///
	dataname("$T/fixtures/f05_types.csv") dofile("$T/out/f05_import.do") ///
	reshapefile("$T/out/f05_reshape.do") savefolder("$T/out/f05") ///
	autotype dk(-777 777) refused(-999) replace
local rc = _rc
_t "f05 cto2 runs" : assert `rc' == 0

if !`rc' {
	cap noi do "$T/out/f05_import.do"
	_t "f05 import dofile runs" : assert _rc == 0
	_t "f05 arithmetic calculate numeric" : confirm numeric variable calc_prod
	_t "f05 concat calculate stays string" : confirm string variable calc_id
	_t "f05 if() calculate with text stays string" : confirm string variable calc_if
	_t "f05 leading zero keeps calculate string" : assert calc_zero[1] == "007"
	_t "f05 round() calculate numeric" : confirm numeric variable calc_round
	_t "f05 mixed repeat calculate string in every instance" : ///
		confirm string variable r_calc_1 r_calc_2
	_t "f05 numeric repeat calculate" : confirm numeric variable r_num_1 r_num_2
	_t "f05 second dk code recoded" : assert a[2] == .d & r_val_1[2] == .d
	_t "f05 first dk code recoded" : assert consent[2] == .d & r_val_1[3] == .d
	_t "f05 autotyped calculate recoded" : assert calc_prod[2] == .d
	_t "f05 gps altitude not recoded" : assert gpsAltitude[1] == -777
	_t "f05 formdef_version untouched" : assert formdef_version[1] == 2611061
	_t "f05 text field keeps leading zero" : assert phone[1] == "076123456"
	_t "f05 decimals kept in double precision" : assert gpsLatitude[1] == 8.48
	_t "f05 column not in instrument numeric" : confirm numeric variable formdef_version
	cap ds, has(char cto2_pii)
	_t "f05 pii tagged" : assert "`r(varlist)'" == "enum"
	_t "f05 meta tagged" : assert "`: char start[cto2_meta]'" == "1" ///
		& "`: char submissiondate[cto2_meta]'" == "1"
	_t "f05 calculate tagged" : assert "`: char calc_prod[cto2_calc]'" == "1"
	cap noi do "$T/out/f05_reshape.do"
	_t "f05 reshape dofile runs" : assert _rc == 0
	cap use "$T/out/f05/r1.dta", clear
	if !_rc {
		_t "f05 r1 N" : assert _N == 4
		_t "f05 r1 types" : confirm string variable r_calc
		_t "f05 r1 numeric calculate" : confirm numeric variable r_num
		_t "f05 r1 chars survive reshape" : assert "`: char r_calc[cto2_calc]'" == "1"
	}
	else _t "f05 r1.dta saved" : error 601
	use "$T/out/f05/survey_metadata.dta", clear
	_t "f05 metadata auto_numeric" : assert auto_numeric == (inlist(name, "calc_prod", "calc_if", "calc_zero", "r_calc", "r_num"))
	_t "f05 metadata pii" : assert pii == (name == "enum")
	_golden f05_import.do `update'
	_golden f05_reshape.do `update'
}

* without autotype, calculates keep the old string typing
cap noi cto2, instname("$T/fixtures/f05_types.xlsx") ///
	dataname("$T/fixtures/f05_types.csv") dofile("$T/out/f05b_import.do") replace
cap noi do "$T/out/f05b_import.do"
_t "f05 calculate string without autotype" : confirm string variable calc_prod

*-------------------------------------------------------------------------------
*	f06_clean: corrections, keepif, duplicates, gpsnames, pii in repeats
*-------------------------------------------------------------------------------

cap noi cto2, instname("$T/fixtures/f06_clean.xlsx") ///
	dataname("\${T}/fixtures/f06_clean.csv") dofile("$T/out/f06_import.do") ///
	reshapefile("$T/out/f06_reshape.do") savefolder("$T/out/f06") ///
	corrections("\${T}/fixtures/f06_corrections.csv") keepif(consent == 1) ///
	duplicates(first) dupby(uid) gpsnames(_lat _lon _alt _acc) dk(-777) replace
local rc = _rc
_t "f06 cto2 runs" : assert `rc' == 0

if !`rc' {
	cap noi do "$T/out/f06_import.do"
	_t "f06 import dofile runs" : assert _rc == 0
	_t "f06 N after corrections, keepif, duplicates" : assert _N == 4
	_t "f06 first duplicate kept" : assert key[1] == "uuid:f1" & key[2] == "uuid:f3"
	cap assert key != "uuid:f2" & key != "uuid:f5"
	_t "f06 later duplicate and DROP row removed" : assert _rc == 0
	_t "f06 missing uid not treated as duplicate" : assert uid[4] == "" & key[4] == "uuid:f6"
	_t "f06 condition correction applied before keepif" : assert consent[2] == 1
	_t "f06 string correction" : assert hhname[3] == "Kadie"
	_t "f06 numeric correction; text value rejected" : assert k_age_1[3] == 6
	_t "f06 extended missing correction" : assert loc_alt[4] == .d
	_t "f06 gpsnames" : confirm numeric variable loc_lat loc_lon loc_alt loc_acc
	_t "f06 pii char" : assert "`: char hhname[cto2_pii]'" == "1"
	cap noi do "$T/out/f06_reshape.do"
	_t "f06 reshape dofile runs" : assert _rc == 0
	cap use "$T/out/f06/kids.dta", clear
	if !_rc {
		_t "f06 kids N (children of dropped submissions gone)" : assert _N == 5
		_t "f06 kids pii char" : assert "`: char k_name[cto2_pii]'" == "1"
	}
	else _t "f06 kids.dta saved" : error 601
	cap use "$T/out/f06/survey.dta", clear
	if !_rc _t "f06 survey gps renamed" : confirm variable loc_lat
	_golden f06_import.do `update'
	_golden f06_reshape.do `update'
}

cap noi cto2, instname("$T/fixtures/f06_clean.xlsx") ///
	dataname("$T/fixtures/f06_clean.csv") dofile("$T/out/f06b_import.do") ///
	keepif(uid != "A4") duplicates(flag) dupby(uid) replace
local rc = _rc
_t "f06b cto2 runs" : assert `rc' == 0
if !`rc' {
	cap noi do "$T/out/f06b_import.do"
	_t "f06b import dofile runs" : assert _rc == 0
	_t "f06b keepif with a string condition" : assert _N == 5
	_t "f06b duplicates flagged in submission order" : ///
		assert cto2_dup == cond(key == "uuid:f1", 1, cond(key == "uuid:f2", 2, 0))
	_t "f06b order of the export kept" : assert key[1] == "uuid:f1" & key[3] == "uuid:f3"
}

*-------------------------------------------------------------------------------

di _n as result "cto2 tests finished: $cto2_fail failure(s)"
log close cto2tests
if $cto2_fail exit 9
