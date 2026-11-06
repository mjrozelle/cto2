/*
make_fixtures.do -- build the synthetic XLSform instruments and wide CSV
exports used by run_tests.do. No real survey data is involved.

	f01_basic    flat form: every field type, nested groups with "or" relevance,
	             rename via new_name
	f02_repeats  repeat groups: simple, nested + ragged, three levels deep,
	             a repeat whose first field is a nested begin_repeat,
	             instrument fields absent from the export
	f03_edge     no select fields, empty relevant column, special characters
	             in question text, dk/refused codes, refused code of 1
	f04_flat_repeat  a single repeat group with no nesting
	f05_types    calculate typing (autotype), several dk codes, pii column,
	             metadata/calculate roles
	f06_clean    corrections CSV, keepif(), duplicates(), gpsnames() with a
	             repeat group

Usage: do tests/make_fixtures.do   (from the repo root)
*/

version 17
clear all

local fx "tests/fixtures"
cap mkdir "`fx'"

* Relevance/calculation text is written with # and converted to $ afterwards,
* because ${...} in a dofile would be expanded as a global macro.
cap program drop _fx_dollar
program define _fx_dollar
	foreach v of varlist _all {
		cap confirm string variable `v'
		if !_rc replace `v' = subinstr(`v', "#", char(36), .)
	}
end

* Choices shared by all fixtures, built once and exported into each instrument
clear
input str20 list_name str10 name str40 label
	"yesno"  "1"    "Yes"
	"yesno"  "0"    "No"
	"yesno"  "-777" "Don't know"
	"crops"  "1"    "Maize"
	"crops"  "2"    "Rice"
	"crops"  "-555" "Other"
end
foreach v of varlist _all {
	label variable `v' "`v'"
}
tempfile choices
save `choices'

cap program drop _fx_choices
program define _fx_choices
	args file choices
	preserve
	use "`choices'", clear
	export excel using "`file'", sheet("choices", replace) firstrow(varlabels)
	restore
end

*-------------------------------------------------------------------------------
*	f01_basic
*-------------------------------------------------------------------------------

clear
input str30 type str20 name str60 label str60 relevant str40 calculation str20 new_name
	"start"                  "start"      "Survey start"     ""                          ""                           ""
	"end"                    "end"        "Survey end"       ""                          ""                           ""
	"today"                  "today"      "Today"            ""                          ""                           ""
	"text"                   "enum"       "Enumerator name"  ""                          ""                           ""
	"integer"                "age"        "Respondent age"   ""                          ""                           "resp_age"
	"select_one yesno"       "consent"    "Consent given"    ""                          ""                           ""
	"begin group"            "g_farm"     "Farm section"     "#{consent}=1 or #{age}>17" ""                           ""
	"begin group"            "g_crops"    "Crop subsection"  "#{age}<90"                 ""                           ""
	"select_multiple crops"  "crops"      "Crops grown"      "#{consent}=1"              ""                           ""
	"decimal"                "area"       "Area in hectares" ""                          ""                           ""
	"end group"              ""           ""                 ""                          ""                           ""
	"date"                   "plant_date" "Planting date"    ""                          ""                           ""
	"end group"              ""           ""                 ""                          ""                           ""
	"geopoint"               "gps"        "Farm location"    ""                          ""                           ""
	"note"                   "n_thanks"   "Thank you"        ""                          ""                           ""
	"calculate"              "calc_num"   ""                 ""                          "round(#{area}*2, 1)"        ""
	"calculate"              "calc_str"   ""                 ""                          "concat(#{enum}, 'x')"       ""
end
_fx_dollar
foreach v of varlist _all {
	label variable `v' "`v'"
}
export excel using "`fx'/f01_basic.xlsx", sheet("survey", replace) firstrow(varlabels)
_fx_choices "`fx'/f01_basic.xlsx" `choices'

* Three submissions; datetimes carry seconds so precision loss would show.
tempname fh
file open `fh' using "`fx'/f01_basic.csv", write text replace
file write `fh' "SubmissionDate,start,end,today,enum,age,consent,crops,crops_1,crops_2,crops__555,area,plant_date,gps-Latitude,gps-Longitude,gps-Altitude,gps-Accuracy,calc_num,calc_str,formdef_version,KEY" _n
file write `fh' "06/11/2026 10:32:15,06/11/2026 08:00:01,06/11/2026 08:45:59,06/11/2026,Aminata,34,1,1 2,1,1,0,1.5,01/05/2026,8.48,-13.23,50,4.5,3,Aminatax,2611061,uuid:a1" _n
file write `fh' "06/11/2026 11:00:00,06/11/2026 09:00:00,06/11/2026 09:30:30,06/11/2026,Mohamed,52,-777,,,,,,,8.49,-13.24,51,3.2,,Mohamedx,2611061,uuid:a2" _n
file write `fh' "07/11/2026 12:15:45,07/11/2026 10:10:10,07/11/2026 10:59:59,07/11/2026,Fatmata,17,0,-555,0,0,1,0.25,15/04/2026,8.50,-13.25,49,5.0,1,Fatmatax,2611061,uuid:a3" _n
file close `fh'

*-------------------------------------------------------------------------------
*	f02_repeats  (label column uses the "label::English (en)" header)
*-------------------------------------------------------------------------------

clear
input str30 type str20 name str60 label str60 relevant str30 repeat_count
	"text"                  "hhname"        "Household head"      ""              ""
	"integer"               "n_members"     "Number of members"   ""              ""
	"integer"               "missing_top"   "Not in export"       ""              ""
	"begin repeat"          "members"       "Household members"   ""              "#{n_members}"
	"text"                  "m_name"        "Member name"         ""              ""
	"integer"               "m_age"         "Member age"          ""              ""
	"select_multiple crops" "m_crops"       "Member crops"        "#{m_age}>10"   ""
	"text"                  "m_missing"     "Not in export"       ""              ""
	"end repeat"            ""              ""                    ""              ""
	"begin repeat"          "plots"         "Plots"               "#{n_members}>0" ""
	"begin repeat"          "plot_crops"    "Crops on plot"       ""              ""
	"select_one crops"      "pc_crop"       "Crop on plot"        ""              ""
	"decimal"               "pc_yield"      "Crop yield"          ""              ""
	"begin repeat"          "harvests"      "Harvests"            ""              ""
	"decimal"               "h_kg"          "Harvest kg"          ""              ""
	"end repeat"            ""              ""                    ""              ""
	"end repeat"            ""              ""                    ""              ""
	"decimal"               "plot_size"     "Plot size"           ""              ""
	"end repeat"            ""              ""                    ""              ""
end
_fx_dollar
foreach v of varlist _all {
	label variable `v' "`v'"
}
label variable label "label::English (en)"
export excel using "`fx'/f02_repeats.xlsx", sheet("survey", replace) firstrow(varlabels)
_fx_choices "`fx'/f02_repeats.xlsx" `choices'

* members: up to 3; plots: 2, plot 1 has 2 crops, plot 2 has 1 (ragged);
* harvests (third level): plot 1 crop 1 has 2, the others 1
file open `fh' using "`fx'/f02_repeats.csv", write text replace
file write `fh' "SubmissionDate,hhname,n_members"
forvalues r = 1/3 {
	file write `fh' ",m_name_`r',m_age_`r',m_crops_`r',m_crops_1_`r',m_crops_2_`r',m_crops__555_`r'"
}
file write `fh' ",pc_crop_1_1,pc_yield_1_1,pc_crop_1_2,pc_yield_1_2,pc_crop_2_1,pc_yield_2_1"
file write `fh' ",h_kg_1_1_1,h_kg_1_1_2,h_kg_1_2_1,h_kg_2_1_1"
file write `fh' ",plot_size_1,plot_size_2,formdef_version,KEY" _n
file write `fh' "06/11/2026 10:00:00,Sorie,3,Sorie,40,1,1,0,0,Isatu,35,1 2,1,1,0,Kadie,8,,,,,1,2.5,2,1.0,1,0.5,10,12,5,7,1.25,0.75,2611061,uuid:b1" _n
file write `fh' "06/11/2026 11:00:00,Hawa,1,Hawa,61,-555,0,0,1,,,,,,,,,,,,,2,3.0,,,,,9,,,,2.0,,2611061,uuid:b2" _n
file close `fh'

*-------------------------------------------------------------------------------
*	f03_edge  (no select fields; relevant column exists but is empty)
*-------------------------------------------------------------------------------

clear
input str30 type str20 name str60 label
	"text"     "q_a"  "Farmer_s name"
	"integer"  "q_b"  "Price per kg /* approx"
	"text"     "q_c"  "Website http://x.org // or none"
	"integer"  "q_d"  "Cost in #Le"
	"date"     "q_e"  "Visit date"
	"integer"  "q_f"  "Count of items"
end
* all-missing numeric, so Excel gets a header over truly blank cells
gen byte relevant = .
* backtick in q_a, dollar in q_d
replace label = subinstr(label, "_", char(96), 1) in 1
replace label = subinstr(label, "#", char(36), 1) in 4
foreach v of varlist _all {
	label variable `v' "`v'"
}
export excel using "`fx'/f03_edge.xlsx", sheet("survey", replace) firstrow(varlabels)
_fx_choices "`fx'/f03_edge.xlsx" `choices'

file open `fh' using "`fx'/f03_edge.csv", write text replace
file write `fh' "SubmissionDate,q_a,q_b,q_c,q_d,q_e,q_f,formdef_version,KEY" _n
file write `fh' "06/11/2026 10:00:00,Musa,-777,none,500,06/11/2026,1,2611061,uuid:c1" _n
file write `fh' "06/11/2026 11:00:00,Adama,20,x.org,-999,07/11/2026,4,2611061,uuid:c2" _n
file close `fh'

*-------------------------------------------------------------------------------
*	f04_flat_repeat
*-------------------------------------------------------------------------------

clear
input str30 type str20 name str60 label
	"text"             "village"  "Village name"
	"begin repeat"     "visits"   "Visits"
	"select_one yesno" "v_done"   "Visit completed"
	"integer"          "v_people" "People present"
	"end repeat"       ""         ""
end
foreach v of varlist _all {
	label variable `v' "`v'"
}
export excel using "`fx'/f04_flat_repeat.xlsx", sheet("survey", replace) firstrow(varlabels)
_fx_choices "`fx'/f04_flat_repeat.xlsx" `choices'

file open `fh' using "`fx'/f04_flat_repeat.csv", write text replace
file write `fh' "SubmissionDate,village,v_done_1,v_people_1,v_done_2,v_people_2,formdef_version,KEY" _n
file write `fh' "06/11/2026 10:00:00,Bo,1,12,0,3,2611061,uuid:d1" _n
file write `fh' "06/11/2026 11:00:00,Kenema,1,8,,,2611061,uuid:d2" _n
file close `fh'

*-------------------------------------------------------------------------------
*	f05_types
*-------------------------------------------------------------------------------

clear
input str30 type str20 name str40 label str40 calculation str5 pii
	"start"            "start"      "Survey start"   ""                              ""
	"text"             "enum"       "Enumerator"     ""                              "yes"
	"text"             "phone"      "Phone number"   ""                              ""
	"integer"          "a"          "A"              ""                              ""
	"integer"          "b"          "B"              ""                              ""
	"select_one yesno" "consent"    "Consent"        ""                              ""
	"calculate"        "calc_prod"  ""               "#{a} * #{b}"                   ""
	"calculate"        "calc_id"    ""               "concat(#{a}, #{b})"            ""
	"calculate"        "calc_if"    ""               "if(#{a} > 1, 'big', 'small')"  ""
	"calculate"        "calc_zero"  ""               "#{a} + 0"                      ""
	"calculate"        "calc_round" ""               "round(#{a}, 0)"                ""
	"geopoint"         "gps"        "Location"       ""                              ""
	"begin repeat"     "r1"         "Rows"           ""                              ""
	"calculate"        "r_calc"     ""               "#{a} * 2"                      ""
	"calculate"        "r_num"      ""               "#{a} * 3"                      ""
	"integer"          "r_val"      "Row value"      ""                              ""
	"end repeat"       ""           ""               ""                              ""
end
_fx_dollar
foreach v of varlist _all {
	label variable `v' "`v'"
}
export excel using "`fx'/f05_types.xlsx", sheet("survey", replace) firstrow(varlabels)
_fx_choices "`fx'/f05_types.xlsx" `choices'

* calc_zero has a leading zero in row 1, r_calc_2 holds text: both stay string.
* 777 is a second dk code; GPS altitude -777 must not be recoded.
file open `fh' using "`fx'/f05_types.csv", write text replace
file write `fh' "SubmissionDate,start,enum,phone,a,b,consent,calc_prod,calc_id,calc_if,calc_zero,calc_round,gps-Latitude,gps-Longitude,gps-Altitude,gps-Accuracy,r_calc_1,r_num_1,r_val_1,r_calc_2,r_num_2,r_val_2,formdef_version,KEY" _n
file write `fh' "06/11/2026 10:00:00,06/11/2026 09:00:00,Aminata,076123456,2,3,1,6,23,big,007,2,8.48,-13.23,-777,4.5,4,6,1,x,6,2,2611061,uuid:e1" _n
file write `fh' "06/11/2026 11:00:00,06/11/2026 10:00:00,Musa,088000111,777,1,-777,777,7771,big,777,777,8.40,-13.20,50,3.0,1554,2331,777,,,,2611061,uuid:e2" _n
file write `fh' "06/11/2026 12:00:00,06/11/2026 11:00:00,Fatmata,,1,1,0,1,11,small,1,1,8.41,-13.21,51,3.5,2,3,-777,,,,2611061,uuid:e3" _n
file close `fh'

*-------------------------------------------------------------------------------
*	f06_clean
*-------------------------------------------------------------------------------

clear
input str30 type str20 name str40 label str5 pii
	"text"             "uid"     "Respondent ID"  ""
	"text"             "hhname"  "Household head" "1"
	"select_one yesno" "consent" "Consent"        ""
	"geopoint"         "loc"     "Location"       ""
	"begin repeat"     "kids"    "Children"       ""
	"text"             "k_name"  "Child name"     "1"
	"integer"          "k_age"   "Child age"      ""
	"end repeat"       ""        ""               ""
end
foreach v of varlist _all {
	label variable `v' "`v'"
}
export excel using "`fx'/f06_clean.xlsx", sheet("survey", replace) firstrow(varlabels)
_fx_choices "`fx'/f06_clean.xlsx" `choices'

* f1/f2: same uid A1 (f2 later); f3: no consent (corrected to 1 by condition);
* f4: corrected; f5: dropped by corrections; f6: missing uid
file open `fh' using "`fx'/f06_clean.csv", write text replace
file write `fh' "SubmissionDate,uid,hhname,consent,loc-Latitude,loc-Longitude,loc-Altitude,loc-Accuracy,k_name_1,k_age_1,k_name_2,k_age_2,formdef_version,KEY" _n
file write `fh' "06/11/2026 10:00:00,A1,Sorie,1,8.1,-13.1,10,3,Ali,5,Ama,7,2611061,uuid:f1" _n
file write `fh' "06/11/2026 11:00:00,A1,Sorie,1,8.1,-13.1,10,3,Ali,5,,,2611061,uuid:f2" _n
file write `fh' "06/11/2026 09:00:00,A2,Hawa,0,8.2,-13.2,11,4,Ola,3,,,2611061,uuid:f3" _n
file write `fh' "06/11/2026 12:00:00,A3,Kadi,1,8.3,-13.3,12,5,Isa,5,,,2611061,uuid:f4" _n
file write `fh' "06/11/2026 13:00:00,A4,Test,1,8.4,-13.4,13,6,Tom,1,,,2611061,uuid:f5" _n
file write `fh' "06/11/2026 14:00:00,,Musu,1,8.5,-13.5,14,7,Eli,2,,,2611061,uuid:f6" _n
file close `fh'

file open `fh' using "`fx'/f06_corrections.csv", write text replace
file write `fh' "key,variable,new_value,condition,reason" _n
file write `fh' "uuid:f4,k_age_1,6,,typo" _n
file write `fh' "uuid:f4,hhname,Kadie,,spelling" _n
file write `fh' "uuid:f9,k_age_1,3,,unmatched key" _n
file write `fh' "uuid:f4,nosuchvar,1,,missing variable" _n
file write `fh' "uuid:f4,k_age_1,abc,,text for a numeric variable" _n
file write `fh' "uuid:f5,DROP,,,test submission" _n
file write `fh' `",consent,1,"uid == ""A2""",condition row"' _n
file write `fh' "uuid:f6,loc_alt,.d,,extended missing" _n
file close `fh'

di as result "Fixtures written to `fx'/"
