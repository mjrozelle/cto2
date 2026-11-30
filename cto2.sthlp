{smcl}
{* *! version 2.5.0 06Nov2026}{...}
{hline}
{cmd:help cto2}
{hline}

{title:Title}

{p2colset 5 17 19 2}{...}
{p2col :{hi:cto2} {hline 2}}Import and clean SurveyCTO data{p_end}
{p2colreset}{...}

{title:Syntax}

{p 8 17 2}
{cmd:cto2}
{cmd:,}
{opt INSTname:(filepath)}
{opt DATAname:(filepath)}
{opt DOfile:(filepath)}
[{it:options}]

{synoptset 27 tabbed}{...}
{synopthdr}
{synoptline}
{syntab :Required}
{synopt :{opt INSTname:(filepath)}}filepath to XLSform instrument (.xlsx){p_end}
{synopt :{opt DATAname:(filepath)}}filepath to wide-format .csv data exported from SurveyCTO{p_end}
{synopt :{opt DOfile:(filepath)}}filepath to import dofile to be created{p_end}

{syntab :Reshaping}
{synopt :{opt RESHAPEfile:(filepath)}}filepath to reshape dofile; requires {opt SAVEfolder()}{p_end}
{synopt :{opt SAVEfolder:(filepath)}}folder for saving reshaped datasets and metadata{p_end}
{synopt :{opt FRGETVARS(namelist)}}variables to copy from parent frames to all reshaped datasets{p_end}
{synopt :{opt KEEP(namelist)}}extra survey-level variables to retain (e.g. SurveyCTO system vars not in instrument){p_end}

{syntab :Variable formatting}
{synopt :{opt IDENTIFIERS(namelist)}}survey unique identifier(s); reserved for future use -- the SurveyCTO {it:key} is currently assumed{p_end}
{synopt :{opt STRING(namelist)}}force named variables to string format{p_end}
{synopt :{opt NUMERIC(namelist)}}force named variables to numeric format{p_end}
{synopt :{opt RENAME}}rename variables using "new_name" column from instrument{p_end}
{synopt :{opt AUTOtype}}type calculate fields from their data{p_end}
{synopt :{opt GPSnames(s1 s2 s3 s4)}}suffixes for latitude, longitude, altitude and accuracy{p_end}

{syntab :Date format}
{synopt :{opt AMERICAN}}dates exported as MM/DD/YYYY{p_end}
{synopt :{opt ISO}}dates exported as YYYY-MM-DD{p_end}
{synopt :}(default: DD/MM/YYYY){p_end}

{syntab :Missing values}
{synopt :{opt DK(numlist)}}code(s) for "don't know" responses; recoded to {cmd:.d}{p_end}
{synopt :{opt OTHER(numlist)}}code(s) for "other (specify)" responses; recoded to {cmd:.o}{p_end}
{synopt :{opt REFUSED(numlist)}}code(s) for "refused to answer" responses; recoded to {cmd:.r}{p_end}

{syntab :Submissions}
{synopt :{opt CORRections(filepath)}}CSV of corrections applied by the import dofile{p_end}
{synopt :{opt KEEPIF(exp)}}keep only submissions for which {it:exp} is true{p_end}
{synopt :{opt DUPlicates(first|last|flag)}}handle duplicate submissions{p_end}
{synopt :{opt DUPBY(namelist)}}variables identifying a respondent for {opt duplicates()}; default {it:key}{p_end}

{syntab :Deidentification}
{synopt :{opt DEIDVARS(namelist)}}variables to drop from the cleaned data (see below){p_end}

{syntab :Output control}
{synopt :{opt REPLACE}}overwrite existing dofiles{p_end}
{synopt :{opt CODEBOOK}}export a CSV codebook to {opt SAVEfolder}; requires {opt SAVEfolder()}{p_end}
{synoptline}

{title:Description}

{pstd}
{cmd:cto2} reads a SurveyCTO XLSform instrument (.xlsx) and wide-format CSV data export, then generates Stata dofiles that import, label, format, and optionally reshape the data. It automates:

{p 8 12 2}- Variable labeling from instrument question text{p_end}
{p 8 12 2}- Value labeling from the choices sheet{p_end}
{p 8 12 2}- Type detection and formatting (string, numeric, date, datetime, GPS, select_one, select_multiple){p_end}
{p 8 12 2}- Select_multiple expansion into binary indicator variables{p_end}
{p 8 12 2}- GPS variable expansion (Accuracy, Latitude, Longitude, Altitude){p_end}
{p 8 12 2}- Nested repeat group reshaping from wide to long{p_end}
{p 8 12 2}- Relevance condition and question text storage as variable characteristics{p_end}
{p 8 12 2}- Special missing value recoding (don't know, refused, other){p_end}
{p 8 12 2}- Optionally: corrections, filtering and de-duplication of submissions before reshaping{p_end}

{pstd}
The generated dofiles are designed to be inspected and edited before running. This gives you full transparency over the cleaning process.

{title:Options}

{dlgtab:Required}

{phang}
{opt INSTname(filepath)} specifies the path to the Excel (.xlsx) survey instrument. The file must contain a "survey" sheet and a "choices" sheet following the XLSform standard.

{phang}
{opt DATAname(filepath)} specifies the path to the .csv data file exported from SurveyCTO in wide format.

{phang}
{opt DOfile(filepath)} specifies the path where the import dofile will be written.

{dlgtab:Reshaping}

{phang}
{opt RESHAPEfile(filepath)} creates a second dofile that reshapes repeat group data from wide to long format. Requires {opt SAVEfolder()}. Each repeat group produces a separate .dta file; a survey-level dataset is also saved.

{phang}
{opt SAVEfolder(filepath)} specifies the directory for saving reshaped datasets ({it:survey.dta}, {it:repeat_group_name.dta}) and metadata files ({it:survey_metadata.dta}, {it:group_metadata.dta}). Created automatically if it does not exist.

{phang}
{opt FRGETVARS(namelist)} lists survey-level variables to copy into all reshaped repeat group datasets via {cmd:frlink}/{cmd:frget}.

{phang}
{opt KEEP(namelist)} lists additional variables to retain in the survey-level dataset during reshape. Use this for SurveyCTO system variables (e.g. {it:caseid}) that do not appear in the instrument.

{dlgtab:Variable formatting}

{phang}
{opt STRING(namelist)} forces named variables to be treated as string, overriding automatic type detection.

{phang}
{opt NUMERIC(namelist)} forces named variables to be treated as numeric, overriding automatic type detection.

{phang}
{opt RENAME} renames variables using values from the "new_name" column in the survey sheet of the instrument. If the column does not exist, a warning is displayed.

{phang}
{opt AUTOtype} lets the data decide the type of calculate fields whose formula can return either a number or text (arithmetic, {it:if()}, {it:coalesce()}, ...). Such a field becomes numeric only if every value parses as a number, none has a leading zero and none is longer than 15 characters; all instances of a repeated field get the same type. Formulas that always return numbers ({it:round()}, {it:sum()}, ...) are numeric and formulas that always return text ({it:concat()}, {it:jr:choice-name()}, ...) are string, with or without this option. Without it, the first group is string, as in earlier versions. {opt STRING()} and {opt NUMERIC()} take precedence.

{phang}
{opt GPSnames(s1 s2 s3 s4)} gives the suffixes appended to each geopoint field's name for latitude, longitude, altitude and accuracy, in that order. The default is {it:Latitude Longitude Altitude Accuracy}. For example, {cmd:gpsnames(_lat _lon _alt _acc)} turns {it:gps-Latitude} into {it:gps_lat}.

{pstd}
The import dofile reads every column as text, so leading zeros in text fields (phone numbers, IDs) and the full precision of decimals are kept; each field is then converted according to its instrument type. Columns that the instrument does not describe become numeric when every value is numeric.

{dlgtab:Date format}

{phang}
{opt AMERICAN} specifies that dates in the data are formatted as MM/DD/YYYY. The default is DD/MM/YYYY.

{phang}
{opt ISO} specifies that dates in the data are formatted as YYYY-MM-DD (ISO 8601). Mutually exclusive with {opt AMERICAN}.

{dlgtab:Missing values}

{phang}
{opt DK(numlist)} specifies the integer code(s) used for "don't know" responses, for example {cmd:dk(-777 777)}. These are recoded to {cmd:.d} (Stata extended missing) in the generated dofile. Default: not recoded.

{phang}
{opt OTHER(numlist)} specifies the code(s) used for "other (specify)" responses. Recoded to {cmd:.o}. Default: not recoded.

{phang}
{opt REFUSED(numlist)} specifies the code(s) used for "refused to answer" responses. Recoded to {cmd:.r}. Default: not recoded.

{pstd}
All codes must be distinct. Recoding applies to the instrument's numeric fields (integer, decimal, numeric calculates and select_one questions), which carry the characteristic {cmd:[cto2_mv]}; select_multiple indicators, GPS components and dates are left alone. Within those fields every occurrence is recoded, so choose codes that cannot be genuine answers.

{dlgtab:Submissions}

{pstd}
These run in the import dofile in the order listed, after typing and labelling and before the reshape, so the repeat-group datasets inherit their result.

{phang}
{opt CORRections(filepath)} applies a CSV of corrections. Required columns are {it:key}, {it:variable} and {it:new_value}; an optional {it:condition} column holds an if-expression used instead of {it:key} (for example {cmd:uid == "A3"}), and any other columns (such as {it:reason}) are ignored. Rows apply in file order. {it:variable} is the final variable name, including the wide suffix of a repeated field (e.g. {it:age_2}); {it:variable} equal to {cmd:DROP} drops the matching submissions. New values for numeric variables may be numbers, {cmd:.} or extended missing values such as {cmd:.d}. Rows that match no submission, name a missing variable or give text for a numeric variable are reported and skipped. The file is read when the import dofile runs, so it may contain identifying information without that information entering the generated code.

{phang}
{opt KEEPIF(exp)} keeps only submissions for which {it:exp} is true, e.g. {cmd:keepif(consent == 1)}. It is applied after missing values are recoded. Do not enclose {it:exp} in quotes.

{phang}
{opt DUPlicates(first|last|flag)} handles submissions that share the values of {opt DUPBY()}, ordered by submission time: {cmd:first} keeps the earliest, {cmd:last} the latest, and {cmd:flag} keeps all and creates {it:cto2_dup} (0 for unique submissions, otherwise the submission's position among its duplicates). Submissions with a missing {opt DUPBY()} value are never treated as duplicates.

{phang}
{opt DUPBY(namelist)} lists the variables identifying a respondent; default {it:key}.

{dlgtab:Deidentification}

{phang}
{opt DEIDVARS(namelist)} lists variables that identify respondents. With {opt RESHAPEfile()}, they are excluded from every dataset the reshape dofile saves; any that are also listed in {opt FRGETVARS()} are removed from it, with a warning. Without it, the import dofile drops them at the end.

{dlgtab:Variable roles}

{pstd}
The import dofile tags variables with characteristics, which survive the reshape, so that they can be selected with {cmd:ds, has(char ...)} rather than by name patterns:

{p 8 12 2}{cmd:[cto2_pii]}: flagged in an optional {it:pii} column of the survey sheet (any value other than blank, 0, no or false){p_end}
{p 8 12 2}{cmd:[cto2_meta]}: SurveyCTO metadata fields (start, end, today, deviceid, audit, ..., plus submissiondate and formdef_version){p_end}
{p 8 12 2}{cmd:[cto2_calc]}: calculate fields{p_end}
{p 8 12 2}{cmd:[cto2_mv]}: fields subject to missing-value recoding{p_end}

{pstd}
For example, {cmd:ds, has(char cto2_pii)} followed by {cmd:drop `r(varlist)'} removes every flagged field. The same flags appear as the columns {it:pii}, {it:role_meta}, {it:role_calc} and {it:auto_numeric} of {it:survey_metadata.dta}.

{dlgtab:Codebook}

{phang}
{opt CODEBOOK} exports a CSV file ({it:codebook.csv}) to {opt SAVEfolder} containing variable names, labels, types, value label names, and group assignments. Requires {opt SAVEfolder()}.

{title:Output files}

{pstd}
{cmd:cto2} generates the following files:

{p 8 12 2}1. {bf:Import dofile} ({opt DOfile}): imports CSV data, applies value labels, variable labels, type formatting, date conversion, characteristics, and missing value recoding.{p_end}

{p 8 12 2}2. {bf:Reshape dofile} ({opt RESHAPEfile}, optional): reshapes repeat group variables from wide to long, saves separate datasets per repeat group, and maintains frame linkages for cross-level variable access.{p_end}

{p 8 12 2}3. {bf:survey_metadata.dta} ({opt SAVEfolder}, optional): variable-level codebook with question text, type, group, value labels, and cleaning commands.{p_end}

{p 8 12 2}4. {bf:group_metadata.dta} ({opt SAVEfolder}, optional): group and repeat group structure with nesting, relevance conditions, and repetition counts.{p_end}

{title:Requirements}

{pstd}
Stata 17 or later. No external package dependencies.

{title:Examples}

{phang}{cmd:. cto2, instname("survey.xlsx") dataname("data.csv") dofile("import.do")}{p_end}

{phang}{cmd:. cto2, instname("survey.xlsx") dataname("data.csv") dofile("import.do") reshapefile("reshape.do") savefolder("clean_data") replace}{p_end}

{phang}{cmd:. cto2, instname("survey.xlsx") dataname("data.csv") dofile("import.do") dk(-999) refused(-777) other(-555) iso}{p_end}

{phang}{cmd:. cto2, instname("survey.xlsx") dataname("data.csv") dofile("import.do") reshapefile("reshape.do") savefolder("clean_data") corrections("corrections.csv") keepif(consent == 1) duplicates(first) dupby(uid) autotype dk(-777 777) replace}{p_end}

{title:Stored results}

{pstd}
{cmd:cto2} stores the following in {cmd:r()}:

{synoptset 20 tabbed}{...}
{p2col 5 20 24 2: Scalars}{p_end}
{synopt:{cmd:r(N_questions)}}number of questions parsed from the survey sheet{p_end}
{synopt:{cmd:r(N_groups)}}number of (non-repeat) groups{p_end}
{synopt:{cmd:r(N_repeats)}}number of repeat groups{p_end}
{synopt:{cmd:r(N_choice_lists)}}number of choice lists parsed{p_end}
{p2colreset}{...}

{title:Author}

{pstd}
Michael Rozelle, Wageningen University and Research, The Netherlands.
Email: {browse "mailto:michael.rozelle@wur.nl":michael.rozelle@wur.nl}
{p_end}
