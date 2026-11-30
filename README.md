_v. 2.5.0_  

`cto2` : cto2
=============

Description
-----------

Command for importing and cleaning SurveyCTO-exported data

### License
Academic Free License v3.0

Author
------

**Michael Rozelle**  
Wageningen University and Research  
michael.rozelle@wur.nl  

Testing
-------

`tests/` holds synthetic XLSform fixtures (no real survey data) and a
regression suite. From the repo root:

    stata-mp -b do tests/make_fixtures.do      // rebuild fixtures
    stata-mp -b do tests/run_tests.do          // run checks; log in tests/out/
    stata-mp -b do tests/run_tests.do . update // accept new generated dofiles

The suite runs cto2 on each fixture, executes the generated import and
reshape dofiles, checks the resulting data and compares the generated code
with `tests/golden/`.
