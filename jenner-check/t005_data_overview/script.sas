/* Adapted from code.sas (mmorzywolek/missing-data-imputation), lines 4-18:
   the repo's exploratory-data-analysis preamble -- PROC CONTENTS to
   capture variable types, PROC FREQ NLEVELS to check level counts per
   variable, and PROC CORR of all numeric variables against Price,
   exactly as run at the top of the original script. The original reads
   libname wyn.data (a local Windows path); here the same variable
   shape (price, living_space, rooms, bathrooms, floors, condition) is
   supplied as inline DATALINES, with a couple of missing values as in
   the source data. */

data dane_surowe;
	input price living_space rooms bathrooms floors condition :$20.;
	datalines;
250000 85 3 1 2 modernized
310000 110 4 2 3 refined
. 95 3 1 2 basic
180000 . 2 1 1 basic
275000 100 3 . 2 modernized
330000 120 4 2 3 refined
195000 80 2 1 1 basic
260000 90 3 1 2 modernized
;
run;

/*WYSWIETLENIE PODSTAWOWYCH WLASNOSCI ZBIORU*/
proc contents data=dane_surowe out=gh_types;
run;

/*Sprawdzenie zawartosci zbioru "na szybko"*/
proc freq nlevels data=dane_surowe;
run;

proc corr data=dane_surowe;
	var _numeric_;
	with price;
run;
