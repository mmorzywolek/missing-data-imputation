/* Adapted from code.sas (mmorzywolek/missing-data-imputation), lines 220-239:
   the repo's core "missing data imputation" step -- PROC MI running MCMC
   multiple imputation on Rooms/Floors/Bathrooms/Living_space, followed by
   PROC MEANS on the imputed output, exactly as in the original "Liczba
   imputacji" block. The original reads outliers_out_final (derived from
   the repo's own housing data via libname wyn.data); here the same
   variable shape is supplied as inline DATALINES with a few induced
   missing values, matching what the repo's PROC MI call is imputing. */

data outliers_out_final;
	input Price Living_space Rooms Bathrooms Floors Condition :$20.;
	datalines;
250000 85 3 1 2 modernized
310000 110 4 2 3 refined
220000 . 3 1 2 basic
180000 70 2 1 1 basic
275000 100 3 . 2 modernized
330000 120 . 2 3 refined
195000 80 2 1 . basic
260000 90 3 1 2 modernized
240000 92 3 1 2 modernized
205000 88 3 1 2 basic
215000 . 2 1 1 basic
290000 105 4 2 . refined
;
run;

*#[1] Imputacja;
/* seed= added for a reproducible bundle snapshot; the original script's
   PROC MI call runs MCMC without a fixed seed */
proc mi data=outliers_out_final out=b02 nimpute=5 seed=12345;
	var Rooms Floors Bathrooms Living_space;
run;

*#[2.1] Sprawdzanie statystyk;
proc means data=b02 n mean stderr lclm uclm alpha=0.05;
	var Price Rooms Floors Bathrooms Living_space;
run;
