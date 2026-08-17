/* Adapted from code.sas (mmorzywolek/missing-data-imputation), lines 229-234:
   the repo's PROC MIXED estimation step -- regressing Price on
   Rooms/Living_space/Floors/Bathrooms with Condition as a CLASS effect,
   producing SOLUTIONF and CovB via ODS OUTPUT, exactly as in the
   original "#[2] Estymacja" block. The original reads
   outliers_out_final (derived from the repo's own housing data via
   libname wyn.data); here the same variable shape is supplied as
   inline DATALINES, complete (no missing values), since this step runs
   after the repo's own PROC MI imputation step. */

data outliers_out_final;
	input Price Rooms Living_space Floors Bathrooms Condition :$20.;
	datalines;
250000 3 85 2 1 modernized
310000 4 110 3 2 refined
220000 3 95 2 1 basic
180000 2 70 1 1 basic
275000 3 100 2 2 modernized
330000 4 120 3 2 refined
195000 2 80 1 1 basic
260000 3 90 2 1 modernized
240000 3 92 2 1 modernized
205000 3 88 2 1 basic
215000 2 78 1 1 basic
290000 4 105 3 2 refined
;
run;

*#[2] Estymacja;
proc mixed data=outliers_out_final;
 class Condition;
 model Price = rooms Living_space Floors  Bathrooms / solution covb;
   ods output  SOLUTIONF=parms01 CovB=mixcovb LSMEANS=lsm01 DIFFS=lsmdiffs01;
run;

*#[2.1] Sprawdzanie statystyk;
proc means data=outliers_out_final n mean stderr lclm uclm alpha=0.05;
 var Price Rooms Floors Bathrooms Living_space;
run;
