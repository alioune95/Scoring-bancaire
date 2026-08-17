*----------------------------------------------------------------------------------;
*----------------------------ANALYSE DISCRIMINANTE---------------------------------;
*----------------------------------------------------------------------------------;

/* jenner-check: b.train_dummy originally came from a one-hot/dummy-encoded
   export of the bank-marketing data via the same external LIBNAME as the
   rest of bank.sas (produced upstream in R/dummy-coding not included in this
   repo). Substituted here with a small inline sample using the SAME
   dummy-column naming convention the script's own %LET all list uses
   (contact_cellular, education_tertiary, housing_yes, job_management, ...)
   so the variable-name-extraction macro pattern and PROC STEPDISC below run
   against real dummy-coded data shaped the way the author's script expects. */

data b.train_dummy;
	length y $3;
	infile datalines dsd truncover;
	input age balance campaign contact_cellular contact_telephone
	      education_secondary education_tertiary housing_no housing_yes
	      job_management job_technician duration previous y $;
	datalines;
48,2092,8,1,0,0,0,0,1,0,0,467,0,yes
54,2640,1,1,0,1,0,1,0,0,0,70,0,no
35,2256,1,1,0,1,0,0,1,0,0,665,0,yes
62,148,8,1,0,1,0,1,0,1,0,332,0,no
21,87,2,1,0,0,1,0,1,0,0,877,0,yes
23,1725,7,1,0,1,0,1,0,0,1,354,0,no
20,1479,2,0,0,0,0,1,0,1,0,826,1,yes
55,571,8,0,0,1,0,0,1,0,1,440,0,no
57,1045,1,0,0,1,0,1,0,0,0,228,1,no
69,2299,6,1,0,1,0,1,0,0,0,223,2,no
20,2262,6,1,0,1,0,1,0,1,0,862,2,yes
44,548,3,1,0,0,0,1,0,0,0,713,1,yes
58,121,7,0,0,0,0,0,1,0,1,273,1,no
58,1811,5,0,0,0,0,0,1,0,1,227,0,no
24,902,7,1,0,0,0,1,0,0,1,387,2,no
28,177,6,0,1,1,0,1,0,0,0,496,0,yes
22,-113,2,1,0,0,1,0,1,0,0,87,1,no
67,-18,3,1,0,1,0,1,0,1,0,89,1,no
21,1847,1,1,0,1,0,1,0,0,0,102,0,no
46,2782,6,1,0,1,0,0,1,1,0,868,2,no
68,1907,1,1,0,0,1,1,0,0,0,519,2,yes
51,847,1,1,0,1,0,1,0,0,0,781,0,yes
48,1841,4,1,0,1,0,0,1,0,1,833,0,yes
44,699,6,0,0,0,1,0,1,0,0,293,0,no
50,927,4,1,0,1,0,0,1,1,0,743,2,yes
24,-72,5,0,1,1,0,0,1,0,0,424,1,yes
69,891,4,0,0,0,1,1,0,1,0,89,0,no
50,848,3,0,1,0,0,1,0,1,0,807,0,yes
53,1849,3,1,0,0,0,0,1,1,0,143,1,no
60,-173,7,1,0,1,0,0,1,0,0,749,0,yes
44,159,5,1,0,1,0,1,0,1,0,526,0,no
41,2054,7,1,0,1,0,1,0,0,0,449,0,yes
41,2612,3,1,0,0,1,0,1,0,0,459,2,yes
66,2100,3,1,0,1,0,0,1,0,1,881,0,yes
53,918,8,0,1,0,0,0,1,0,0,538,1,yes
56,299,8,0,0,0,1,0,1,1,0,285,0,no
28,1191,7,1,0,1,0,1,0,0,1,642,0,yes
28,2675,1,0,0,0,0,1,0,1,0,339,0,no
51,229,8,0,1,0,1,1,0,1,0,658,1,yes
59,454,4,0,0,0,0,0,1,0,1,627,0,yes
32,693,4,0,0,0,0,1,0,1,0,407,0,yes
46,2025,3,0,1,0,0,1,0,1,0,850,0,yes
52,2399,6,0,0,1,0,1,0,0,0,790,2,yes
56,1771,3,0,0,0,0,1,0,0,1,699,0,yes
28,2589,8,0,0,1,0,0,1,1,0,446,2,yes
33,2261,6,0,0,0,0,0,1,1,0,378,0,no
32,2277,3,0,0,1,0,1,0,1,0,593,2,yes
57,1196,5,1,0,0,0,0,1,0,1,561,0,yes
68,543,7,0,0,0,1,0,1,1,0,113,0,no
60,2355,1,0,1,1,0,0,1,0,1,593,0,yes
;
run;

*---------------------MACRO PROGRAMME POUR EXTRAIRE LE NOM DES VARIABLES----------------------;

PROC CONTENTS DATA = b.train_dummy OUT=OUT;
RUN;

PROC SQL;
	SELECT NAME INTO: NAME SEPARATED BY " " FROM OUT;
	SELECT COUNT(*) INTO: loop  FROM OUT;
QUIT;

%PUT &name;

%LET all = age balance campaign contact_cellular contact_telephone
	education_secondary education_tertiary housing_no housing_yes
	job_management job_technician duration previous;

*---------------------Proc�dure de selection automatique des variables------------------------;

proc stepdisc data = b.train_dummy method = backward slentry = 0.01;
class y;
var &all;
run;
