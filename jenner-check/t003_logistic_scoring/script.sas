*------------------------------------------------------------------------------;
*------------------------ETAPE 2 : ENTRAINEMENT DU MODELE----------------------;
*------------------------------------------------------------------------------;

/* jenner-check: b.train / b.test originally came from the PROC SURVEYSELECT
   split in bank.sas (see t002_sampling), fed by the same external LIBNAME as
   the rest of the pipeline. Substituted here with a larger (80-row) inline
   bank-marketing-shaped sample, split 70/30 the same way the original script
   does, so the PROC LOGISTIC model below fits and scores exactly as written. */

data b.bankfull;
	length job $20 marital $10 education $12 default $3 housing $3
	       loan $3 contact $10 month $3 poutcome $10 y $3;
	infile datalines dsd truncover;
	input age job $ marital $ education $ default $ balance
	      housing $ loan $ contact $ day month $ duration campaign
	      pdays previous poutcome $ y $;
	datalines;
40,entrepreneur,single,tertiary,no,3889,yes,no,telephone,2,nov,229,1,215,1,failure,no
47,management,divorced,tertiary,no,4666,yes,no,unknown,8,may,580,3,74,5,unknown,yes
55,unemployed,married,tertiary,no,4733,yes,no,unknown,18,jun,587,1,-1,0,unknown,yes
54,admin.,single,unknown,no,3212,no,no,unknown,26,jul,725,4,154,5,success,yes
66,services,single,tertiary,no,2925,yes,no,unknown,16,jan,50,2,-1,0,unknown,no
40,retired,divorced,primary,no,4250,no,yes,unknown,9,mar,723,2,159,5,success,yes
44,unemployed,single,tertiary,no,2411,yes,yes,cellular,2,aug,796,5,127,4,success,yes
51,technician,married,unknown,no,1776,yes,no,telephone,9,jan,377,7,-1,0,unknown,no
31,entrepreneur,married,secondary,yes,4326,yes,no,cellular,1,jul,439,9,-1,0,unknown,no
28,housemaid,divorced,tertiary,no,4081,no,no,cellular,13,jun,503,7,35,2,success,yes
41,self-employed,married,tertiary,yes,739,yes,no,telephone,1,jun,905,4,-1,0,unknown,yes
36,retired,divorced,primary,no,444,no,no,cellular,16,apr,97,3,176,3,success,no
30,student,married,secondary,no,3827,no,yes,telephone,18,may,786,9,47,3,other,yes
42,blue-collar,divorced,primary,no,4523,yes,yes,cellular,24,aug,214,9,-1,0,unknown,no
21,unknown,single,primary,no,4457,no,no,telephone,12,feb,92,4,241,2,other,no
59,self-employed,married,unknown,no,2318,yes,yes,cellular,26,aug,499,3,-1,0,unknown,no
25,housemaid,single,unknown,no,195,yes,yes,unknown,1,jul,614,8,-1,0,unknown,yes
58,services,divorced,primary,no,3991,yes,yes,unknown,26,jun,549,3,-1,0,unknown,yes
33,management,single,secondary,no,1470,no,no,telephone,14,jul,72,6,-1,0,unknown,no
53,admin.,divorced,secondary,no,3788,yes,no,unknown,20,may,804,3,243,5,unknown,yes
40,unemployed,divorced,unknown,no,369,yes,yes,unknown,9,may,800,2,-1,0,unknown,yes
68,technician,single,primary,no,3641,yes,no,cellular,17,nov,836,8,-1,0,unknown,yes
53,unknown,divorced,secondary,no,623,no,yes,cellular,15,feb,84,4,-1,0,unknown,no
39,technician,married,primary,no,624,no,yes,telephone,4,jan,916,8,115,2,success,yes
45,retired,single,secondary,no,255,no,yes,cellular,18,mar,461,1,-1,0,unknown,no
38,student,married,tertiary,no,1372,yes,yes,cellular,9,may,937,3,67,4,other,yes
54,student,divorced,unknown,no,232,no,yes,telephone,6,jan,926,2,9,1,other,yes
34,technician,single,tertiary,no,2278,no,no,telephone,5,may,549,4,-1,0,unknown,yes
36,management,married,secondary,no,4650,no,yes,cellular,15,nov,698,3,10,3,unknown,no
66,student,divorced,secondary,no,1512,no,yes,telephone,27,jan,682,8,-1,0,unknown,yes
52,unknown,divorced,secondary,no,2307,yes,yes,cellular,12,may,867,3,131,4,failure,no
62,admin.,divorced,primary,no,1900,yes,no,unknown,6,apr,466,1,169,5,other,no
39,blue-collar,single,secondary,yes,2626,yes,no,cellular,17,aug,264,9,-1,0,unknown,no
25,entrepreneur,single,tertiary,no,1954,no,yes,unknown,19,nov,883,3,-1,0,unknown,yes
58,admin.,single,unknown,no,4568,yes,yes,telephone,17,jan,761,9,269,5,unknown,yes
57,housemaid,divorced,secondary,no,-158,yes,no,unknown,13,mar,581,1,-1,0,unknown,yes
63,blue-collar,single,primary,yes,74,yes,yes,telephone,24,mar,268,2,-1,0,unknown,no
68,blue-collar,married,unknown,no,2633,yes,no,telephone,10,may,641,4,76,3,other,yes
64,unknown,divorced,secondary,yes,-4,no,no,telephone,4,aug,701,8,265,3,success,yes
69,technician,divorced,secondary,no,203,no,yes,cellular,15,jun,849,9,-1,0,unknown,yes
37,admin.,married,secondary,no,239,yes,no,cellular,5,nov,296,2,-1,0,unknown,no
51,admin.,married,secondary,yes,3527,no,no,cellular,24,jul,436,6,-1,0,unknown,no
41,management,single,primary,no,483,yes,yes,telephone,10,apr,391,2,-1,0,unknown,no
57,technician,single,unknown,no,-105,no,yes,unknown,27,apr,660,3,137,4,other,yes
43,admin.,married,unknown,no,4039,yes,yes,unknown,24,jan,471,10,-1,0,unknown,no
38,services,married,secondary,no,2898,no,no,cellular,9,apr,425,4,-1,0,unknown,no
45,technician,married,secondary,no,3600,no,yes,cellular,11,mar,447,3,-1,0,unknown,no
31,retired,divorced,tertiary,no,2517,no,yes,unknown,24,jan,402,7,-1,0,unknown,no
37,retired,married,unknown,no,2450,yes,yes,unknown,9,aug,403,7,-1,0,unknown,no
39,management,married,tertiary,no,3377,no,yes,unknown,13,nov,885,8,-1,0,unknown,yes
26,blue-collar,married,secondary,no,392,no,yes,telephone,25,may,11,3,20,3,failure,no
53,unemployed,single,tertiary,no,1960,yes,no,cellular,8,may,20,9,-1,0,unknown,no
40,unemployed,married,unknown,no,3981,yes,yes,cellular,23,apr,66,1,216,1,other,no
47,retired,married,unknown,yes,2269,no,no,telephone,13,aug,16,5,-1,0,unknown,no
33,services,married,primary,no,1088,yes,no,unknown,9,apr,121,10,-1,0,unknown,no
34,services,single,tertiary,no,699,no,yes,unknown,1,jul,435,1,-1,0,unknown,no
48,housemaid,single,tertiary,no,856,no,yes,unknown,21,nov,774,8,194,3,other,yes
26,management,married,primary,no,2942,yes,yes,cellular,12,apr,851,7,243,2,other,yes
48,blue-collar,single,primary,no,3387,yes,no,unknown,26,jan,51,7,33,1,other,no
24,self-employed,single,primary,no,4554,yes,no,telephone,23,feb,956,5,34,1,failure,yes
65,services,single,primary,no,3542,yes,no,unknown,1,apr,852,3,-1,0,unknown,yes
40,services,single,tertiary,no,2708,yes,yes,cellular,3,may,503,9,-1,0,unknown,yes
47,technician,married,primary,no,1206,yes,no,cellular,23,mar,187,4,236,5,failure,no
69,unemployed,married,primary,no,4143,no,no,cellular,24,apr,213,8,126,2,failure,no
57,blue-collar,single,tertiary,no,1514,yes,yes,telephone,15,may,114,1,-1,0,unknown,no
48,retired,married,primary,no,-88,yes,yes,unknown,12,nov,896,3,-1,0,unknown,yes
69,unemployed,married,tertiary,no,4578,no,yes,unknown,12,feb,154,1,131,1,failure,no
40,admin.,divorced,primary,no,2057,yes,yes,unknown,26,mar,571,8,52,4,failure,yes
25,unemployed,married,unknown,no,2856,no,no,cellular,2,apr,773,10,-1,0,unknown,yes
21,retired,divorced,secondary,no,2817,yes,yes,cellular,6,jan,126,2,-1,0,unknown,no
49,entrepreneur,married,tertiary,no,667,no,yes,telephone,20,feb,764,9,179,3,failure,yes
24,technician,single,unknown,no,1116,no,yes,unknown,16,feb,64,10,-1,0,unknown,no
65,self-employed,divorced,secondary,no,1319,no,yes,cellular,6,aug,52,7,-1,0,unknown,no
42,technician,married,secondary,no,1077,yes,yes,telephone,27,feb,130,7,-1,0,unknown,no
60,unknown,divorced,unknown,no,1541,no,no,telephone,12,mar,525,8,2,5,success,yes
48,self-employed,single,secondary,no,2779,yes,yes,unknown,12,jan,384,2,-1,0,unknown,no
62,management,married,secondary,no,2070,yes,yes,telephone,13,jul,36,2,-1,0,unknown,no
27,blue-collar,married,unknown,no,852,yes,yes,cellular,20,apr,172,6,-1,0,unknown,no
49,entrepreneur,single,unknown,no,1653,yes,no,cellular,2,aug,196,7,143,3,success,no
70,unknown,married,tertiary,no,2447,no,yes,cellular,18,jan,765,6,189,5,failure,yes
;
run;

PROC SORT DATA=b.bankfull OUT=b.bank_sort; BY y; RUN;

PROC SURVEYSELECT DATA=b.bank_sort
	OUTALL SAMPRATE=70 METHOD=SRS SEED=435 OUT=echantillon;
	STRATA y;
run;

DATA b.train b.test;
	SET echantillon;
	IF selected=1 THEN OUTPUT b.train;
	ELSE OUTPUT b.test;
RUN;

*----------Cr�ation du premier mod�le "sans interaction"-----------------------;

%LET var = age balance campaign contact day default duration
		education  housing job loan marital month pdays poutcome previous;
 ;
PROC LOGISTIC DATA=b.train  OUTMODEL = score1 PLOTS(MAXPOINTS=NONE); /*PLOTS(ONLY)=(effect oddsratio)*/
	CLASS  contact default day month
		education  housing job loan marital  poutcome  / PARAM = glm ;
	MODEL y (event="yes") = &var /SELECTION=backward slentry=0.01 OUTROC=b.roc1 CTABLE;
	ODS output Association = b.performance1;
	OUTPUT OUT =estimated predicted =estprob  predprobs=I l = lower95 u =upper95;
	SCORE OUT =b.score11;
RUN;

DATA b.score1; SET score1; RUN;

title "Matrice de confusion apprentissage Mod�le 1";
PROC FREQ DATA = b.score11;
	TABLE y*F_yes / OUT = Z;
run;
title;

*-----Extraction des fr�quences pour construire le taux de faux positifs, faux n�gatifs etc------;

PROC SQL NOPRINT;
	SELECT COUNT
	INTO :COUNT5-:COUNT8
	FROM Z;
QUIT;

%PUT &COUNT5;

*---------------Test du premier mod�le "sans interaction"----------------------;

PROC LOGISTIC INMODEL = score1;
	SCORE DATA = b.test OUT = test1 ;
RUN;

DATA b.test1; SET test1; RUN;

title "Matrice de confusion test Mod�le 1";
PROC FREQ DATA = b.test1;
	TABLE y*F_1 / OUT = M ;
run;
TITLE;

*-----Extraction des fr�quences pour construire le taux de faux positifs, faux n�gatifs etc------;

PROC SQL NOPRINT;
	SELECT COUNT
	INTO :COUNT1-:COUNT4
	FROM M;
QUIT;

%PUT &COUNT1;
