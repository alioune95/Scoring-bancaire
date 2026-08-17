*-------------------------------------------------------------------------;
*---------------------CREATION D'UNE LIBRAIRIE----------------------------;
*-------------------------------------------------------------------------;

/* jenner-check: original used an external LIBNAME pointing at a local
   Windows path (bank\data-society-bank-marketing-data) and imported the
   bank-marketing CSV via PROC IMPORT. We substitute a small inline sample
   with the same column layout (age .. y) so the missing-value check below
   runs unmodified against real bank-marketing-shaped data. */

data b.test_dummy;
	length job $20 marital $10 education $12 default $3 housing $3
	       loan $3 contact $10 month $3 poutcome $10 y $3;
	infile datalines dsd truncover;
	input age job $ marital $ education $ default $ balance
	      housing $ loan $ contact $ day month $ duration campaign
	      pdays previous poutcome $ y $;
	datalines;
58,management,married,tertiary,no,2143,yes,no,unknown,5,may,261,1,-1,0,unknown,no
44,technician,single,secondary,no,29,yes,no,unknown,5,may,151,1,-1,0,unknown,no
33,entrepreneur,married,secondary,no,2,yes,yes,unknown,5,may,76,1,-1,0,unknown,no
47,blue-collar,married,unknown,no,1506,yes,no,unknown,5,may,92,1,-1,0,unknown,no
33,unknown,single,unknown,no,1,no,no,unknown,5,may,198,1,-1,0,unknown,no
35,management,married,tertiary,no,231,yes,no,unknown,5,may,139,1,-1,0,unknown,no
28,management,single,tertiary,no,447,yes,yes,unknown,5,may,217,1,-1,0,unknown,no
42,entrepreneur,divorced,tertiary,yes,2,yes,no,unknown,5,may,380,1,-1,0,unknown,no
58,retired,married,primary,no,121,yes,no,unknown,5,may,50,1,-1,0,unknown,no
43,technician,single,secondary,no,593,yes,no,unknown,5,may,55,1,-1,0,unknown,no
41,admin.,divorced,secondary,no,270,yes,no,unknown,5,may,222,1,-1,0,unknown,no
29,admin.,single,secondary,no,390,yes,no,unknown,5,may,137,1,-1,0,unknown,no
53,technician,married,secondary,no,6,yes,no,unknown,5,may,517,1,-1,0,unknown,no
58,technician,married,unknown,no,71,yes,no,unknown,5,may,71,1,-1,0,unknown,no
57,services,married,secondary,no,162,yes,no,unknown,5,may,174,1,-1,0,unknown,no
51,retired,married,primary,no,229,yes,no,unknown,5,may,353,1,-1,0,unknown,no
45,admin.,single,unknown,no,13,yes,no,unknown,5,may,98,1,-1,0,unknown,no
57,blue-collar,married,secondary,no,52,yes,no,unknown,5,may,38,1,-1,0,unknown,no
60,retired,married,primary,no,60,yes,no,unknown,5,may,219,1,-1,0,unknown,no
33,services,married,secondary,no,0,yes,no,unknown,5,may,54,1,-1,0,unknown,no
;
run;

%LET libname=./input;
%LET table=test_dummy;
%LET lib=b;

*--------------------------------------------------------------------------;
*------------------------VERIFIONS LES VALEURS MANQUANTES------------------;
*--------------------------------------------------------------------------;

DATA missing  ; /*(DROP=miss_n)*/
SET &lib..&table;
miss_n=cmiss(of age--y);
*IF miss_n gt 0 THEN DELETE;
RUN;

title "Valeurs manquantes";
PROC FREQ DATA = missing ;
  TABLE miss_n;
RUN;
title;

/*Nous n'avons pas de valeurs manquantes*/
