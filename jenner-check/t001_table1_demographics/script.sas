/* Table 1 pipeline from 'Table 1.sas', with SAS Macros.sas inlined and the CSV import replaced by mock data */
*-------------------------------------------------------*
* PROGRAMMER:  		Michael Brumm  						*
*														*
* DATE CREATED: 	February 20, 2023	           	 	*
*                                                     	*
* FILE NAME:		SAS Macros.sas  					*
* 					  									*
*                                                     	*
* DESCRIPTION:      Defines SAS macros used for UPSIT 	*
* 					percentiles paper.					*
* 														*
* CREDIT:												*
*                                                     	*
* INPUT DATA SETS: 										*
*                                                     	*
* OUTPUT DATA SETS:   									* 
*					  									*
*-------------------------------------------------------*;

*define macro to derive descriptive summary for continuous variables;
%macro cont(data = , var = , dec = , dec2 = , num = );

	proc means data=&data;
		class group;
		var &var;
		output out=stats_&num mean = mean  stddev = std
							  median = median min = minimum  max = maximum
							  nmiss = missing  n = n;
	run;

	data stats2_&num (keep=main ave med miss group);
		set stats_&num (where=( not missing(group) ));

		if not missing(mean) then do;
			ave = strip(put(mean, 9.&dec.)) || " (" || compress(put(std, 9.&dec.))|| ")";
			med = strip(put(median, 9.&dec2.)) || " (" || compress(put(minimum, 9.&dec2.))|| ", " || compress(put(maximum, 9.&dec2.)) || ")";
		end;
		miss = strip(put(missing, 5.));

		main = &num;
	run;

	proc sort data=stats2_&num; by main group; run;

	proc transpose data=stats2_&num out=stats3_&num (drop=_name_);
		by main; id group;
		var ave med miss;
	run;

	data stats4_&num;
		set stats3_&num;
		order = _N_ - 1;
	run;

%mend cont;

*define macro to derive descriptive summary for categorical variables;
%macro cat(data = , var = , num = , dec = 0);

	proc freq data=&data;
		table group*&var;
		ods output CrossTabFreqs = freq_&num;
	run;

	proc freq data=&data;
		table group*&var / missing;
		ods output CrossTabFreqs = freq_m_&num;
	run;

	data freq2_&num (keep=group main order n_per);
		set freq_&num (where=(not missing(rowpercent)))
			freq_m_&num (where=(missing(&var) AND not missing(rowpercent)));

		if not missing(&var) then
			n_per = strip(put(frequency, 5.)) || ' (' || strip(put(rowpercent, 7.&dec.)) || '%)';
		else n_per = strip(put(frequency, 5.));

		main = &num;
		if not missing(&var) then order = &var;
		else if missing(&var) then order = 99;
				new = order*1;
		drop order;
		rename new=order;
	run;

	proc sort data=freq2_&num; by main order group; run;

	proc transpose data=freq2_&num out=freq3_&num (drop=_name_);
		by main order; id group;
		var n_per;
	run;

%mend cat;

*define macro to perform t-tests to compare continuous variables between PARS vs PPMI participants (separately by sex);
%MACRO ttest(data = , var = , num = , main = , order = 0);

	*females;
	proc ttest data=&data(where=(group IN (2 3))) plots=none;
		class group;
		var &var;
		ods output ttests = ttest1_f_&var
			       equality = equalvar_f_&var;
	run;

	data ttest_f_&var(keep=pval_f);
		merge ttest1_f_&var
			  equalvar_f_&var(keep=Variable ProbF);
		by Variable;
		if ProbF < 0.05 AND Variances = "Equal" then delete;
		if ProbF ge 0.05 AND Variances = "Unequal" then delete;
		pval_f = strip(put(probt, PVALUE6.4));	
	run;

	*males;
	proc ttest data=&data(where=(group IN (5 6))) plots=none;
		class group;
		var &var;
		ods output ttests = ttest1_m_&var
			       equality = equalvar_m_&var;
	run;

	data ttest_m_&var(keep=pval_m);
		merge ttest1_m_&var
			  equalvar_m_&var(keep=Variable ProbF);
		by Variable;
		if ProbF < 0.05 AND Variances = "Equal" then delete;
		if ProbF ge 0.05 AND Variances = "Unequal" then delete;
		pval_m = strip(put(probt, PVALUE6.4));	
	run;

	*merge;
	data ttest2_&num;
		merge ttest_f_&var
			  ttest_m_&var;
		main   = &main;
		order  = &order;
	run;

%MEND ttest;

*define macro to perform chi-squared tests to compare categorical variables between PARS vs PPMI participants (separately by sex);
%MACRO chisq(data = , var = , num = , main = , order = 0);

	*females;
	proc freq data=&data(where=(group IN (2 3)));
		table group*&var / chisq;
		ods output ChiSq = chi1_f_&num(rename=(Prob = Prob_F)
									   where=(Statistic = 'Chi-Square'));
	run;

	*males;
	proc freq data=&data(where=(group IN (5 6)));
		table group*&var / chisq;
		ods output ChiSq = chi1_m_&num(rename=(Prob = Prob_M)
									   where=(Statistic = 'Chi-Square'));
	run;
	
	*merge;
	data chi2_&num (keep=main order pval: );
		merge chi1_f_&num(keep=Prob_F)
			  chi1_m_&num(keep=Prob_M);
		main   = &main;
		order  = &order;
		pval_f = strip(put(Prob_F, PVALUE6.4));
		pval_m = strip(put(Prob_M, PVALUE6.4));
	run;

%MEND chisq;

/* mock stand-in for PROC IMPORT of 'UPSIT Percentiles Data Cut.csv' (the real file is not in the repo) */
data parsppmi;
	do ID = 1 to 24;
		sex = 1 + mod(ID, 2);
		cohort = 1 + (mod(ID, 5) in (0,1,2));
		age = 50 + mod(ID*7, 33) + (cohort=2)*mod(ID,4);
		agecat = min(7, 1 + floor((age-50)/5));
		race_white = (mod(ID, 7) ne 0);
		race = ifn(race_white, 1, 2 + mod(ID, 3));
		ethnicity = (mod(ID, 9) = 0);
		if mod(ID, 11) = 0 then ethnicity = .;
		famhxpd = (mod(ID, 3) = 0);
		if cohort = 1 then smoking = 1 + mod(ID, 3); else smoking = .;
		output;
	end;
run;

*group participants by sex;
data popn1;
	set parsppmi;
	if sex = 2 then group = 1; *combined females;
	if sex = 1 then group = 4; *combined males; 
run;

*duplicate 'popn1' table and and group participants by cohort and sex;
data popn2;
	set popn1;
	*females;
	if sex = 2 then do;
		if cohort = 1 then group = 2; *PARS females;
		if cohort = 2 then group = 3; *PPMI females;
	end;
	*males;
	if sex = 1 then do;
		if cohort = 1 then group = 5; *PARS males;
		if cohort = 2 then group = 6; *PPMI males;
	end;
run;

*combine the 'popn1' and 'popn2' tables;
data popn;
	set popn1 popn2;
run;

*compute descriptive statistics;
%cont(data = popn, var = age,   	 	dec = 1, dec2 = 1, num = 1); *Age;
%cat (data = popn, var = agecat,   	 				   	   num = 2); *Age category;
%cat (data = popn, var = race_white, 	 				   num = 3); *Race (White);
%cat (data = popn, var = ethnicity, 	dec = 1,   		   num = 4); *Ethnicity (Hispanic);
%cat (data = popn, var = famhxpd, 						   num = 5); *1st-degree relative(s) with PD;

*for PARS subgroups only, compute descriptive statistics for smoking status;
%cat (data = popn(where=(group IN (2 5))), var = smoking,  num = 6); *Smoking status;

*compute p values;
%ttest(data = popn, var = age,   		num = 1,  main = 1,    order = 0);
%chisq(data = popn, var = agecat, 		num = 2,  main = 1.5,  order = 0);
%chisq(data = popn, var = race_white, 	num = 3,  main = 3,    order = 1);
%chisq(data = popn, var = ethnicity, 	num = 4,  main = 4,    order = 1);
%chisq(data = popn, var = famhxpd, 		num = 5,  main = 5,    order = 1);

*combine output;
data combine1;
	merge stats4_: freq3_: ttest2_: chi2_: ;
	by main order;
run;

*row labels;
DATA labels;
INFILE DATALINES TRUNCOVER;
INPUT @1 main BEST4. @6 order BEST4. @10 name $100.;
DATALINES ;
1    0   ^{style[fontweight=bold]Age}, mean (SD)
1    1   Median (min, max)
1    2   Missing
1.5  0   ^{style[fontweight=bold]Age category}, n (%)
2    1   50-54
2    2   55-59
2    3   60-64
2    4   65-69
2    5   70-74
2    6   75-79
2    7   ^{unicode '2265'x} 80
3    0   Other race(s)
3    1   ^{style[fontweight=bold]Race (White)}, n (%) ^{super a}
3    99  Missing
4    0   Not Hispanic or Latino
4    1   ^{style[fontweight=bold]Ethnicity (Hispanic)}, n (%)
4    99  Missing
5    0   No
5    1   ^{style[fontweight=bold]1st-degree relative(s) with PD (yes)}, n (%)
5    99  Missing
5.5  0   ^{style[fontweight=bold]Smoking status}, n (%) ^{super b}
6    1   Current smoker
6    2   Former smoker
6    3   Never smoker
6    99  Missing
;
RUN;

*combine data/labels and reformat for final output;
data combine2;
	merge labels combine1;
	by main order;
	*Delete 'Missing' row is all values are zero;
	if name = 'Missing' AND _1 = '0' AND _2 = '0' AND _3 = '0' AND _4 = '0' AND _5 = '0' AND _6 = '0' then delete;
	*For age, remove decimal places from median (min, max) values;
	if main = 1 AND order = 1 then do;
		_1 = CAT(SUBSTR(_1, 1, 2), SUBSTR(_1, 5, 4), SUBSTR(_1, 11, 4), SUBSTR(_1, 17, 1));
		_2 = CAT(SUBSTR(_2, 1, 2), SUBSTR(_2, 5, 4), SUBSTR(_2, 11, 4), SUBSTR(_2, 17, 1));
		_3 = CAT(SUBSTR(_3, 1, 2), SUBSTR(_3, 5, 4), SUBSTR(_3, 11, 4), SUBSTR(_3, 17, 1));
		_4 = CAT(SUBSTR(_4, 1, 2), SUBSTR(_4, 5, 4), SUBSTR(_4, 11, 4), SUBSTR(_4, 17, 1));
		_5 = CAT(SUBSTR(_5, 1, 2), SUBSTR(_5, 5, 4), SUBSTR(_5, 11, 4), SUBSTR(_5, 17, 1));
		_6 = CAT(SUBSTR(_6, 1, 2), SUBSTR(_6, 5, 4), SUBSTR(_6, 11, 4), SUBSTR(_6, 17, 1));
	end;
	*For race, remove 'Other race(s)' row;
	if main = 3 AND name = 'Other race(s)' then delete; 
	*For ethnicity, remove 'Not Hispanic or Latino' row;
	if main = 4 AND name = 'Not Hispanic or Latino' then delete; 
	*For family history, remove 'No' row;
	if main = 5 AND name = 'No' then delete; 
	*For smoking status, insert '-' for any groups including PPMI participants (since collected from PARS participants only);
	if main = 5.5 then do; 
		pval_f = "-"; 
		pval_m = "-"; 
	end;
	if main = 6 then do; 
		_1 = "-"; *combined females;
		_3 = "-"; *PPMI females;
		_4 = "-"; *combined males;
		_6 = "-"; *PPMI males;
	end;
run;


proc print data=combine2 noobs; run;

/* keep the captured run's dataset count small */
proc datasets lib=work nolist kill; run; quit;
