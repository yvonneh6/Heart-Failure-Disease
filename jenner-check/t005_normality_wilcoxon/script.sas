/* Adapted from Heart Failure Disease.sas (STAT448 final project).
   Original data set: UCI Machine Learning Repository,
   https://archive.ics.uci.edu/ml/datasets/Heart+failure+clinical+records
   The original script read this via infile ... dsd from a sibling CSV;
   here a small sample is embedded inline via datalines so the bundle
   is fully self-contained. */
data heartf;
	input age anaemia creatinine_p diab eject_f hbp plat serum_c serum_s sex smk time Death_E;
	datalines;
55 0 748 0 45 0 263000 1.3 137 1 0 88 0
58 0 582 1 25 0 504000 1 138 1 0 205 0
80 0 898 0 25 0 149000 1.1 144 1 1 87 0
42 0 102 1 40 0 237000 1.2 140 1 0 74 0
45 1 1876 1 35 0 226000 0.9 138 1 0 88 0
85 1 102 0 60 0 507000 3.2 138 0 0 94 0
60 1 156 1 25 1 318000 1.2 137 0 0 85 0
70 1 59 0 60 0 255000 1.1 136 0 0 85 0
60 1 737 0 60 1 210000 1.5 135 1 1 95 0
60 1 754 1 40 1 328000 1.2 126 1 0 91 0
45 0 2060 1 60 0 742000 0.8 138 0 0 278 0
72 0 127 1 50 1 218000 1 134 1 0 33 0
55 0 336 0 45 1 324000 0.9 140 0 0 74 0
60 1 96 1 60 1 271000 0.7 136 0 0 94 0
50 1 159 1 30 0 302000 1.2 138 0 0 29 0
75 1 203 1 38 1 283000 0.6 131 1 1 74 0
60 0 53 0 50 1 286000 2.3 143 0 0 87 0
44 0 84 1 40 1 235000 0.7 139 1 0 79 0
55 0 60 0 35 0 228000 1.2 135 1 1 90 0
65 1 305 0 25 0 298000 1.1 141 1 0 87 0
73 0 582 0 20 0 263358.03 1.83 134 1 0 198 1
62 0 231 0 25 1 253000 0.9 140 1 1 10 1
70 1 69 1 50 1 351000 1 134 0 0 44 1
82 0 70 1 30 0 200000 1.2 132 1 1 26 1
57 1 129 0 30 0 395000 1 140 0 0 42 1
60 1 260 1 38 0 255000 2.2 132 0 1 45 1
60 0 582 1 38 1 451000 0.6 138 1 1 40 1
53 1 91 0 20 1 418000 1.4 139 0 0 43 1
68 1 577 0 25 1 166000 1 138 1 0 43 1
55 0 2017 0 25 0 314000 1.1 138 1 0 214 1
95 1 371 0 30 0 461000 2 132 1 0 50 1
50 1 168 0 38 1 276000 1.1 137 1 0 11 1
50 0 582 1 38 0 310000 1.9 135 1 1 35 1
50 1 249 1 35 1 319000 1 128 0 0 28 1
75 0 582 1 30 1 263358.03 1.83 134 0 0 23 1
;
run;

proc sort data=heartf;
by Death_E;
run;

%let NumVar=age eject_f serum_c;

/* Normality Tests for Continuous Variables (subset for a light-weight bundle) */
%macro normality_test;
   %local i var;

   %do i = 1 %to %sysfunc(countw(&NumVar));
      %let var = %scan(&NumVar, &i);

      proc univariate data=heartf normal;
         class Death_E;
         var &var;
         ods select BasicMeasures TestsForNormality;
         ods graphics on;
      run;
   %end;
%mend;

%normality_test;

/* Wilcoxon Rank Sum Test */
%macro generate_npar1way_analysis;
   %local i var;

   %do i = 1 %to %sysfunc(countw(&NumVar));
      %let var = %scan(&NumVar, &i);

      proc npar1way data=heartf wilcoxon;
         class Death_E;
         var &var;
         ods exclude KruskalWallisTest;
      run;
   %end;
%mend;

%generate_npar1way_analysis;
