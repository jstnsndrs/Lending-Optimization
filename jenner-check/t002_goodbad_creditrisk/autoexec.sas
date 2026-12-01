options obs=100; /* cap input rows for the captured run */
libname class ".";
/* mock stand-in for the saved data set CLASS.MERGED */
data class.merged;
  input Matchkey delqid age beacon cashamt cashbal chgoffid cycledt latefee numcash numpay numpur opendate ovlimfee payamt paydue puramt purbal tbal crelim;
  datalines;
1 0 34 650 0 0 0 1 0 0 3 4 1 0 120 100 300 250 250 5000
2 2 51 700 0 0 0 1 0 0 2 6 1 0 200 150 500 400 400 8000
3 3 29 610 50 50 0 2 25 1 1 2 2 25 40 90 80 600 650 2000
4 1 45 720 0 0 0 1 0 0 4 7 1 0 300 250 900 100 100 12000
5 5 38 590 100 120 0 3 35 2 0 1 3 35 0 80 60 900 1020 1500
6 0 41 640 0 0 0 1 0 0 3 5 1 0 150 120 400 300 300 6000
7 4 60 730 20 20 0 2 0 1 2 3 2 0 90 100 150 500 520 3500
8 1 22 580 0 0 0 1 0 0 5 8 1 0 400 300 1200 200 200 9000
;
run;
