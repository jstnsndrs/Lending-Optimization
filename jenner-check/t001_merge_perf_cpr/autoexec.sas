options obs=100; /* cap input rows for the captured run */
libname CD4330 ".";
/* mock stand-ins for the course data sets CD4330.perf and CD4330.cpr */
data CD4330.perf;
  input Matchkey delqid trades;
  datalines;
1 0 3
1 1 3
1 4 3
2 2 3
3 0 3
3 3 3
4 . 3
4 1 3
5 5 3
5 0 3
6 1 3
7 0 3
;
run;
data CD4330.cpr;
  input Matchkey age beacon;
  datalines;
1 34 650
2 51 700
3 29 610
4 45 720
5 38 590
6 . 640
7 60 730
8 22 580
;
run;
