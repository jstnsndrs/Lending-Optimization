options obs=100; /* cap input rows for the captured run */
/* mock stand-in for the imported creditrisk.csv: PRDEROG with a few
   coded values above 92, as in the credit-bureau layout */
data data;
  input PRDEROG @@;
  datalines;
0 1 0 2 5 0 0 3 99 1 0 0 4 0 98 2 0 1 7 0 0 0 1 95 3 0 2 0 0 6
;
run;
