options obs=100; /* cap input rows for the captured run */
/* mock stand-in for the imported creditrisk.csv; 99 / 999 are coded values */
data data;
  input goodbad matchkey delqid crelim COLLS BRAGE RBAL @@;
  datalines;
0 1 0 5000 0 120 800
1 2 4 3000 1 . 1500
0 3 1 8000 0 84 99
0 4 2 2000 99 60 450
1 5 5 1500 2 . 2100
0 6 0 9000 0 200 300
0 7 1 7000 1 96 999
1 8 3 2500 0 48 1200
0 9 0 6000 3 150 650
0 10 2 4000 0 72 400
;
run;
